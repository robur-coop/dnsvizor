(* 49836 is MirageOS private enterprise number *)
let mirage_pen = 49836l

module Tags = Set.Make (String)
module TagsMap = Map.Make (Tags)

let merge_tagged t1 t2 =
  let merge _tags o1 o2 =
    match (o1, o2) with
    | None, None -> None
    | Some o, None | None, Some o -> Some o
    | ( Some (o1 : Dhcp_wire.dhcp_option list),
        Some (o2 : Dhcp_wire.dhcp_option list) ) ->
        (* TODO: deduplicate? merge?! *)
        Some (o1 @ o2)
  in
  TagsMap.merge merge t1 t2

module CA = struct
  let prefix =
    X509.Distinguished_name.
      [ Relative_distinguished_name.singleton (CN (Common_name.v "DNSvizor")) ]

  let cacert_dn =
    let open X509.Distinguished_name in
    prefix
    @ [
        Relative_distinguished_name.singleton
          (CN (Common_name.v "Ephemeral CA for DNSvizor"));
      ]

  let cacert_lifetime = Ptime.Span.v (365, 0L)
  let _10s = Ptime.Span.of_int_s 10
  let msgf fmt = Fmt.kstr (fun msg -> `Msg msg) fmt
  let reword_error = Result.map_error

  let make domain_name (_, pk) =
    let ( >>= ) = Result.bind in
    let valid_from = Option.get Ptime.(sub_span (Mkernel.now ()) _10s) in
    Ptime.add_span valid_from cacert_lifetime
    |> Option.to_result ~none:(msgf "End time out of range")
    >>= fun valid_until ->
    X509.Signing_request.create cacert_dn pk >>= fun ca_csr ->
    let extensions =
      let open X509.Extension in
      let key_id =
        X509.Public_key.id X509.Signing_request.((info ca_csr).public_key)
      in
      empty
      |> add Subject_alt_name
           ( true,
             X509.General_name.(
               singleton DNS [ Domain_name.to_string domain_name ]) )
      |> add Basic_constraints (true, (false, None))
      |> add Key_usage
           (true, [ `Digital_signature; `Content_commitment; `Key_encipherment ])
      |> add Subject_key_id (false, key_id)
    in
    X509.Signing_request.sign ~valid_from ~valid_until ~extensions ca_csr pk
      cacert_dn
    |> reword_error (msgf "%a" X509.Validation.pp_signature_error)
    >>= fun certificate -> Ok (certificate, pk)
end

module Net = struct
  type nonrec t = {
    net : Mkernel.Net.t;
    mutable config : Dhcp_server.Config.t option;
    mutable leases : Dhcp_server.Lease.database;
    mutable lease_acquired :
      Dhcp_server.Lease.t ->
      pkt:Dhcp_wire.pkt ->
      ours:Dhcp_wire.dhcp_option list ->
      (Dhcp_wire.dhcp_option list, unit) result;
    mutable lease_expired : Dhcp_server.Lease.t -> unit;
    mutex : Miou.Mutex.t;
    orphans : unit Miou.orphans;
  }

  let write t str = Mkernel.Net.write_string t.net str

  let handle_dhcp t config buf =
    match Dhcp_wire.pkt_of_buf buf (Cstruct.length buf) with
    | Error `Not_dhcp -> ()
    | Error (`Msg e) -> Logs.err (fun m -> m "Can't parse packet: %s" e)
    | Ok pkt -> (
        let now =
          Mkernel.clock_monotonic () |> Int64.of_int |> Duration.to_sec
          |> Int32.of_int
        in
        match Dhcp_server.Input.input_pkt config t.leases pkt now with
        | Dhcp_server.Input.Silence -> ()
        | Dhcp_server.Input.Update (lease_opt, leases) ->
            (* if lease_opt is present, the lease got removed! *)
            Option.iter t.lease_expired lease_opt;
            t.leases <- leases;
            Logs.debug (fun m ->
                m "Received packet %a - updated lease database" Dhcp_wire.pp_pkt
                  pkt)
        | Dhcp_server.Input.Warning w -> Logs.warn (fun m -> m "%s" w)
        | Dhcp_server.Input.Error e -> Logs.err (fun m -> m "%s" e)
        | Dhcp_server.Input.Reply (reply, lease_opt, leases) -> (
            let res =
              match lease_opt with
              | None -> Ok reply
              | Some lease -> (
                  Logs.info (fun m ->
                      m "Handing out lease %s, received options %a"
                        (Dhcp_server.Lease.to_string lease)
                        Fmt.(list ~sep:(any ", ") string)
                        (List.map Dhcp_wire.dhcp_option_to_string
                           lease.Dhcp_server.Lease.client_requested_options));
                  match t.lease_acquired lease ~pkt ~ours:reply.options with
                  | Ok options ->
                      let reply = Dhcp_wire.{ reply with options } in
                      Ok reply
                  | Error _ as e -> e)
            in
            match res with
            | Error () -> ()
            | Ok reply ->
                Logs.info (fun m -> m "Sending reply %a" Dhcp_wire.pp_pkt reply);
                t.leases <- leases;
                let buf = Dhcp_wire.buf_of_pkt reply in
                write t (Cstruct.to_string buf)))

  let rec clean_up_orphans orphans =
    match Miou.care orphans with
    | None | Some None -> ()
    | Some (Some prm) ->
        (match Miou.await prm with
        | Ok () -> ()
        | Error exn ->
            Logs.err (fun m ->
                m "Unexpected exception in DHCP handler: %s"
                  (Printexc.to_string exn)));
        clean_up_orphans orphans

  let on_packet t (pkt : Slice_bstr.t Ethernet.packet) =
    match (t.config, pkt.Ethernet.protocol) with
    | Some config, Ethernet.IPv4 ->
        let { Slice.buf; off; len } = pkt.Ethernet.payload in
        let frame = Bstr.sub_string buf ~off:0 ~len:(off + len) in
        let cs = Cstruct.of_string frame in
        if Dhcp_wire.is_dhcp cs (Cstruct.length cs) then (
          clean_up_orphans t.orphans;
          ignore
            (Miou.async ~orphans:t.orphans (fun () ->
                 Miou.Mutex.protect t.mutex (fun () -> handle_dhcp t config cs))))
        else Ethernet.uninteresting_packet ()
    | _ -> Ethernet.uninteresting_packet ()

  let connect net =
    let leases = Dhcp_server.Lease.make_db () in
    let lease_acquired _ ~pkt:_ ~ours:_ = Ok [] in
    let lease_expired _ = () in
    let mutex = Miou.Mutex.create () in
    let orphans = Miou.orphans () in
    {
      net;
      config = None;
      leases;
      lease_acquired;
      lease_expired;
      mutex;
      orphans;
    }

  let mac t = Macaddr.of_octets_exn (Mkernel.Net.mac t.net :> string)
end

type custom_stack = {
  ethd : Ethernet.daemon;
  arpv4d : ARPv4.daemon;
  icmpv4 : ICMPv4.daemon;
  ipv6d : IPv6.daemon;
  tcpd : Mnet.TCP.daemon;
  ipv4 : IPv4.t;
  ipv6 : IPv6.t;
}

let configured_ips (t : custom_stack) =
  let ipv4s = IPv4.addresses t.ipv4 in
  let ipv6s = IPv6.addresses t.ipv6 in
  let ipv4s = List.map (fun v -> Ipaddr.V4 v) ipv4s in
  let ipv6s = List.map (fun v -> Ipaddr.V6 v) ipv6s in
  List.rev_append ipv6s ipv4s

type env = {
  stack : custom_stack;
  net : Net.t;
  mac : Macaddr.t;
  ipv4 : Ipaddr.V4.Prefix.t;
  ipv4_gateway : Ipaddr.V4.t option;
  mirage_dhcp :
    Dhcp_wire.dhcp_option list * Dhcp_wire.dhcp_option list TagsMap.t;
  mirage_certify : string list list;
  mutable domain : [ `raw ] Domain_name.t option;
  mutable hosts : Dhcp_server.Config.host list;
  mutable configuration : string;
}

type intermediate_config = {
  dhcp_hosts :
    (string list * Macaddr.t list * string * Ipaddr.V4.t option) list;
  dhcp_range : (Ipaddr.V4.t * Ipaddr.V4.t option * int option) option;
  dhcp_options : Dhcp_wire.dhcp_option list;
  tagged_dhcp_options : Dhcp_wire.dhcp_option list TagsMap.t;
  domain : [ `raw ] Domain_name.t option;
  no_hosts : bool;
  dnssec : bool;
  bogus_priv : bool;
}

let process_config configuration =
  let ( let* ) = Result.bind in
  let unique x item =
    match x with
    | None -> Ok ()
    | Some _ -> Error (item ^ " must only appear once")
  in
  let rec gather acc : Dnsvizor.Config_parser.config -> _ = function
    | [] -> Ok acc
    | `Ignored :: r -> gather acc r
    | `Dhcp_range
        ( { mode = Some _; _ }
        | { broadcast = Some _; _ }
        | { netmask = Some _; _ } )
      :: _ ->
        Error "Unhandled dhcp-range option"
    | `Dhcp_range dhcp_range :: r ->
        (* TODO: multiple ranges *)
        (* TODO: netmask *)
        let* () = unique acc.dhcp_range "dhcp-range" in
        let range =
          (dhcp_range.start_addr, dhcp_range.end_addr, dhcp_range.lease_time)
        in
        gather { acc with dhcp_range = Some range } r
    | `Dhcp_option { vendor = Some _; _ } :: _ ->
        Error "Don't know how to handle vendor in --dhcp-option (yet)"
    | `Dhcp_option
        {
          option =
            ( Dhcp_wire.Log_servers _ | Dhcp_wire.Vendor_specific _
            | Dhcp_wire.Routers _ | Dhcp_wire.Dns_servers _ ) as option;
          tags = [];
          vendor = None;
        }
      :: r ->
        gather { acc with dhcp_options = option :: acc.dhcp_options } r
    | `Dhcp_option
        {
          option =
            ( Dhcp_wire.Log_servers _ | Dhcp_wire.Vendor_specific _
            | Dhcp_wire.Routers _ | Dhcp_wire.Dns_servers _ ) as option;
          tags = _ :: _ as tags;
          vendor = None;
        }
      :: r ->
        (* If there are multiple tags then *all* tags must be matched. *)
        let tags = Tags.of_list tags in
        let tagged_dhcp_options =
          (* OCaml>=5.1: use TagsMap.add_to_list *)
          TagsMap.update tags
            (function
              | None -> Some [ option ]
              | Some options -> Some (option :: options))
            acc.tagged_dhcp_options
        in
        gather { acc with tagged_dhcp_options } r
    | `Dhcp_option ({ option = _; _ } as dhcp_option) :: _ ->
        Error
          (Fmt.str "Don't know how to handle dhcp-option %a"
             Dnsvizor.Config_parser.pp_dhcp_option dhcp_option)
    | `Dhcp_host
        {
          id = None;
          tags = [];
          ipv6 = None;
          lease_time = None;
          ignore = false;
          sets;
          domain_name = Some domain_name;
          macs;
          ipv4;
        }
      :: r ->
        gather
          {
            acc with
            dhcp_hosts =
              (sets, macs, Domain_name.to_string domain_name, ipv4)
              :: acc.dhcp_hosts;
          }
          r
    | `Dhcp_host h :: _ ->
        Error
          (Fmt.str "Don't know how to handle dhcp-host with these options: %a"
             Dnsvizor.Config_parser.pp_dhcp_host h)
    | `Domain (_, Some _) :: _ ->
        Error "Don't know how to handle domain with address range or interface"
    | `Domain (domain, None) :: r ->
        let* () = unique acc.domain "domain" in
        gather { acc with domain = Some domain } r
    | `No_hosts :: r -> gather { acc with no_hosts = true } r
    | `Dnssec :: r -> gather { acc with dnssec = true } r
    | `Bogus_priv :: r -> gather { acc with bogus_priv = true } r
  in
  gather
    {
      dhcp_hosts = [];
      dhcp_range = None;
      dhcp_options = [];
      tagged_dhcp_options = TagsMap.empty;
      domain = None;
      no_hosts = false;
      dnssec = false;
      bogus_priv = false;
    }
    configuration

let dhcp_configuration_of mac config ipv4 ipv4_gateway mirage_dhcp
    mirage_certify =
  let ( let* ) = Result.bind in
  let ipv4_address = Ipaddr.V4.Prefix.address ipv4 in
  let* {
         dhcp_hosts;
         dhcp_range;
         dhcp_options;
         tagged_dhcp_options;
         domain;
         no_hosts;
         dnssec;
         bogus_priv;
       } =
    process_config config
  in
  let* range, default_lease_time =
    match dhcp_range with
    | None -> Ok (None, None)
    | Some (start, None, lease_time) ->
        if Ipaddr.V4.Prefix.mem start ipv4 then
          Ok (Some (start, Ipaddr.V4.Prefix.last ipv4), lease_time)
        else
          Error
            ("Don't know what to do with dhcp-range "
           ^ Ipaddr.V4.to_string start)
    | Some (start, Some stop, lease_time) ->
        if Ipaddr.V4.Prefix.mem start ipv4 && Ipaddr.V4.Prefix.mem stop ipv4
        then Ok (Some (start, stop), lease_time)
        else
          Error
            (Fmt.str "Don't know what to do with dhcp-range %a,%a" Ipaddr.V4.pp
               start Ipaddr.V4.pp stop)
  in
  let router =
    Option.to_list (Option.map (fun x -> Dhcp_wire.Routers [ x ]) ipv4_gateway)
  and dns_server = [ Dhcp_wire.Dns_servers [ ipv4_address ] ] in
  let mirage_default_options, mirage_hosts = mirage_dhcp in
  let options =
    (if
       List.exists
         (function Dhcp_wire.Routers _ -> true | _ -> false)
         dhcp_options
     then []
     else router)
    @ (if
         List.exists
           (function Dhcp_wire.Dns_servers _ -> true | _ -> false)
           dhcp_options
       then []
       else dns_server)
    @ dhcp_options
    @ Option.to_list
        (Option.map
           (fun domain -> Dhcp_wire.Domain_name (Domain_name.to_string domain))
           domain)
    @ mirage_default_options
  in
  let certify_tagged =
    (* The empty string is a dummy value that will be replaced in dhcp_lease_cb *)
    let option = Dhcp_wire.Vi_vendor_info [ (mirage_pen, [ (1, "") ]) ] in
    TagsMap.of_seq
    @@ Seq.map (fun tags -> (Tags.of_list tags, [ option ]))
    @@ List.to_seq mirage_certify
  in
  let tagged_dhcp_options =
    tagged_dhcp_options
    |> merge_tagged certify_tagged
    |> merge_tagged mirage_hosts
  in
  let hosts =
    List.concat_map
      (fun (sets, macs, hostname, fixed_addr) ->
        let sets = Tags.of_list sets in
        List.map
          (fun hw_addr ->
            let options =
              TagsMap.fold
                (fun tags additional_options acc ->
                  (* XXX: do we need to deduplicate?! *)
                  if Tags.subset tags sets then additional_options @ acc
                  else acc)
                tagged_dhcp_options
                (* The [hostname] field doesn't actually do anything in charrua-server -
                        so we add a Hostname dhcp option *)
                (Dhcp_wire.Hostname hostname :: options)
            in
            { Dhcp_server.Config.hw_addr; hostname; fixed_addr; options })
          macs)
      dhcp_hosts
  in
  let max_lease_time = Option.map (fun lt -> lt * 2) default_lease_time in
  try
    let dhcp_config =
      Dhcp_server.Config.make ?hostname:None ?default_lease_time ?max_lease_time
        ~hosts ~addr_tuple:(ipv4_address, mac)
        ~network:(Ipaddr.V4.Prefix.prefix ipv4)
        ~range ~options ()
    in
    Ok (dhcp_config, domain, no_hosts, dnssec, bogus_priv)
  with Invalid_argument msg -> Error msg

let of_commandline mac configuration ipv4 ipv4_gateway mirage_dhcp
    mirage_certify =
  let ( let+ ) x f = Result.map f x in
  let+ dhcp_configuration, domain, no_hosts, dnssec, bogus_priv =
    dhcp_configuration_of mac configuration ipv4 ipv4_gateway mirage_dhcp
      mirage_certify
  in
  let config =
    Fmt.to_to_string (Dnsvizor.Config_parser.pp_config `File) configuration
  in
  (config, dhcp_configuration, domain, no_hosts, dnssec, bogus_priv)

let update_configuration (t : env) config
    (parsed_config : Dnsvizor.Config_parser.config) =
  let ( let+ ) x f = Result.map f x in
  let+ dhcp_configuration, domain, no_hosts, dnssec, bogus_priv =
    Result.map_error (fun s -> `Msg s)
    @@ dhcp_configuration_of t.mac parsed_config t.ipv4 t.ipv4_gateway
         t.mirage_dhcp t.mirage_certify
  in
  t.configuration <- config;
  t.net.config <- Some dhcp_configuration;
  (domain, no_hosts, dnssec, bogus_priv)

let gen_rev_zones ips =
  List.fold_left
    (fun acc -> function
      | Ipaddr.V4 v4 ->
          let boundary = ((Ipaddr.V4.Prefix.bits v4 + 7) lsr 3) lsl 3 in
          let rev_zones = List.of_seq (Ipaddr.V4.Prefix.subnets boundary v4) in
          let amount = 4 - (boundary lsr 3) in
          List.fold_left
            (fun acc net ->
              let rev_zone =
                Domain_name.drop_label_exn ~amount
                  Ipaddr.V4.(to_domain_name (Prefix.address net))
              in
              rev_zone :: acc)
            acc rev_zones
      | Ipaddr.V6 v6 ->
          let boundary = ((Ipaddr.V6.Prefix.bits v6 + 3) lsr 2) lsl 2 in
          let rev_zones = List.of_seq (Ipaddr.V6.Prefix.subnets boundary v6) in
          let amount = 32 - (boundary lsr 2) in
          List.fold_left
            (fun acc net ->
              let rev_zone =
                Domain_name.drop_label_exn ~amount
                  Ipaddr.V6.(to_domain_name (Prefix.address net))
              in
              rev_zone :: acc)
            acc rev_zones)
    [] ips

let insert_dns_soa trie domain =
  match domain with
  | None -> trie
  | Some domain ->
      let soa = Dns.Soa.create domain in
      Dns_trie.insert domain Dns.Rr_map.Soa soa trie

let insert_dns_rev_soa trie ips =
  List.fold_left
    (fun trie rev_zone ->
      let soa_ptr = Dns.Soa.create rev_zone in
      Dns_trie.insert rev_zone Dns.Rr_map.Soa soa_ptr trie)
    trie (gen_rev_zones ips)

let remove_dns_rev_dns trie ips =
  List.fold_left
    (fun trie rev_zone -> Dns_trie.remove_zone rev_zone trie)
    trie (gen_rev_zones ips)

let remove_dns_soa trie domain =
  match domain with None -> trie | Some zone -> Dns_trie.remove_zone zone trie

let insert_dns_records trie name domain ip =
  match domain with
  | Some domain -> (
      match Domain_name.prepend_label domain name with
      | Ok fqdn ->
          Logs.info (fun m ->
              m "recording %a to %a" Domain_name.pp fqdn Ipaddr.pp ip);
          let trie =
            match ip with
            | Ipaddr.V4 ip ->
                let a_record = (3600l, Ipaddr.V4.Set.singleton ip) in
                Dns_trie.insert fqdn Dns.Rr_map.A a_record trie
            | Ipaddr.V6 ip ->
                let aaaa_record = (3600l, Ipaddr.V6.Set.singleton ip) in
                Dns_trie.insert fqdn Dns.Rr_map.Aaaa aaaa_record trie
          in
          let trie =
            let ptr_record = (3600l, fqdn) in
            let ptr_name = Ipaddr.to_domain_name ip in
            Dns_trie.insert ptr_name Dns.Rr_map.Ptr ptr_record trie
          in
          trie
      | Error (`Msg msg) ->
          Logs.warn (fun m ->
              m "couldn't construct a domain name from %S and %a: %s" name
                Domain_name.pp domain msg);
          trie)
  | None ->
      Logs.info (fun m ->
          m "no domain provided (via --domain), not registering any names");
      trie

let remove_dns_records trie name domain ip =
  match domain with
  | Some domain -> (
      match Domain_name.prepend_label domain name with
      | Ok fqdn ->
          Logs.info (fun m ->
              m "removing %a to %a" Domain_name.pp fqdn Ipaddr.pp ip);
          let trie =
            match ip with
            | Ipaddr.V4 ip ->
                let a_record = (3600l, Ipaddr.V4.Set.singleton ip) in
                Dns_trie.remove fqdn Dns.Rr_map.A a_record trie
            | Ipaddr.V6 ip ->
                let aaaa_record = (3600l, Ipaddr.V6.Set.singleton ip) in
                Dns_trie.remove fqdn Dns.Rr_map.Aaaa aaaa_record trie
          in
          let trie =
            let ptr_record = (3600l, fqdn) in
            let ptr_name = Ipaddr.to_domain_name ip in
            Dns_trie.remove ptr_name Dns.Rr_map.Ptr ptr_record trie
          in
          trie
      | Error (`Msg msg) ->
          Logs.warn (fun m ->
              m "couldn't construct a domain name from %S and %a: %s" name
                Domain_name.pp domain msg);
          trie)
  | None ->
      Logs.info (fun m ->
          m "no domain provided (via --domain), not deregistering any names");
      trie

let lookup_src_by_name name =
  List.find_opt (fun src -> Metrics.Src.name src = name) (Metrics.Src.list ())

let rec clean_dhcp_db (t : Net.t) () =
  Mkernel.sleep 10_000_000_000;
  let now =
    Mkernel.clock_monotonic () |> Int64.of_int |> Duration.to_sec
    |> Int32.of_int
  in
  let rm_leases =
    Miou.Mutex.protect t.mutex (fun () ->
        let db, rm_leases = Dhcp_server.Lease.garbage_collect t.leases ~now in
        t.leases <- db;
        rm_leases)
  in
  List.iter t.lease_expired rm_leases;
  clean_dhcp_db t ()

type blocklist_trigger = {
  mutex : Miou.Mutex.t;
  condition : Miou.Condition.t;
  mutable pending : bool;
}

let create_blocklist_trigger () =
  {
    mutex = Miou.Mutex.create ();
    condition = Miou.Condition.create ();
    pending = true;
  }

let signal_blocklist_trigger tr =
  Miou.Mutex.protect tr.mutex @@ fun () ->
  tr.pending <- true;
  Miou.Condition.signal tr.condition

let wait_blocklist_trigger tr () =
  Miou.Mutex.protect tr.mutex @@ fun () ->
  while not tr.pending do
    Miou.Condition.wait tr.condition tr.mutex
  done;
  tr.pending <- false;
  `Update

let static_asset_response ~etag =
  let etag = Fmt.str {|"%s"|} (Ohex.encode etag) in
  fun ~mime ~content req (_server : Vifu.Server.t) _env ->
    let open Vifu.Response.Syntax in
    let hdrs = Vifu.Request.headers req in
    match Vifu.Headers.get hdrs "if-none-match" with
    | Some etag' when String.equal etag etag' ->
        let* () = Vifu.Response.with_string req "" in
        Vifu.Response.respond `Not_modified
    | _ ->
        let* () = Vifu.Response.add ~field:"content-type" mime in
        let* () = Vifu.Response.add ~field:"etag" etag in
        let* () = Vifu.Response.with_string req content in
        Vifu.Response.respond `OK

let http =
  let h1 =
    H1.Config.
      {
        default with
        read_buffer_size = 0x4000;
        response_buffer_size = 0x4000;
        response_body_buffer_size = 0x4000;
      }
  and h2 =
    H2.Config.
      {
        default with
        read_buffer_size = 0x4000;
        request_body_buffer_size = 0x4000;
        response_body_buffer_size = 0x4000;
      }
  in
  `Both (h1, h2)

let ca_certs_authenticator () =
  let time () = Some (Mkernel.now ()) in
  Result.map
    (fun cas -> X509.Authenticator.chain_of_trust ~time cas)
    Ca_certs_nss.trust_anchors

module Daemon = struct
  type daemon_env = {
    t : env;
    tcp : Mnet.TCP.state;
    resolver : Resolver.t;
    query_buffer : Resolver.query_info list ref;
    blocklist_trigger : blocklist_trigger;
    system_password : string option;
    hostname : [ `host ] Domain_name.t;
  }

  let update_dns_for_static_hosts (t : env) domain resolver no_hosts hostname =
    let trie = Resolver.primary_data resolver in
    let trie, changed =
      if Option.equal Domain_name.equal t.domain domain then (trie, false)
      else (insert_dns_soa (remove_dns_soa trie t.domain) domain, true)
    in
    let hosts =
      match t.net.Net.config with
      | Some dhcp -> dhcp.Dhcp_server.Config.hosts
      | None -> []
    in
    let trie =
      List.fold_left
        (fun trie (host : Dhcp_server.Config.host) ->
          let need_update =
            changed
            || not
                 (List.exists
                    (fun (dhcp : Dhcp_server.Config.host) ->
                      String.equal host.hostname dhcp.hostname
                      && Option.equal
                           (fun a b -> Ipaddr.V4.compare a b = 0)
                           host.fixed_addr dhcp.fixed_addr)
                    t.hosts)
          in
          if need_update then (
            match host.fixed_addr with
            | Some ip ->
                insert_dns_records trie host.hostname domain (Ipaddr.V4 ip)
            | None ->
                Logs.warn (fun m ->
                    m "No address recorded for %s, thus no DNS record"
                      host.hostname);
                trie)
          else trie)
        trie hosts
    in
    let trie =
      if changed && not no_hosts then
        List.fold_left
          (fun trie ip ->
            insert_dns_records trie (Domain_name.to_string hostname) domain ip)
          trie
          (List.map Ipaddr.Prefix.address (configured_ips t.stack))
      else trie
    in
    t.domain <- domain;
    t.hosts <- hosts;
    Resolver.update_primary_data resolver trie

  let authenticate_header =
    ( "www-authenticate",
      "Basic realm=\"DNSvizor wants you to authenticate to access this (use \
       any username)\", charset=\"UTF-8\"" )

  let extract_password = function
    | Some header when String.length header >= 5 -> (
        match
          Base64.decode
            (String.trim (String.sub header 5 (String.length header - 5)))
          (*remove basic prefix and decode*)
        with
        | Ok decoded -> (
            let parts = String.split_on_char ':' decoded in
            match parts with
            | [ password ] -> Some password
            | _username :: password -> Some (String.concat ":" password)
            | _ ->
                Logs.warn (fun m -> m "password-auth: Bad authorization header");
                None)
        | Error _ ->
            Logs.warn (fun m ->
                m "password-auth: Bad base64 encoding in header");
            None)
    | Some _ ->
        Logs.warn (fun m -> m "password-auth: Authorization header too short");
        None
    | None -> None

  let with_security_headers =
    let open Vifu.Response.Syntax in
    let* () = Vifu.Response.add ~field:"x-frame-options" "DENY" in
    Vifu.Response.add ~field:"content-security-policy" "frame-ancestors 'none'"

  let html_response ?(status = `OK) req content =
    let open Vifu.Response.Syntax in
    let* () = with_security_headers in
    let* () = Vifu.Response.add ~field:"content-type" "text/html" in
    let* () = Vifu.Response.with_string req content in
    Vifu.Response.respond status

  let redirect_response ?(status = `See_other) req location =
    let open Vifu.Response.Syntax in
    let* () = with_security_headers in
    let* () = Vifu.Response.add ~field:"location" location in
    let* () = Vifu.Response.with_string req "" in
    Vifu.Response.respond status

  let with_auth req env k =
    let open Vifu.Response.Syntax in
    let hdrs = Vifu.Request.headers req in
    let auth_password =
      extract_password (Vifu.Headers.get hdrs "authorization")
    in
    let unauthorized msg =
      let field, value = authenticate_header in
      let* () = with_security_headers in
      let* () = Vifu.Response.add ~field value in
      let* () = Vifu.Response.add ~field:"content-type" "text/html" in
      let* () = Vifu.Response.with_string req msg in
      Vifu.Response.respond `Unauthorized
    in
    match (env.system_password, auth_password) with
    | Some system_password, Some http_password ->
        if Eqaf.equal http_password system_password then k ()
        else (
          Logs.warn (fun m ->
              m "password-auth: Passwords do not match, authentication failed.");
          unauthorized "Passwords do not match")
    | None, _ ->
        Logs.err (fun m -> m "password-auth: No password provided at startup");
        unauthorized "Unikernel wasn't given a password"
    | _, None ->
        Logs.err (fun m -> m "password-auth: No password in http request");
        unauthorized "User didn't provide a password"

  let query_info_to_json_str qi =
    let Resolver.{ fin; question; src; rcode; time_taken; status } = qi in
    let qtyp =
      match Dns.Packet.Question.qtype question with
      | Some qtyp -> Fmt.to_to_string Dns.Packet.Question.pp_qtype qtyp
      | None -> "NONE"
    in
    Format.sprintf
      {|{ "fin": %S, "typ": %S, "domain": %S, "client": %S, "rcode": %S, "time_taken": %u, "status": %S }|}
      (Ptime.to_rfc3339 ~tz_offset_s:0 fin)
      qtyp
      (Domain_name.to_string (fst question))
      (Ipaddr.to_string src)
      (Dns.Rcode.to_string rcode)
      (Duration.to_ms time_taken)
      status

  let dashboard_handler req (_server : Vifu.Server.t) env =
    (* TODO: switch from Metrics to Tally *)
    let map = Metrics.get_cache () in
    let lookup_stats name =
      match lookup_src_by_name name with
      | None -> []
      | Some src -> (
          (* TODO handle multiple measurements with different tags? *)
          match Metrics.SM.find_opt src map with
          | None -> []
          | Some datas ->
              List.concat_map
                (fun (_tag, data) -> Metrics.Data.fields data)
                datas)
    in
    let find_measurement ?(default = -2) fields field_name =
      let field =
        List.find_opt (fun field -> Metrics.key field = field_name) fields
      in
      let value = Option.map Metrics.value field in
      match value with
      | Some (Metrics.V (Metrics.Uint, i)) -> (i :> int)
      | _ -> default
    in
    let resolv_stats =
      let fields = lookup_stats "dns-resolver" in
      let clients = find_measurement ~default:0 fields "clients"
      and queries = find_measurement ~default:0 fields "queries"
      and blocked_requests = find_measurement ~default:0 fields "blocked"
      and errors = find_measurement ~default:0 fields "error" in
      (clients, queries, blocked_requests, errors)
    in
    let dns_cache_stats =
      let fields = lookup_stats "dns-cache" in
      let weight = find_measurement fields "weight"
      and capacity = find_measurement fields "capacity" in
      (weight, capacity)
    in
    let resolver_timing =
      let fields = lookup_stats "dns-resolver-timings" in
      find_measurement ~default:0 fields "mean response"
    in
    let memory_stats =
      let fields = lookup_stats "memory" in
      let live = find_measurement fields "memory live words"
      and free = find_measurement fields "memory free words" in
      (live, free)
    in
    let gc_stats =
      let fields = lookup_stats "gc" in
      let live = find_measurement fields Metrics.Key.live_words
      and free = find_measurement fields Metrics.Key.free_words in
      (live, free)
    in
    let domains_on_blocklist =
      Blocklist.number_of_blocked_domains (Resolver.primary_data env.resolver)
    in
    let content =
      Statistics.statistics_page resolv_stats dns_cache_stats resolver_timing
        memory_stats gc_stats domains_on_blocklist
    in
    html_response req (Dashboard.dashboard_layout ~content ())

  let querylog_handler req (_server : Vifu.Server.t) _env =
    html_response req
      (Dashboard.dashboard_layout ~content:Query_logs.query_page ())

  let api_queries_handler req (_server : Vifu.Server.t) env =
    let open Vifu.Response.Syntax in
    let buffered = List.map query_info_to_json_str !(env.query_buffer) in
    let src =
      Flux.Source.with_task ~size:0x10 @@ fun bqueue ->
      List.iter
        (fun data -> Flux.Bqueue.put bqueue ("data:" ^ data ^ "\n\n"))
        buffered;
      let rec loop () =
        let query = Resolver.wait_query env.resolver in
        let data = query_info_to_json_str query in
        Flux.Bqueue.put bqueue ("data:" ^ data ^ "\n\n");
        loop ()
      in
      loop ()
    in
    let* () = with_security_headers in
    let* () = Vifu.Response.add ~field:"content-type" "text/event-stream" in
    let* () = Vifu.Response.with_source req src in
    Vifu.Response.respond `OK

  let blocklist_handler req (_server : Vifu.Server.t) env =
    with_auth req env @@ fun () ->
    let content =
      Blocklist.block_page
        (Blocklist.blocked_domains (Resolver.primary_data env.resolver))
    in
    html_response req (Dashboard.dashboard_layout ~content ())

  let configuration_handler req (_server : Vifu.Server.t) env =
    with_auth req env @@ fun () ->
    let content = Configuration.configuration_page env.t.configuration in
    html_response req (Dashboard.dashboard_layout ~content ())

  let domain_form =
    let open Vifu.Multipart_form in
    record Fun.id |+ field "domain" string |> sealr

  let blocklist_add_handler req (_server : Vifu.Server.t) env =
    with_auth req env @@ fun () ->
    match Vifu.Request.of_multipart_form req with
    | Ok domain -> (
        match Domain_name.of_string domain with
        | Error (`Msg e) ->
            Logs.debug (fun m -> m "client wanted to add a bad domain: %s" e);
            redirect_response ~status:`Bad_request req "/blocklist"
        | Ok domain ->
            let trie = Resolver.primary_data env.resolver in
            let trie =
              Dns_trie.insert domain Dns.Rr_map.Soa
                (Blocklist.soa "web-ui" 0l)
                trie
            in
            Resolver.update_primary_data env.resolver trie;
            redirect_response req "/blocklist")
    | Error (`Not_found field) ->
        Logs.err (fun m -> m "No %s in form" field);
        redirect_response ~status:`Bad_request req "/blocklist"
    | Error `Invalid_multipart_form ->
        Logs.err (fun m -> m "multipart-form error");
        redirect_response ~status:`Bad_request req "/blocklist"

  let config_form =
    let open Vifu.Multipart_form in
    record Fun.id |+ field "dnsmasq_config" string |> sealr

  let configuration_upload_handler req (_server : Vifu.Server.t) env =
    with_auth req env @@ fun () ->
    match Vifu.Request.of_multipart_form req with
    | Ok config_data -> (
        match
          Result.bind
            (Dnsvizor.Config_parser.parse_file config_data)
            (update_configuration env.t config_data)
        with
        | Ok (domain, no_hosts, _dnssec, _bogus_priv) ->
            update_dns_for_static_hosts env.t domain env.resolver no_hosts
              env.hostname;
            (* TODO: handle domain, no_hosts, dnssec, bogus_priv *)
            Logs.info (fun m -> m "Dnsmasq config parsed correctly");
            redirect_response req "/configuration"
        | Error (`Msg err) ->
            Logs.err (fun m -> m "Error parsing dnsmasq configuration: %s" err);
            redirect_response ~status:`Bad_request req "/configuration")
    | Error (`Not_found field) ->
        Logs.err (fun m -> m "No %s in form" field);
        redirect_response ~status:`Bad_request req "/configuration"
    | Error `Invalid_multipart_form ->
        Logs.err (fun m -> m "multipart-form error");
        redirect_response ~status:`Bad_request req "/configuration"

  let blocklist_delete_handler req domain (_server : Vifu.Server.t) env =
    with_auth req env @@ fun () ->
    match Domain_name.of_string domain with
    | Error _ ->
        let open Vifu.Response.Syntax in
        let* () = with_security_headers in
        let* () = Vifu.Response.with_string req "" in
        Vifu.Response.respond `Not_found
    | Ok domain ->
        let trie = Resolver.primary_data env.resolver in
        let trie = Dns_trie.remove_all domain trie in
        Resolver.update_primary_data env.resolver trie;
        redirect_response req "/blocklist"

  let blocklist_update_handler req (_server : Vifu.Server.t) env =
    signal_blocklist_trigger env.blocklist_trigger;
    redirect_response req "/blocklist"

  let resolve_doh req env query =
    let open Vifu.Response.Syntax in
    (* Vifu.Request does not expose the remote peer address yet, so we pass
       DNSvizor's own IPv4 as a placeholder for query logging and metrics. *)
    let dst = Ipaddr.V4 (Ipaddr.V4.Prefix.address env.t.ipv4) in
    match Resolver.resolve_external env.resolver dst query with
    | `Data (ttl, answer) ->
        let* () = with_security_headers in
        let* () =
          Vifu.Response.add ~field:"content-type" "application/dns-message"
        in
        let* () =
          Vifu.Response.add ~field:"cache-control" (Fmt.str "max-age=%lu" ttl)
        in
        let* () = Vifu.Response.with_string req answer in
        Vifu.Response.respond `OK
    | `Close ->
        let* () = with_security_headers in
        let* () = Vifu.Response.with_string req "" in
        Vifu.Response.respond `Gateway_timeout

  let doh_get_handler req (_server : Vifu.Server.t) env =
    let open Vifu.Response.Syntax in
    let target = Vifu.Request.target req in
    let query =
      match String.split_on_char '=' target with
      | _ :: elts -> String.concat "=" elts
      | [] -> ""
    in
    Logs.debug (fun m -> m "%s" query);
    match Base64.decode ~alphabet:Base64.uri_safe_alphabet ~pad:false query with
    | Ok query -> resolve_doh req env query
    | Error (`Msg msg) ->
        Logs.debug (fun m -> m "couldn't decode query %S: %s" query msg);
        let* () = with_security_headers in
        let* () = Vifu.Response.with_string req "Failed to decode query" in
        Vifu.Response.respond `Bad_request

  let doh_post_handler req (_server : Vifu.Server.t) env =
    let data =
      Flux.Stream.from (Vifu.Request.source req)
      |> Flux.Stream.into Flux.Sink.string
    in
    resolve_doh req env data

  let routes () =
    let open Vifu.Route in
    let open Vifu.Uri in
    let open Vifu.Type in
    [
      get (rel / "main.js" /?? nil)
      --> static_asset_response ~mime:"text/javascript;charset=utf-8"
            ~content:Assets.main_js ~etag:Etag.main_js;
      get (rel /?? nil) --> dashboard_handler;
      get (rel / "dashboard" /?? nil) --> dashboard_handler;
      get (rel / "querylog" /?? nil) --> querylog_handler;
      get (rel / "api" / "queries" /?? nil) --> api_queries_handler;
      get (rel / "blocklist" /?? nil) --> blocklist_handler;
      get (rel / "configuration" /?? nil) --> configuration_handler;
      post (m domain_form) (rel / "blocklist" / "add" /?? nil)
      --> blocklist_add_handler;
      post (m config_form) (rel / "configuration" / "upload" /?? nil)
      --> configuration_upload_handler;
      post any (rel / "blocklist" / "delete" /% string `Path /?? nil)
      --> blocklist_delete_handler;
      post any (rel / "blocklist" / "update" /?? nil)
      --> blocklist_update_handler;
      get (rel / "dns-query" /?? Vifu.Uri.any) --> doh_get_handler;
      post any (rel / "dns-query" /?? Vifu.Uri.any) --> doh_post_handler;
    ]

  let record_queries resolver query_buffer () =
    let rec record () =
      let query = Resolver.wait_query resolver in
      let max_qb_len = 10 in
      let rest =
        if List.length !query_buffer >= max_qb_len then List.tl !query_buffer
        else !query_buffer
      in
      query_buffer := rest @ [ query ];
      record ()
    in
    record ()

  let update_blocklist happy_eyeballs resolver dns_blocklist =
    let authenticator = Result.get_ok (ca_certs_authenticator ()) in
    let serial = ref 0l in
    let update_one serial source =
      let fn _meta _req (resp : Mhttp_client.response) acc chunk =
        if Mhttp_client.Status.is_successful resp.status then
          match chunk with
          | Some data -> Angstrom.Buffered.feed acc (`String data)
          | None -> Angstrom.Buffered.feed acc `Eof
        else acc
      in
      let trie = Resolver.primary_data resolver in
      let trie = Blocklist.remove_old_serial trie source serial in
      let parse_state =
        Angstrom.Buffered.parse (Blocklist_parser.lines source serial trie)
      in
      match
        Mhttp_client.request ~authenticator ~happy_eyeballs ~fn ~uri:source
          parse_state
      with
      | Error e ->
          Logs.warn (fun m ->
              m "Failed retrieving blocklist from %S: %a" source
                Mhttp_client.pp_error e);
          `Network_error
      | Ok (resp, acc) ->
          if Mhttp_client.Status.is_successful resp.status then (
            match Angstrom.Buffered.state_to_result acc with
            | Error e ->
                Logs.warn (fun m ->
                    m "Error parsing blocklist from %S: %s" source e);
                `Parsing_error
            | Ok trie ->
                Resolver.update_primary_data resolver trie;
                `Success)
          else (
            Logs.warn (fun m ->
                m "Failed retrieving blocklist from %S: %a" source
                  Mhttp_client.Status.pp_hum resp.status);
            `Http_error)
    in
    let trigger = create_blocklist_trigger () in
    let one_week_ns = Int64.to_int (Duration.of_day 7) in
    let rec loop sources to_retry =
      let wait_update = Miou.async (wait_blocklist_trigger trigger) in
      let timer =
        Miou.async (fun () ->
            Mkernel.sleep one_week_ns;
            `Update)
      in
      let prms =
        match to_retry with
        | [] -> [ wait_update; timer ]
        | _ :: _ ->
            let retry_prm =
              Miou.async (fun () ->
                  Mkernel.sleep (Int64.to_int (Duration.of_sec 30));
                  List.iter
                    (fun (serial, source) -> ignore (update_one serial source))
                    to_retry;
                  `Done_retrying)
            in
            [ wait_update; retry_prm; timer ]
      in
      match Miou.await_first prms with
      | Error exn -> raise exn
      | Ok `Done_retrying -> loop sources []
      | Ok `Update ->
          serial := Int32.succ !serial;
          let status = List.map (update_one !serial) sources in
          let to_retry =
            List.filter_map
              (function
                | source, (`Network_error | `Http_error) ->
                    Some (!serial, source)
                | _ -> None)
              (List.combine sources status)
          in
          loop sources to_retry
    in
    let prm = Miou.async (fun () -> loop dns_blocklist []) in
    (trigger, prm)

  let start_resolver t resolver tcp happy_eyeballs dns_blocklist hostname ca_key
      no_tls https_port system_password =
    let fresh_tls () =
      let ca = CA.make hostname (Option.get ca_key) in
      let cert, pk = Result.get_ok ca in
      let own_cert = `Single ([ cert ], pk) in
      let dns_tls =
        Tls.Config.server ~certificates:own_cert () |> Result.get_ok
      in
      let tls =
        Tls.Config.server ~alpn_protocols:[ "h2"; "http/1.1" ]
          ~certificates:own_cert ()
      in
      let tls = Result.get_ok tls in
      (cert, dns_tls, tls)
    in
    let query_buffer = ref [] in
    let _record_prm = Miou.async (record_queries resolver query_buffer) in
    let blocklist_trigger, blocklist_prm =
      update_blocklist happy_eyeballs resolver dns_blocklist
    in
    let env =
      {
        t;
        tcp;
        resolver;
        query_buffer;
        blocklist_trigger;
        system_password;
        hostname;
      }
    in
    let rec go (certificate, dns_tls, tls) =
      let seven_days_before_expire =
        let _, expiring = X509.Certificate.validity certificate in
        let diff = Ptime.diff expiring (Mkernel.now ()) in
        let days, _ = Ptime.Span.to_d_ps diff in
        max (Duration.of_hour 1) (Duration.of_day (max 0 (days - 7)))
        |> Int64.to_int
      in
      Resolver.update_tls resolver dns_tls;
      let cfg = Vifu.Config.v ~http ~tls https_port in
      let bell =
        Miou.async (fun () -> Mkernel.sleep seven_days_before_expire)
      in
      let srv = Miou.async (fun () -> Vifu.run ~cfg tcp (routes ()) env) in
      let _ = Miou.await_first [ bell; srv ] in
      go (fresh_tls ())
    in
    if no_tls then Miou.await_exn blocklist_prm
    else
      let cert, dns_tls, tls = fresh_tls () in
      Resolver.update_tls resolver dns_tls;
      let srv_prm = Miou.async (fun () -> go (cert, dns_tls, tls)) in
      let _ = Miou.await_all [ blocklist_prm; srv_prm ] in
      ()
end

module Dhcp_dns = struct
  let send_tcp flow data =
    (* according to rfc 1035, sending dns messages over tcp must be preceded by 2 bytes containing the length. *)
    let len = Bytes.create 2 in
    Bytes.set_uint16_be len 0 (String.length data);
    let payload = Bytes.to_string len ^ data in
    try
      Mnet.TCP.write flow payload;
      Ok ()
    with exn -> (
      Mnet.TCP.close flow;
      match exn with
      | Mnet.TCP.Net_unreach -> Error "network is unreachable"
      | Mnet.TCP.Connection_refused -> Error "connection refused"
      | Mnet.TCP.Closed_by_peer -> Error "closed by peer"
      | _ -> Error "an unknown error occured")

  let read_tcp flow =
    let buf = Buffer.create 512 in
    let rec read_until target =
      if Buffer.length buf >= target then Ok ()
      else
        match Mnet.TCP.read flow with
        | Ok chunks ->
            List.iter (Buffer.add_string buf) chunks;
            read_until target
        | Error `Eof -> Error "end of file"
        | Error `Refused -> Error "refused"
    in
    match read_until 2 with
    | Error _ as e -> e
    | Ok () -> (
        let len = String.get_uint16_be (Buffer.sub buf 0 2) 0 in
        match read_until (2 + len) with
        | Error _ as e -> e
        | Ok () -> Ok (Buffer.sub buf 2 len))

  let query_certificate flow name csr =
    match
      Dns_certify.query Mirage_crypto_rng.generate (Mkernel.now ()) name csr
    with
    | Error e -> Error e
    | Ok (out, k) -> (
        match send_tcp flow out with
        | Error err -> Error (`Msg ("tcp sending error: " ^ err))
        | Ok () -> (
            match read_tcp flow with
            | Error err -> Error (`Msg ("tcp receive error: " ^ err))
            | Ok data -> k data))

  let nsupdate_csr flow host keyname zone dnskey csr =
    match
      Dns_certify.nsupdate Mirage_crypto_rng.generate Mkernel.now ~host ~keyname
        ~zone dnskey csr
    with
    | Error _ as e -> e
    | Ok (out, k) -> (
        match send_tcp flow out with
        | Error err -> Error (`Msg ("tcp sending error: " ^ err))
        | Ok () -> (
            match read_tcp flow with
            | Error err -> Error (`Msg ("tcp receive error: " ^ err))
            | Ok data -> (
                match k data with
                | Error e ->
                    Error
                      (`Msg
                         (Fmt.str "nsupdate reply error %a" Dns_certify.pp_u_err
                            e))
                | Ok () as ok -> ok)))

  let query_certificate_or_csr flow hostname keyname zone dnskey csr =
    match query_certificate flow hostname csr with
    | Ok _certificate ->
        Logs.debug (fun m -> m "found certificate in DNS");
        Dns_certify.letsencrypt_name hostname
    | Error (`Msg msg) as e ->
        Logs.warn (fun m -> m "query_certificate_or_csr error: %s" msg);
        e
    | Error ((`Decode _ | `Bad_reply _ | `Unexpected_reply _) as e) ->
        Logs.err (fun m -> m "query error %a, giving up" Dns_certify.pp_q_err e);
        Error (`Msg "query error")
    | Error `No_tlsa -> (
        Logs.debug (fun m ->
            m "no certificate in DNS, need to transmit the CSR");
        match nsupdate_csr flow hostname keyname zone dnskey csr with
        | Error (`Msg msg) as e ->
            Logs.warn (fun m -> m "failed to nsupdate TLSA: %s" msg);
            e
        | Ok () -> Dns_certify.letsencrypt_name hostname)

  let query_certificate_or_csr tcp hostname csr dns_key dns_server =
    match (dns_key, dns_server) with
    | None, _ ->
        Logs.info (fun m -> m "no DNS key provided");
        Ok None
    | _, None ->
        Logs.info (fun m -> m "no DNS server IP provided");
        Ok None
    | Some (key_name, key), Some ip -> (
        let key_domain = Domain_name.drop_label_exn ~amount:2 key_name in
        match (Domain_name.host hostname, Domain_name.host key_domain) with
        | Error (`Msg e), _ ->
            Logs.err (fun m -> m "bad domain: %s" e);
            Ok None
        | _, Error (`Msg e) ->
            Logs.err (fun m -> m "bad key domain: %s" e);
            Ok None
        | Ok hostname, Ok key_domain ->
            if Domain_name.is_subdomain ~subdomain:hostname ~domain:key_domain
            then
              try
                let flow =
                  Mnet.TCP.connect ~kind:Mnet.TCP.Direct tcp (ip, 53)
                in
                let res =
                  query_certificate_or_csr flow hostname key_name key_domain key
                    csr
                in
                Mnet.TCP.close flow;
                Result.map (fun domain -> Some (ip, domain)) res
              with exn ->
                Error (`Msg ("connection refused: " ^ Printexc.to_string exn))
            else (
              Logs.warn (fun m ->
                  m "Requested a DNS update with %a, but key domain is %a"
                    Domain_name.pp hostname Domain_name.pp key_domain);
              Ok None))

  let send_dns_update tcp ip key key_name key_domain name update =
    let open Dns in
    let zone = Packet.Question.create key_domain Rr_map.Soa
    and header =
      (Randomconv.int16 Mirage_crypto_rng.generate, Packet.Flags.empty)
    in
    let packet = Packet.create header zone (`Update update) in
    match
      Dns_tsig.encode_and_sign ~proto:`Tcp packet (Mkernel.now ()) key key_name
    with
    | Error s ->
        Logs.err (fun m ->
            m "Error %a while encoding and signing %a" Dns_tsig.pp_s s
              Domain_name.pp name);
        []
    | Ok (data, mac) -> (
        try
          let flow = Mnet.TCP.connect ~kind:Mnet.TCP.Direct tcp (ip, 53) in
          match send_tcp flow data with
          | Error e ->
              Logs.err (fun m ->
                  m "Failed to write to DNS server %a: %s" Ipaddr.pp ip e);
              []
          | Ok () -> (
              let reply = read_tcp flow in
              Mnet.TCP.close flow;
              match reply with
              | Error e ->
                  Logs.err (fun m ->
                      m "Failed to read from DNS server %a: %s" Ipaddr.pp ip e);
                  []
              | Ok data -> (
                  match
                    Dns_tsig.decode_and_verify (Mkernel.now ()) key key_name
                      ~mac data
                  with
                  | Error e ->
                      Logs.err (fun m ->
                          m "error %a while decoding nsupdate answer %a"
                            Dns_tsig.pp_e e Domain_name.pp name);
                      []
                  | Ok (res, _, _) -> (
                      match
                        Packet.reply_matches_request ~request:packet res
                      with
                      | Ok `Update_ack ->
                          Logs.info (fun m -> m "successfully updated DNS");
                          let options =
                            [ Dhcp_wire.Client_fqdn ([ `Overriden ], name) ]
                          in
                          options
                      | Ok e ->
                          Logs.warn (fun m ->
                              m "failed to update DNS, unexpected reply: %a"
                                Dns.Packet.pp_reply e);
                          []
                      | Error e ->
                          Logs.err (fun m ->
                              m "invalid reply %a for %a, got %a"
                                Packet.pp_mismatch e Packet.pp packet Packet.pp
                                res);
                          [])))
        with exn ->
          Logs.err (fun m ->
              m "cannot reach the DNS server %a: %s" Ipaddr.pp ip
                (Printexc.to_string exn));
          [])

  let update_dns tcp lease name dns_key dns_server =
    match (dns_key, dns_server) with
    | Some (key_name, key), Some ip ->
        let key_domain = Domain_name.drop_label_exn ~amount:2 key_name in
        if Domain_name.is_subdomain ~subdomain:name ~domain:key_domain then
          let update =
            let actions =
              let a =
                (3600l, Ipaddr.V4.Set.singleton lease.Dhcp_server.Lease.addr)
              in
              Dns.Packet.Update.
                [ Remove Dns.Rr_map.(K A); Add Dns.Rr_map.(B (A, a)) ]
            in
            let update = Domain_name.Map.singleton name actions in
            (Domain_name.Map.empty, update)
          in
          send_dns_update tcp ip key key_name key_domain name update
        else (
          Logs.warn (fun m ->
              m "Requested a DNS update with %a, but key domain is %a"
                Domain_name.pp name Domain_name.pp key_domain);
          [])
    | None, _ ->
        Logs.info (fun m -> m "no DNS key provided");
        []
    | _, None ->
        Logs.info (fun m -> m "no DNS server IP provided");
        []

  let remove_dns tcp name dns_key dns_server =
    match (dns_key, dns_server) with
    | Some (key_name, key), Some ip ->
        let key_domain = Domain_name.drop_label_exn ~amount:2 key_name in
        if Domain_name.is_subdomain ~subdomain:name ~domain:key_domain then
          let update =
            let actions = Dns.Packet.Update.[ Remove Dns.Rr_map.(K A) ] in
            let update = Domain_name.Map.singleton name actions in
            (Domain_name.Map.empty, update)
          in
          ignore (send_dns_update tcp ip key key_name key_domain name update)
        else
          Logs.warn (fun m ->
              m "Requested a DNS update with %a, but key domain is %a"
                Domain_name.pp name Domain_name.pp key_domain)
    | None, _ -> Logs.info (fun m -> m "no DNS key provided")
    | _, None -> Logs.info (fun m -> m "no DNS server IP provided")

  let send_command_to_tlstunnel tcp ip _secret name cmd =
    let data = Tlstunnel.cmd_to_str cmd in
    try
      let flow = Mnet.TCP.connect ~kind:Mnet.TCP.Direct tcp (ip, 1234) in
      let write_res =
        try
          Mnet.TCP.write flow data;
          Ok ()
        with exn ->
          Mnet.TCP.close flow;
          Error (Printexc.to_string exn)
      in
      match write_res with
      | Error e ->
          Logs.err (fun m ->
              m "Failed to write to TLSTUNNEL server %a: %s" Ipaddr.pp ip e)
      | Ok () -> (
          let reply = Mnet.TCP.read flow in
          Mnet.TCP.close flow;
          match reply with
          | Error `Eof ->
              Logs.err (fun m ->
                  m "Expected an answer from TLSTUNNEL server %a, got eof"
                    Ipaddr.pp ip)
          | Error `Refused ->
              Logs.err (fun m ->
                  m "Failed to read from TLSTUNNEL server %a: refused" Ipaddr.pp
                    ip)
          | Ok chunks -> (
              match Tlstunnel.cmd_of_str (String.concat "" chunks) with
              | Ok (Result (0, _)) ->
                  Logs.app (fun m ->
                      m "recorded %a in TLSTUNNEL" Domain_name.pp name)
              | Ok (Result (n, msg)) ->
                  Logs.err (fun m ->
                      m "failed to record %a in TLSTUNNEL: %u (%s)"
                        Domain_name.pp name n msg)
              | Ok r ->
                  Logs.err (fun m ->
                      m "Expected a result from TLSTUNNEL, got %a"
                        Tlstunnel.pp_cmd r)
              | Error (`Msg msg) ->
                  Logs.err (fun m ->
                      m "error while recording %a in TLSTUNNEL: %s"
                        Domain_name.pp name msg)))
    with exn ->
      Logs.err (fun m ->
          m "cannot reach the TLSTUNNEL server %a: %s" Ipaddr.pp ip
            (Printexc.to_string exn))

  let update_tlstunnel tcp lease name tlstunnel_key tlstunnel_server =
    match Domain_name.host name with
    | Error (`Msg msg) ->
        Logs.err (fun m ->
            m "cannot construct a host from %a: %s" Domain_name.pp name msg)
    | Ok name -> (
        match (tlstunnel_key, tlstunnel_server) with
        | Some secret, Some ip ->
            let cmd =
              Tlstunnel.Add (name, Ipaddr.V4 lease.Dhcp_server.Lease.addr, 80)
            in
            send_command_to_tlstunnel tcp ip secret name cmd
        | None, _ -> Logs.info (fun m -> m "no TLSTUNNEL key provided")
        | _, None -> Logs.info (fun m -> m "no TLSTUNNEL server IP provided"))

  let remove_tlstunnel tcp name tlstunnel_key tlstunnel_server =
    match Domain_name.host name with
    | Error (`Msg msg) ->
        Logs.err (fun m ->
            m "cannot construct a host from %a: %s" Domain_name.pp name msg)
    | Ok name -> (
        match (tlstunnel_key, tlstunnel_server) with
        | Some secret, Some ip ->
            let cmd = Tlstunnel.Remove name in
            send_command_to_tlstunnel tcp ip secret name cmd
        | None, _ -> Logs.info (fun m -> m "no TLSTUNNEL key provided")
        | _, None -> Logs.info (fun m -> m "no TLSTUNNEL server IP provided"))

  let dhcp_lease_cb tcp resolver domain lease ~ours:options'
      strip_clone_from_hostname dns_key dns_server tlstunnel_key
      tlstunnel_server =
    let options = lease.Dhcp_server.Lease.client_requested_options in
    let strip_mirage_certify options =
      List.filter_map
        (function
          | Dhcp_wire.Vi_vendor_info vivso ->
              let vivso =
                List.filter_map
                  (function
                    | 49836l (*mirage_pen*), subopts ->
                        let subopts =
                          List.filter
                            (function 1, _ -> false | _ -> true)
                            subopts
                        in
                        if subopts = [] then None else Some (mirage_pen, subopts)
                    | x -> Some x)
                  vivso
              in
              if vivso = [] then None else Some (Dhcp_wire.Vi_vendor_info vivso)
          | opt -> Some opt)
        options
    in
    (match
       List.find_opt
         (function Dhcp_wire.Hostname _ -> true | _ -> false)
         options
     with
    | Some (Hostname name) ->
        (* mollymawk can create clones. if the original unikernel is called
               blog, then the clones will be named blog-clone-<int> where int >= 1
               and so when these clones request for an ip, we should register the
               ip with the same hostname as the original unikernel.*)
        let name =
          if not strip_clone_from_hostname then name
          else
            match String.split_on_char '-' name with
            | hostname :: "clone" :: _ ->
                Logs.info (fun m ->
                    m
                      "The client %s is a mollymawk clone. Setting hostname to \
                       %s"
                      name hostname);
                hostname
            | _ -> name
        in
        let trie = Resolver.primary_data resolver in
        let trie =
          insert_dns_records trie name domain
            (Ipaddr.V4 lease.Dhcp_server.Lease.addr)
        in
        Resolver.update_primary_data resolver trie
    | _ -> Logs.info (fun m -> m "no Hostname found in the DHCP request"));
    match
      match
        List.find_opt
          (function Dhcp_wire.Client_fqdn _ -> true | _ -> false)
          options
      with
      | Some (Dhcp_wire.Client_fqdn (flags, name)) ->
          if List.mem `Server_A flags && not (List.mem `No_update flags) then (
            let r = update_dns tcp lease name dns_key dns_server in
            update_tlstunnel tcp lease name tlstunnel_key tlstunnel_server;
            (Some name, r))
          else (None, [])
      | None ->
          Logs.info (fun m -> m "no client FQDN requested");
          (None, [])
      | Some _ -> assert false
    with
    | None, new_options ->
        let options' = strip_mirage_certify options' in
        Ok (options' @ new_options)
    | Some hostname, new_options ->
        if
          List.exists
            (function
              | Dhcp_wire.Vi_vendor_info vivso ->
                  List.exists
                    (function
                      | 49836l, subopts ->
                          Option.is_some (List.assoc_opt 1 subopts)
                      | _ -> false)
                    vivso
              | _ -> false)
            options'
        then
          match
            Dhcp_wire.collect_vi_vendor_class options
            |> List.assoc_opt mirage_pen
          with
          | None ->
              (* As the client is not in the list we don't need to strip *)
              Ok (options' @ new_options)
          | Some datas -> (
              match
                List.find_map
                  (fun data ->
                    match Dnsvizor_csr.decode data with
                    | Error `Not_csr -> None
                    | Error (`Msg e) ->
                        Logs.warn (fun m ->
                            m
                              "Error decoding Mirage vendor-identifying vendor \
                               class data: %s"
                              e);
                        None
                    | Ok csr -> Some csr)
                  datas
              with
              | None -> Error ()
              | Some csr -> (
                  match
                    query_certificate_or_csr tcp hostname csr dns_key dns_server
                  with
                  | Error _ -> Error ()
                  | Ok domain ->
                      (* Replace the mirage-certify option with the domain name where to
                 find the certificate. *)
                      let options' =
                        let domain =
                          Option.map Dnsvizor_csr.encode_src domain
                        in
                        assert (domain <> Some "");
                        List.map
                          (function
                            | Dhcp_wire.Vi_vendor_info vivso ->
                                let vivso =
                                  List.map
                                    (function
                                      | 49836l (*mirage_pen*), subopts ->
                                          ( mirage_pen,
                                            List.filter_map
                                              (function
                                                | 1, _ ->
                                                    Option.map
                                                      (fun d -> (1, d))
                                                      domain
                                                | subopt -> Some subopt)
                                              subopts )
                                      | x -> x)
                                    vivso
                                in
                                Dhcp_wire.Vi_vendor_info vivso
                            | opt -> opt)
                          options'
                      in
                      Ok (options' @ new_options)))
        else
          let options' = strip_mirage_certify options' in
          Ok (options' @ new_options)

  let dhcp_lease_expired tcp resolver domain lease dns_key dns_server
      tlstunnel_key tlstunnel_server =
    let options = lease.Dhcp_server.Lease.client_requested_options in
    (match
       List.find_opt
         (function Dhcp_wire.Hostname _ -> true | _ -> false)
         options
     with
    | Some (Hostname name) ->
        (* mollymawk can create clones. if the original unikernel is called blog,
            then the clones will be named blog-clone-<int> where int >= 1 and so
            when these clones request for an ip, we should register the ip with
            the same hostname as the original unikernel.*)
        let name =
          match String.split_on_char '-' name with
          | hostname :: "clone" :: _ ->
              Logs.info (fun m ->
                  m "The client %s is a mollymawk clone. Setting hostname to %s"
                    name hostname);
              hostname
          | _ -> name
        in
        let trie = Resolver.primary_data resolver in
        let trie =
          remove_dns_records trie name domain
            (Ipaddr.V4 lease.Dhcp_server.Lease.addr)
        in
        Resolver.update_primary_data resolver trie
    | _ -> Logs.info (fun m -> m "no Hostname found in the DHCP request"));
    match
      List.find_opt
        (function Dhcp_wire.Client_fqdn _ -> true | _ -> false)
        options
    with
    | Some (Dhcp_wire.Client_fqdn (flags, name)) ->
        if List.mem `Server_A flags && not (List.mem `No_update flags) then (
          remove_dns tcp name dns_key dns_server;
          remove_tlstunnel tcp name tlstunnel_key tlstunnel_server)
        else ()
    | None -> Logs.info (fun m -> m "no client FQDN requested")
    | Some _ -> assert false
end

let rng =
  let fn () =
    Mirage_crypto_rng_mkernel.(initialize (module Mirage_crypto_rng.Fortuna))
  in
  Mkernel.map fn Mkernel.[] |> Mkernel.finally Mirage_crypto_rng_mkernel.kill

(* DNSmasq configuration options *)
module Dnsmasq = struct
  open Cmdliner
  open Dnsvizor

  let s_dnsmasq = "DNSMASQ-COMPATIBLE OPTIONS"

  (* TODO support multiple dhcp-range statements *)
  let dhcp_range =
    let doc =
      Arg.info ~doc:"Enable DHCP server." ~docv:Config_parser.dhcp_range_docv
        ~docs:s_dnsmasq [ "dhcp-range" ]
    in
    Arg.(value & opt (some Config_parser.dhcp_range_c) None doc)

  let dhcp_host =
    let doc =
      Arg.info
        ~doc:
          "A static dhcp-host entry, containing the MAC address, hostname, and \
           IPv4 address."
        ~docv:Config_parser.dhcp_host_docv ~docs:s_dnsmasq [ "dhcp-host" ]
    in
    Arg.(value & opt_all Config_parser.dhcp_host_c [] doc)

  let dhcp_option =
    let doc =
      Arg.info ~doc:"A dhcp option, option code (or name) and value."
        ~docv:Config_parser.dhcp_option_docv ~docs:s_dnsmasq [ "dhcp-option" ]
    in
    Arg.(value & opt_all Config_parser.dhcp_option_c [] doc)

  let domain =
    let doc =
      Arg.info ~doc:"Domain to use." ~docv:Config_parser.domain_docv
        ~docs:s_dnsmasq [ "domain" ]
    in
    Arg.(value & opt (some Config_parser.domain_c) None doc)

  let no_hosts =
    let doc =
      Arg.info
        ~doc:
          "Don't 'read' the (synthesized) /etc/hosts (contains only --name \
           argument)"
        [ "no-hosts" ]
    in
    Arg.(value & flag doc)

  let dnssec =
    let doc =
      Arg.info ~doc:"Validate DNS replies and cache DNSSEC data."
        ~docs:s_dnsmasq [ "dnssec" ]
    in
    Arg.(value & flag doc)

  let bogus_priv =
    let doc =
      Arg.info
        ~doc:
          "Bogus private reverse lookups. Reverse lookups for private\n\
           IP ranges which are not found as DHCP lease are answered with \"no \
           such domain\". See RFC 6303, 6761 and 6762 for the address ranges \
           and domains affected."
        ~docs:s_dnsmasq [ "bogus_priv" ]
    in
    Arg.(value & flag doc)

  (* various ignored DNSmasq configuration options *)
  let interface =
    let doc =
      Arg.info ~docs:Manpage.s_none ~doc:"Interface to listen on."
        [ "interface" ]
    in
    Arg.(value & opt (some (Config_parser.ignore_c "interface")) None doc)

  let except_interface =
    let doc =
      Arg.info ~docs:Manpage.s_none ~doc:"Interface to not listen on."
        [ "except-interface" ]
    in
    Arg.(
      value & opt (some (Config_parser.ignore_c "except-interface")) None doc)

  let listen_address =
    let doc =
      Arg.info ~docs:Manpage.s_none ~doc:"IP address to listen on."
        [ "listen-address" ]
    in
    Arg.(value & opt (some (Config_parser.ignore_c "listen-address")) None doc)

  let no_dhcp_interface =
    let doc =
      Arg.info ~docs:Manpage.s_none ~doc:"Only provide DNS service on."
        [ "no-dhcp-interface" ]
    in
    Arg.(
      value & opt (some (Config_parser.ignore_c "no-dhcp-interface")) None doc)

  let bind_interfaces =
    let doc =
      Arg.info ~docs:Manpage.s_none ~doc:"Bind to interface IP address only."
        [ "bind_interfaces" ]
    in
    Arg.(value & flag doc)

  let dhcp_authoritative =
    let doc =
      Arg.info ~docs:Manpage.s_none
        ~doc:
          "Should be set when DNSvizor is definitively the only DHCP server on \
           a network. Assumed by charrua, our DHCP server implementation."
        [ "dhcp-authoritative" ]
    in
    Arg.(value & flag doc)

  let domain_needed =
    let doc =
      Arg.info ~docs:Manpage.s_none
        ~doc:
          "Never forward A or AAAA queries for plain names, without dots or \
           domain parts, to upstream nameservers. If the name is not known \
           from /etc/hosts or DHCP then a \"not found\" answer is returned."
        [ "domain-needed" ]
    in
    Arg.(value & flag doc)

  let dnsmasq_ignored =
    let open Term.Syntax in
    let+ _ = interface
    and+ _ = except_interface
    and+ _ = listen_address
    and+ _ = no_dhcp_interface
    and+ _ = bind_interfaces
    and+ _ = dhcp_authoritative
    and+ _ = domain_needed in
    ()

  let dhcp_config =
    let open Term.Syntax in
    let+ () = dnsmasq_ignored
    and+ dhcp_range = dhcp_range
    and+ dhcp_host = dhcp_host
    and+ dhcp_options = dhcp_option
    and+ domain = domain
    and+ no_hosts = no_hosts
    and+ dnssec = dnssec
    and+ bogus_priv = bogus_priv in
    (dhcp_host, dhcp_range, dhcp_options, domain, no_hosts, dnssec, bogus_priv)

  let dnsmasq dhcp_config : Config_parser.config =
    let dhcp_host, dhcp_range, dhcp_option, domain, no_hosts, dnssec, bogus_priv
        =
      dhcp_config
    in
    let ( @? ) x xs = match x with None -> xs | Some x -> x :: xs in
    Option.map (fun x -> `Dhcp_range x) dhcp_range
    @? Option.map (fun x -> `Domain x) domain
    @? (if no_hosts then Some `No_hosts else None)
    @? (if dnssec then Some `Dnssec else None)
    @? (if bogus_priv then Some `Bogus_priv else None)
    @? List.map (fun x -> `Dhcp_option x) dhcp_option
    @ List.map (fun x -> `Dhcp_host x) dhcp_host
end

let kill_stack t =
  Mnet.TCP.kill t.tcpd;
  IPv6.kill t.ipv6d;
  ICMPv4.kill t.icmpv4;
  ARPv4.kill t.arpv4d;
  Ethernet.kill t.ethd

let ethernet_handler arpv4 ipv4 ipv6 pkt =
  match pkt.Ethernet.protocol with
  | Ethernet.ARPv4 -> ARPv4.transfer arpv4 pkt
  | Ethernet.IPv4 -> IPv4.input ipv4 pkt
  | Ethernet.IPv6 -> IPv6.input ipv6 pkt

let ipv4_handler icmpv4 udp tcp ((hdr, payload) as pkt) =
  match hdr.IPv4.protocol with
  | 1 -> ICMPv4.transfer icmpv4 pkt
  | 6 ->
      let payload =
        match payload with
        | IPv4.Slice { Slice.buf; off; len } -> Bstr.sub ~off ~len buf
        | IPv4.String str -> Bstr.of_string str
      in
      let src = Ipaddr.V4 hdr.IPv4.src and dst = Ipaddr.V4 hdr.IPv4.dst in
      Mnet.TCP.handler tcp src dst payload
  | 17 -> Mnet.UDP.handler_ipv4 udp pkt
  | _ -> ()

let ipv6_handler _ipv6 udp tcp ~protocol src dst payload =
  let payload =
    match payload with
    | IPv6.Slice { Slice.buf; off; len } -> Bstr.sub ~off ~len buf
    | IPv6.String str -> Bstr.of_string str
  in
  match protocol with
  | 6 ->
      let src = Ipaddr.V6 src and dst = Ipaddr.V6 dst in
      Mnet.TCP.handler tcp src dst payload
  | 17 -> Mnet.UDP.handler_ipv6 udp src dst payload
  | _ -> ()

let setup_stack ~name ipv4 gateway ipv6 ipv6_gateway =
  let fn mnet () =
    let net = Net.connect mnet in
    let mac = Net.mac net in
    let connect () =
      let ( let* ) = Result.bind in
      let* ethd, eth = Ethernet.create ~mtu:(Mkernel.Net.mtu mnet) mac mnet in
      let ipaddr = Ipaddr.V4.Prefix.address ipv4 in
      let* arpv4d, arpv4 = ARPv4.create ~ipaddr eth in
      let* ipv4_state = IPv4.create eth arpv4 ?gateway ~cidr:ipv4 () in
      let* ipv6_state, ipv6d = IPv6.create eth ipv6 ?gateway:ipv6_gateway in
      let icmpv4 = ICMPv4.handler ipv4_state in
      let tcpd, tcp = Mnet.TCP.create ~name ipv4_state ipv6_state in
      let udp = Mnet.UDP.create ipv4_state ipv6_state in
      IPv4.set_handler ipv4_state (ipv4_handler icmpv4 udp tcp);
      IPv6.set_handler ipv6_state (ipv6_handler ipv6_state udp tcp);
      let fn = ethernet_handler arpv4 ipv4_state ipv6_state in
      Ethernet.set_handler eth (Net.on_packet net);
      Ethernet.extend_handler_with eth fn;
      let stack =
        {
          ethd;
          arpv4d;
          icmpv4;
          ipv6d;
          tcpd;
          ipv4 = ipv4_state;
          ipv6 = ipv6_state;
        }
      in
      Ok (stack, net, ipv4, gateway, tcp, udp)
    in
    match connect () with
    | Ok res -> res
    | Error `MTU_too_small ->
        failwith "Failed to initialize network stack: MTU too small"
  in
  Mkernel.(map fn [ net name ])
  |> Mkernel.finally (fun (stack, _, _, _, _, _) -> kill_stack stack)

let setup_stack name =
  let open Cmdliner.Term in
  const (setup_stack ~name)
  $ Mnet_cli.ipv4 $ Mnet_cli.ipv4_gateway $ Mnet_cli.ipv6
  $ Mnet_cli.ipv6_gateway

let ca_key_doc =
  "The seed (base64 encoded) used to generate the private key for the \
   certificate. The seed can be prepended by the type of the key (rsa or \
   ed25519) plus a colon. For a RSA key, the user can also specify bits: \
   \"rsa:4096:foo=\"."

(** nameserver_of_string is copied from dns_client_mirage
    https://github.com/mirage/ocaml-dns/blob/main/mirage/client/dns_client_mirage.ml#L76-L117
    and slightly modifieed. *)
let nameserver_of_string str =
  let ( let* ) = Result.bind in
  match String.split_on_char ':' str with
  | "tls" :: rest -> (
      let str = String.concat ":" rest in
      match String.split_on_char '!' str with
      | [ nameserver ] ->
          let* ipaddr, port =
            Ipaddr.with_port_of_string ~default:853 nameserver
          in
          let* authenticator = ca_certs_authenticator () in
          let* tls = Tls.Config.client ~authenticator () in
          Ok (`Tcp, `Tls (tls, ipaddr, port))
      | nameserver :: opt_hostname :: authenticator ->
          let* ipaddr, port =
            Ipaddr.with_port_of_string ~default:853 nameserver
          in
          let peer_name, data =
            match
              let* dn = Domain_name.of_string opt_hostname in
              Domain_name.host dn
            with
            | Ok hostname -> (Some hostname, String.concat "!" authenticator)
            | Error _ ->
                (None, String.concat "!" (opt_hostname :: authenticator))
          in
          let* authenticator =
            if data = "" then ca_certs_authenticator ()
            else
              let* a = X509.Authenticator.of_string data in
              Ok (a (fun () -> Some (Mkernel.now ())))
          in
          let* tls = Tls.Config.client ~authenticator ?peer_name () in
          Ok (`Tcp, `Tls (tls, ipaddr, port))
      | [] -> assert false)
  | "tcp" :: nameserver ->
      let str = String.concat ":" nameserver in
      let* ipaddr, port = Ipaddr.with_port_of_string ~default:53 str in
      Ok (`Tcp, `Plaintext (ipaddr, port))
  | "udp" :: nameserver ->
      let str = String.concat ":" nameserver in
      let* ipaddr, port = Ipaddr.with_port_of_string ~default:53 str in
      Ok (`Udp, `Plaintext (ipaddr, port))
  | _ -> Error (`Msg ("Unable to decode nameserver " ^ str))

let run stack dns_cache dns_upstream dns_blocklist dns_block
    strip_clone_from_hostname _accept_router_advertisements hostname
    tlstunnel_server tlstunnel_key dns_server dns_key ca_key no_tls
    opportunistic_tls qname_minimisation mirage_dhcp dhcp_config mirage_certify
    _name password https_port =
  Mkernel.(run [ rng; stack ])
  @@ fun _rng (stack, net, ipv4, ipv4_gateway, tcp, udp) () ->
  let ( let@ ) finally fn = Fun.protect ~finally fn in
  let mac = Net.mac net in
  let parsed_config = Dnsmasq.dnsmasq dhcp_config in
  let configuration, dhcp_config, domain, no_hosts, dnssec, add_reserved =
    match
      of_commandline mac parsed_config ipv4 ipv4_gateway mirage_dhcp
        mirage_certify
    with
    | Ok r -> r
    | Error e ->
        Logs.err (fun m -> m "Bad configuration: %s" e);
        invalid_arg e
  in
  let hed, he = Mnet_happy_eyeballs.create tcp in
  let@ () = fun () -> Mnet_happy_eyeballs.kill hed in
  let dns_stack = Mnet_dns.Transport.stack udp he in
  let nameservers =
    match dns_upstream with
    | None -> None
    | Some ns -> (
        match nameserver_of_string ns with
        | Ok (proto, io_addr) -> Some (proto, [ io_addr ])
        | Error (`Msg e) ->
            Logs.err (fun m -> m "Bad --dns-upstream %S: %s" ns e);
            invalid_arg e)
  in
  let dns_client =
    Mnet_dns.create ?cache_size:dns_cache ?nameservers dns_stack
  in
  let dns_transport = Mnet_dns.transport dns_client in
  let@ () = fun () -> Mnet_dns.Transport.kill dns_transport in
  let getaddrinfo v4_or_v6 nam =
    match v4_or_v6 with
    | `A ->
        Mnet_dns.getaddrinfo dns_client Dns.Rr_map.A nam
        |> Result.map (fun (_ttl, v4s) ->
            Ipaddr.V4.Set.to_seq v4s
            |> Seq.map (fun v4 -> Ipaddr.V4 v4)
            |> Ipaddr.Set.of_seq)
    | `AAAA ->
        Mnet_dns.getaddrinfo dns_client Dns.Rr_map.Aaaa nam
        |> Result.map (fun (_ttl, v6s) ->
            Ipaddr.V6.Set.to_seq v6s
            |> Seq.map (fun v6 -> Ipaddr.V6 v6)
            |> Ipaddr.Set.of_seq)
  in
  Mnet_happy_eyeballs.inject he getaddrinfo;
  let reporter = Metrics.cache_reporter () in
  Metrics.set_reporter reporter;
  let used_metrics =
    [ "dns-resolver"; "dns-cache"; "dns-resolver-timings"; "memory"; "gc" ]
  in
  List.iter
    (fun src_name ->
      match lookup_src_by_name src_name with
      | None -> Logs.warn (fun m -> m "couldn't find metrics src %s" src_name)
      | Some src -> Metrics.Src.enable src)
    used_metrics;
  let primary_t =
    let trie = insert_dns_rev_soa Dns_trie.empty (configured_ips stack) in
    let trie =
      List.fold_left
        (Blocklist.add_single_block "boot-parameter")
        trie dns_block
    in
    Dns_server.Primary.create ~trie_cache_entries:0
      ~rng:Mirage_crypto_rng.generate trie
  in
  (match password with
  | None ->
      Logs.warn (fun m ->
          m
            "No password specified, endpoints requiring authentication won't \
             be accessible.")
  | Some _ -> ());
  (if no_tls then
     Logs.warn (fun m ->
         m
           "TLS is disabled, no HTTPS management interface, and no \
            DNS-over-TLS and DNS-over-HTTPS will be available.")
   else
     match ca_key with
     | None ->
         Logs.err (fun m ->
             m "Neither --no-tls nor --ca-seed specified. %s" ca_key_doc);
         invalid_arg "Missing --ca-seed or --no-tls"
     | Some _ -> ());
  let t =
    {
      stack;
      net;
      mac;
      ipv4;
      ipv4_gateway;
      mirage_dhcp;
      mirage_certify;
      domain = None;
      hosts = [];
      configuration;
    }
  in
  let _clean_prm = Miou.async (clean_dhcp_db net) in
  let features, stub =
    match dns_upstream with
    | None ->
        Logs.info (fun m -> m "using a recursive resolver");
        let features =
          (if dnssec then [ `Dnssec ] else [])
          @ (if qname_minimisation then [ `Qname_minimisation ] else [])
          @
          if opportunistic_tls then [ `Opportunistic_tls_authoritative ] else []
        in
        (features, None)
    | Some ns ->
        Logs.info (fun m -> m "using a stub resolver, forwarding to %s" ns);
        if dnssec then
          Logs.warn (fun m -> m "ignoring DNSSec, using a stub resolver");
        if qname_minimisation then
          Logs.warn (fun m ->
              m "ignoring qname minimisation, using a stub resolver");
        if opportunistic_tls then
          Logs.warn (fun m ->
              m "ignoring opportunistic TLS, using a stub resolver");
        ([], Some dns_client)
  in
  let resolver, resolver_daemon =
    Resolver.create ~add_reserved ~features ?cache_size:dns_cache ?stub tcp udp
      primary_t
  in
  let@ () = fun () -> Resolver.kill resolver_daemon in
  net.lease_acquired <-
    (fun lease ~pkt:_ ~ours ->
      Dhcp_dns.dhcp_lease_cb tcp resolver domain lease ~ours
        strip_clone_from_hostname dns_key dns_server tlstunnel_key
        tlstunnel_server);
  net.lease_expired <-
    (fun lease ->
      Dhcp_dns.dhcp_lease_expired tcp resolver domain lease dns_key dns_server
        tlstunnel_key tlstunnel_server);
  net.config <- Some dhcp_config;
  Daemon.update_dns_for_static_hosts t domain resolver no_hosts hostname;
  Daemon.start_resolver t resolver tcp he dns_blocklist hostname ca_key no_tls
    https_port password

open Cmdliner

let accept_router_advertisements =
  let doc =
    Arg.info ~docs:Manpage.s_none
      ~doc:
        "Controls whether to listen to and process Router Advertisement (RA) \
         messages sent by other routers on the local network for IPv6"
      [ "accept-router-advertisements" ]
  in
  Arg.(value & flag doc)

let dns_cache =
  let doc = Arg.info ~doc:"DNS cache size" [ "dns-cache" ] in
  Arg.(value & opt (some int) None doc)

let dns_upstream =
  let doc =
    Arg.info
      ~doc:
        "Upstream DNS resolver (if specified, a stub resolver is used instead \
         of a recursive)"
      [ "dns-upstream" ]
  in
  Arg.(value & opt (some string) None doc)

let dns_blocklist =
  let doc =
    Arg.info ~doc:"A web address to fetch DNS block lists from."
      [ "dns-blocklist-url" ]
  in
  Arg.(value & opt_all string [] doc)

let dns_block =
  let doc = Arg.info ~doc:"A domain to block." [ "dns-block" ] in
  let domain = Arg.conv (Domain_name.of_string, Domain_name.pp) in
  Arg.(value & opt_all domain [] doc)

let strip_clone_from_hostname =
  let doc =
    Arg.info
      ~doc:
        "When registering hostnames to DNS, strip \"-clone-*\" from the \
         hostname. This is for interoperation with mollymawk scaling up."
      [ "strip-clone-from-hostname" ]
  in
  Arg.(value & flag doc)

module Dhcp_ext = struct
  open Dnsvizor

  let docs = "MIRAGE-SPECIFIC DHCP OPTIONS"

  let mirage_metrics_sink =
    let doc =
      let doc = "Mirage metrics sink." in
      Arg.info ~doc ~docs ~docv:Config_parser.mirage_metrics_sink_docv
        [ "mirage-metrics-sink" ]
    in
    Arg.(value & opt_all Config_parser.mirage_metrics_sink_c [] doc)

  let mirage_vivso =
    let doc =
      let doc =
        "Mirage Vendor-Identifying vendor-specific option. This uses the \
         MirageOS private enterprise number 49836."
      in
      Arg.info ~doc ~docs ~docv:Config_parser.mirage_vivso_docv
        [ "mirage-vivso" ]
    in
    Arg.(value & opt_all Config_parser.mirage_vivso_c [] doc)

  let mirage_certify =
    let doc =
      let doc =
        "Mirage dns-certify. Allow hosts matching the given tags to acquire a \
         certificate using  ACME DNS-01 challenge. The format is: macaddr."
      in
      Arg.info ~doc ~docs ~docv:Config_parser.mirage_certify_docv
        [ "mirage-certify" ]
    in
    Arg.(value & opt_all Config_parser.mirage_certify_c [] doc)
end

let mirage_dhcp =
  let open Cmdliner.Term.Syntax in
  let+ metrics_sinks = Dhcp_ext.mirage_metrics_sink
  and+ vivso = Dhcp_ext.mirage_vivso in
  let metrics_sink_default, metrics_sinks =
    let option sink =
      Dhcp_wire.Vi_vendor_info [ (mirage_pen, [ (0, sink) ]) ]
    in
    List.fold_left
      (fun (default, tagged) -> function
        | { Dnsvizor.Config_parser.tags = []; sink } ->
            (option sink :: default, tagged)
        | { tags = _ :: _ as tags; sink } ->
            let tags = Tags.of_list tags in
            ( default,
              TagsMap.update tags
                (function
                  | None -> Some [ option sink ]
                  | Some options -> Some (option sink :: options))
                tagged ))
      ([], TagsMap.empty) metrics_sinks
  in
  let default_vivso, vivso =
    let option code data =
      Dhcp_wire.Vi_vendor_info [ (mirage_pen, [ (code, data) ]) ]
    in
    List.fold_left
      (fun (default, tagged) -> function
        | { Dnsvizor.Config_parser.tags = []; subopt_code; subopt_data } ->
            (option subopt_code subopt_data :: default, tagged)
        | { tags = _ :: _ as tags; subopt_code; subopt_data } ->
            let tags = Tags.of_list tags in
            ( default,
              TagsMap.update tags
                (function
                  | None -> Some [ option subopt_code subopt_data ]
                  | Some options ->
                      Some (option subopt_code subopt_data :: options))
                tagged ))
      ([], TagsMap.empty) vivso
  in
  (metrics_sink_default @ default_vivso, merge_tagged metrics_sinks vivso)

let qname_minimisation =
  let doc =
    Arg.info ~doc:"Use qname minimisation (RFC 9156)." [ "qname-minimisation" ]
  in
  Arg.(value & flag doc)

let opportunistic_tls =
  let doc =
    Arg.info
      ~doc:
        "Use opportunistic TLS from recursive resolver to authoriative (RFC \
         9539)."
      [ "opportunistic-tls-authoritative" ]
  in
  Arg.(value & flag doc)

let https_port =
  let doc = Arg.info ~doc:"The HTTPS port." [ "https-port" ] in
  Arg.(value & opt int 443 & doc)

let no_tls =
  let doc =
    Arg.info ~doc:"Disable TLS (HTTPS server and DNS-over-TLS/DNS-over-HTTPS)"
      [ "no-tls" ]
  in
  Arg.(value & flag doc)

let valid_bits str =
  try
    let bits = int_of_string str in
    bits >= 89
  with _ -> false

let ca_key =
  let ( let* ) = Result.bind in
  let parser str =
    match String.split_on_char ':' str with
    | "rsa" :: bits :: seed when valid_bits bits ->
        let bits = int_of_string bits in
        let seed = String.concat ":" seed in
        let* seed = Base64.decode seed in
        let g = Mirage_crypto_rng.(create ~seed (module Fortuna)) in
        Ok (str, `RSA (Mirage_crypto_pk.Rsa.generate ~g ~bits ()))
    | "ed25519" :: seed ->
        let seed = String.concat ":" seed in
        let* seed = Base64.decode seed in
        let g = Mirage_crypto_rng.(create ~seed (module Fortuna)) in
        let pk, _ = Mirage_crypto_ec.Ed25519.generate ~g () in
        Ok (str, `ED25519 pk)
    | "rsa" :: seed | seed ->
        let seed = String.concat ":" seed in
        let* seed = Base64.decode seed in
        let g = Mirage_crypto_rng.(create ~seed (module Fortuna)) in
        Ok (str, `RSA (Mirage_crypto_pk.Rsa.generate ~g ~bits:4096 ()))
  in
  let pp ppf (str, _) = Fmt.string ppf str in
  Arg.(
    value
    & opt (some (conv (parser, pp))) None
    & info [ "ca-seed" ] ~doc:ca_key_doc)

let password =
  let doc = Arg.info ~doc:"Password used for authentication" [ "password" ] in
  Arg.(value & opt (some string) None doc)

let hostname =
  let ( let* ) = Result.bind in
  let parser str =
    let* dn = Domain_name.of_string str in
    Domain_name.host dn
  in
  let pp = Domain_name.pp in
  let domain_name = Arg.conv (parser, pp) in
  let doc =
    "The hostname (SNI for the certificate, entry in DNS) of the unikernel."
  in
  Arg.(
    required
    & opt (some domain_name)
        (Some Domain_name.(of_string_exn "dnsvizor" |> host_exn))
    & info [ "hostname" ] ~doc)

let key_v =
  Arg.conv ~docv:"HOST:HASH:DATA"
    Dns.Dnskey.
      (name_key_of_string, fun ppf v -> Fmt.string ppf (name_key_to_string v))

let dns_key =
  let doc =
    "The nsupdate key to use for updating the name server whenever a client \
     requests this (via DHCP FQDN, RFC 4702)"
  in
  Arg.(value & opt (some key_v) None & info ~doc [ "dns-key" ])

let ipaddr = Arg.conv (Ipaddr.of_string, Ipaddr.pp)

let dns_server =
  let doc = "The IP address of the DNS server to update with new host names" in
  Arg.(value & opt (some ipaddr) None & info ~doc [ "dns-server" ])

let tlstunnel_key =
  let doc =
    "The shared secret of the TLSTUNNEL server to update with new host names"
  in
  Arg.(value & opt (some string) None & info ~doc [ "tlstunnel-key" ])

let tlstunnel_server =
  let doc = "The IP address of the TLSTUNNEL server" in
  Arg.(value & opt (some ipaddr) None & info ~doc [ "tlstunnel-server" ])

let name =
  let doc = "The name of the unikernel" in
  let open Arg in
  value & opt string "dnsvizor" & info [ "name" ] ~doc ~docv:"NAME"

let term =
  let open Term in
  const (fun _ -> run)
  $ Mnet_cli.setup_logs $ setup_stack "service" $ dns_cache $ dns_upstream
  $ dns_blocklist $ dns_block $ strip_clone_from_hostname
  $ accept_router_advertisements $ hostname $ tlstunnel_server $ tlstunnel_key
  $ dns_server $ dns_key $ ca_key $ no_tls $ opportunistic_tls
  $ qname_minimisation $ mirage_dhcp $ Dnsmasq.dhcp_config
  $ Dhcp_ext.mirage_certify $ name $ password $ https_port

let cmd =
  let info = Cmd.info "dnsvizor" in
  Cmd.v info term

let () = Cmd.(exit @@ eval cmd)
