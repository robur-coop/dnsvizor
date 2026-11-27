(* originally copied and adapted from https://github.com/dinosaure/annuaire/blob/523dfffc367658acac6dba360af4abc597a1b950/unikernels/resolver.ml with an MIT license: https://github.com/dinosaure/annuaire/blob/main/LICENSE.md, the code which is originally written by Romain Calascibetta *)

(* XXX(dinosaure): design & implementation

   The design and implementation of the DNS resolver is as follows:
   - A DNS resolver can respond to queries from UDP, TCP and possibly TLS (if a
     TLS configuration is offered).
   - A DNS resolver can send queries and wait for responses from DNS servers via
     UDP, TCP or TLS (if the [opportunistict-tls-authoritative] option is given)

   Thus, a DNS resolver acts as a server on one side but also as a client on
   the other side with authoritative DNS servers.

   The implementation is therefore divided into several parts dealing
   exclusively with the client side and the server side. We will now explain a
   notable difference between UDP and TCP and/or TLS communication.

   With regard to UDP communication, the server waits for queries and our
   [Dns_resolver.t] state will respond to these queries as soon as it has the
   opportunity. This state is responsible for correctly linking the responses
   to the queries (in particular by the DNS packet ID).

   These queries may require our resolver to also send these queries to other
   authoritative DNS servers. In this case, we send these queries to the
   servers and then wait for a response, which we then send to our
   [Dns_resolver.t] state. [handle_query3] implements querying an external
   authoritative DNS server and transferring the response to our state.

   With regard to TCP/TLS, the process is a little more complex. This is
   because the cost of initiating a TCP/TLS connection is not insignificant. If
   we need to send a query to a DNS server via TCP/TLS, we can possibly reuse an
   already initiated connection instead of initiating a new one. Thus, the
   connection to a DNS server via TCP/TLS is managed by the [new_connection]
   function (with an abstraction on TCP/TLS). This task has two subtasks: a
   [reader] that does not exceed 2 seconds and a packet [writer] according to a
   queue.

   The objective is to be able to take the opportunity to send packets "at the
   same time" while attempting to read several packets from the external
   authoritative DNS server (still within the 2-second limit). In this way,
   sending a query to an external authoritative DNS server first involves
   searching for an active connection with that server (see our [t.outs]). If
   one is found, an attempt is made to notify the task, using [Qout.t], of the
   sending of a new query. At the same time, DNS packets are read from this
   external authoritative DNS server and the task ends after 2 seconds. This
   task of reading/writing to an external authoritative DNS server is
   implemented in the [new_connection] function.

   The attempt to search for an already active connection with the external
   authoritative DNS server is implemented in the [handle_query0] function and
   in the [try_on_existing_connections].

   If the query could not be sent (because the 1 seconds elapsed before anything
   could be written), an attempt is made to create a new TCP connection with
   the external authoritative DNS server (this attempt is implemented in
   [handle_query2]). Finally, if the query still cannot be sent, a last attempt
   is made by sending the query via UDP ([handle_query3]).

   ---

   From an observation, it seems slow to trust only on TCP/TLS connections. So
   we do both: we try to send the packet via TCP/TLS and we also send the packet
   via UDP. We see then which one is faster.

   ---

   In other words, if a query must be sent via TCP (without [opportunistic]
   mode), here are the three attempts:
   - [handle_query0]: to see if there is already an active connection
   - [handle_query2]: if there is no connection, a new one is created
   - [handle_query3]: if the TCP connection is impossible, we try via UDP

   In the case of the TCP/TLS server, a task is used to retrieve new clients
   and for each client, we instantiate a new task implemented by the
   [incoming_connection] function, which retrieves the queries and potentially
   responds until the client decides to close the connection.

   All these operations have one thing in common: transmitting queries
   (server side) and responses (client side) to our state. To do this, a
   [tick] task exists and waits for packets for 2 seconds and re-dispatches the
   questions to existing clients or creates new client tasks to external DNS
   servers and re-dispatches the responses to active connections with our
   clients who asked us the questions or directly via a simple UDP packet. *)

let src = Logs.Src.create "pagejaune.resolver"

module Log = (val Logs.src_log src : Logs.LOG)

type query_info = {
  fin : Ptime.t;
  question : Dns.Packet.Question.t;
  src : Ipaddr.t;
  rcode : Dns.Rcode.t;
  time_taken : int64;
  status : string;
}

type pktin = {
  conn : [ `Udp | `Tcp ];
  dst : Ipaddr.t;
  port : int;
  data : string;
  mono : int64;
  wall : Ptime.t;
  query : bool;
}

type pktout = { ivar : bool Miou.Computation.t; packet : string }

module Qout = struct
  type t = {
    queue : pktout Queue.t;
    mutex : Miou.Mutex.t;
    condition : Miou.Condition.t;
  }

  let create () =
    {
      queue = Queue.create ();
      mutex = Miou.Mutex.create ();
      condition = Miou.Condition.create ();
    }

  let push t packet =
    let ivar = Miou.Computation.create () in
    Miou.Mutex.protect t.mutex @@ fun () ->
    Queue.push { ivar; packet } t.queue;
    Miou.Condition.signal t.condition;
    ivar

  let consume ~fn t =
    Miou.Mutex.protect t.mutex @@ fun () ->
    while Queue.is_empty t.queue do
      Miou.Condition.wait t.condition t.mutex
    done;
    (* NOTE(dinosaure): It is very important to use [peek]/[drop] here rather
       than [pop] because we are certain to have consumed [pktout] only after
       [fn] is complete. However, [fn] can be interleaved with several effects
       (which involve suspensions and give Miou a chance to cancel the task in
       the middle of [fn]).

       The associated finaliser ([cancel]) cleans everything up nicely (and
       ensures that all [Miou.Computation.t] are filled!) but we must take care
       not to lose a [pktout] during a cancellation. *)
    let rec go () =
      match Queue.peek t.queue with
      | pktout ->
          fn pktout;
          Queue.drop t.queue;
          go ()
      | exception Queue.Empty -> ()
    in
    go ()

  let cancel ~fn t =
    Miou.Mutex.protect t.mutex @@ fun () -> Queue.iter fn t.queue
end

type qout = pktout Queue.t

type stub = {
  mutable server : Dns_server.t;
  client : Mnet_dns.t;
  mutable clients : Ipaddr.Set.t;
  record_clients : bool;
}

type mode = Recursive of Dns_resolver.t | Stub of stub

type t = {
  mutable state : mode;
  timer : int;
  outs : (Ipaddr.t, [ `TCP | `TLS ] * Qout.t) Hashtbl.t;
  ins : (Ipaddr.t * int, Qout.t) Hashtbl.t;
  user's_space :
    ( Ipaddr.t * int,
      [ `Close | `Data of int32 * string ] Miou.Computation.t )
    Hashtbl.t;
  mutex : Miou.Mutex.t;
  condition : Miou.Condition.t;
  queue : pktin Queue.t;
  query_mutex : Miou.Mutex.t;
  query_condition : Miou.Condition.t;
  mutable last_query : query_info option;
  mutable tls : Tls.Config.server option;
  mutable tls_server : unit Miou.t option;
  tcp : Mnet.TCP.state;
  udp : Mnet.UDP.state;
  cfg : Tls.Config.client;
  opportunistic : bool;
  orphans : unit Miou.orphans;
}

exception Timeout

let with_timeout ~timeout fn =
  let prm0 =
    Miou.async @@ fun () ->
    Mkernel.sleep timeout;
    raise Timeout
  in
  let prm1 = Miou.async fn in
  match Miou.await_first [ prm0; prm1 ] with
  | Error Timeout -> Error `Timeout
  | Ok value -> Ok value
  | Error exn -> Error (`Exn exn)

let _500ms = 500_000_000
let _1s = 1_000_000_000
let _2s = 2_000_000_000
let _10s = 10_000_000_000
let _2d = Float.to_int 1.728e+14

module type FLOW = sig
  type flow

  val connect : t -> Ipaddr.t * int -> flow
  val peers : flow -> (Ipaddr.t * int) * (Ipaddr.t * int)
  val really_read : flow -> ?off:int -> ?len:int -> bytes -> unit
  val close : flow -> unit
  val write : flow -> ?off:int -> ?len:int -> string -> unit
end

(* NOTE(dinosaure): [Mnet.TCP.input] fills its internal ring-buffer only when
   it is empty, and with what [utcp] holds into its receive queue. This queue
   can not be larger than [Params.so_rcvbuf] (65535 bytes). A limit of
   [0x10000] bytes ensures that we never reach it. *)
let kind = Mnet.TCP.buffer ~limit:(Some 0x10000) 0x1000

module A = struct
  include Mnet.TCP

  type flow = Mnet.TCP.buffer Mnet.TCP.flow

  let really_read = really_input

  let connect t (dst, port) =
    let fn () = connect ~kind t.tcp (dst, port) in
    match with_timeout ~timeout:_1s fn with
    | Ok flow -> flow
    | Error `Timeout -> raise Timeout
    | Error (`Exn exn) -> raise exn
end

module B = struct
  include Mnet_tls

  type flow = t

  let peers flow = Mnet.TCP.peers (file_descr flow)

  let connect t (dst, port) =
    let fn () =
      let flow = Mnet.TCP.connect ~kind:Mnet.TCP.direct t.tcp (dst, port) in
      client_of_fd t.cfg flow
    in
    match with_timeout ~timeout:_500ms fn with
    | Ok flow -> flow
    | Error `Timeout -> raise Timeout
    | Error (`Exn exn) -> raise exn
end

let incoming_connection : type flow.
    (module FLOW with type flow = flow) -> t -> Qout.t -> flow -> unit =
 fun (module Flow) ->
  ();
  fun t qout flow ->
    let _, (dst, port) = Flow.peers flow in
    Log.debug (fun m -> m "new conn/DNS packet from %a:%d" Ipaddr.pp dst port);
    let finally (qout, flow) =
      let fn { ivar; _ } = ignore (Miou.Computation.try_return ivar false) in
      Qout.cancel ~fn qout;
      Hashtbl.remove t.ins (dst, port);
      try Flow.close flow with _ -> ()
    in
    let o = Miou.Ownership.create ~finally (qout, flow) in
    Miou.Ownership.own o;
    let rec reader () =
      let hdr = Bytes.create 2 in
      let fn () = Flow.really_read flow hdr in
      begin match with_timeout ~timeout:_10s fn with
      | Ok () -> ()
      | Error `Timeout -> raise Timeout
      | Error (`Exn exn) -> raise exn
      end;
      let len = Bytes.get_uint16_be hdr 0 in
      let buf = Bytes.create len in
      Flow.really_read flow buf;
      let () =
        Miou.Mutex.protect t.mutex @@ fun () ->
        let data = Bytes.unsafe_to_string buf in
        let conn = `Tcp in
        let mono = Int64.of_int (Mkernel.clock_monotonic ()) in
        let wall = Mkernel.now () in
        let query = true in
        let pkt = { conn; dst; port; data; mono; wall; query } in
        Queue.push pkt t.queue;
        Miou.Condition.signal t.condition
      in
      reader ()
    in
    let rec writer () =
      let fn { packet; ivar } =
        Flow.write flow packet;
        assert (Miou.Computation.try_return ivar true)
      in
      Qout.consume ~fn qout;
      writer ()
    in
    let prm0 = Miou.async reader and prm1 = Miou.async writer in
    (* NOTE(dinosaure): here, we already safely close our incoming flow with
       our [finally] function. If [prm0] fails (due to a reading error) and/or
       [prm1] fails (due to a writing error), we close our incoming flow and
       we report the remaining packets that we have not yet been able to send as
       not having been sent. *)
    ignore (Miou.await_first [ prm0; prm1 ]);
    finally (qout, flow);
    Miou.Ownership.disown o

let incoming_tcp_connection = incoming_connection (module A)
let incoming_tls_connection = incoming_connection (module B)

let new_connection : type flow.
    (module FLOW with type flow = flow) -> t -> Qout.t -> Ipaddr.t * int -> unit
    =
 fun (module Flow) ->
  ();
  fun t qout (dst, port) ->
    let finally0 qout =
      Log.debug (fun m ->
          m "%a:%d errored, clean-up everything" Ipaddr.pp dst port);
      let fn { ivar; _ } = ignore (Miou.Computation.try_return ivar false) in
      Qout.cancel ~fn qout;
      Hashtbl.remove t.outs dst
    in
    let o0 = Miou.Ownership.create ~finally:finally0 qout in
    Miou.Ownership.own o0;
    Log.debug (fun m -> m "new connection to %a:%d" Ipaddr.pp dst port);
    let flow =
      try Flow.connect t (dst, port) with
      | Timeout as exn ->
          Log.debug (fun m ->
              m "Connection timeout to %a:%d" Ipaddr.pp dst port);
          raise exn
      | exn ->
          Log.err (fun m ->
              m "Got an error while connecting to %a:%d: %s" Ipaddr.pp dst port
                (Printexc.to_string exn));
          raise exn
    in
    Log.debug (fun m -> m "connected to %a:%d" Ipaddr.pp dst port);
    let finally1 flow = try Flow.close flow with _ -> () in
    let o1 = Miou.Ownership.create ~finally:finally1 flow in
    Miou.Ownership.own o1;
    let rec reader () =
      let hdr = Bytes.create 2 in
      Flow.really_read flow hdr;
      let len = Bytes.get_uint16_be hdr 0 in
      let buf = Bytes.create len in
      Flow.really_read flow buf;
      let () =
        Miou.Mutex.protect t.mutex @@ fun () ->
        let data = Bytes.unsafe_to_string buf in
        Log.debug (fun m -> m "<- @[<hov>%a@]" (Hxd_string.pp Hxd.default) data);
        let conn = `Tcp in
        let mono = Int64.of_int (Mkernel.clock_monotonic ()) in
        let wall = Mkernel.now () in
        let query = false in
        let pkt = { conn; dst; port; data; mono; wall; query } in
        Queue.push pkt t.queue;
        Miou.Condition.signal t.condition
      in
      reader ()
    in
    let rec writer () =
      let fn { packet; ivar } =
        let len = Bytes.create 2 in
        Bytes.set_uint16_be len 0 (String.length packet);
        Flow.write flow (Bytes.unsafe_to_string len);
        Flow.write flow packet;
        assert (Miou.Computation.try_return ivar true)
      in
      Qout.consume ~fn qout;
      writer ()
    in
    let bounded_reader () =
      match with_timeout ~timeout:_2s reader with
      | Ok () -> ()
      | Error `Timeout -> ()
      | Error (`Exn exn) ->
          Log.err (fun m ->
              m "Unexpected exception from the reader on %a:%d: %s" Ipaddr.pp
                dst port (Printexc.to_string exn))
    in
    (* TODO(dinosaure): move [o0] to [prm0]. *)
    let prm0 = Miou.async writer in
    let prm1 = Miou.async bounded_reader in
    ignore (Miou.await_first [ prm0; prm1 ]);
    ignore (finally1 flow);
    Miou.Ownership.disown o1;
    ignore (finally0 qout);
    Miou.Ownership.disown o0

let new_tcp_connection = new_connection (module A)
let new_tls_connection = new_connection (module B)

(*/*)

let random_src_port =
  let buf = Bytes.create 2 in
  fun () ->
    Mirage_crypto_rng.generate_into buf 2;
    Bytes.get_uint16_ne buf 0

let handle_query3 t (_protocol, dst, data) =
  let ( let* ) = Result.bind in
  let src_port = random_src_port () in
  Log.debug (fun m -> m "query *:%d -> %a:%d" src_port Ipaddr.pp dst 53);
  let* () = Mnet.UDP.sendto t.udp ~dst ~src_port ~port:53 data in
  let buf = Bytes.create 4096 in
  (* NOTE(dinosaure): Loop until we receive a packet from the IP we actually
     queried, or hit the timeout. Anything from a different peer is silently
     dropped: an attacker who guesses [src_port] could otherwise inject
     responses (or cache poisoning attempts) on the queue, where
     [Dns_resolver.handle_buf] would still have to cycles validating them. *)
  let fn () = Mnet.UDP.recvfrom t.udp ~port:src_port buf in
  let rec go () =
    let* len, (peer, _) = with_timeout ~timeout:_2s fn in
    if not (Ipaddr.compare peer dst = 0) then begin
      Log.warn (fun m ->
          m "dropping spoofed/unexpected UDP from %a (expected %a)" Ipaddr.pp
            peer Ipaddr.pp dst);
      go ()
    end
    else Ok len
  in
  let* len = go () in
  let data = Bytes.sub_string buf 0 len in
  let conn = `Udp in
  let mono = Int64.of_int (Mkernel.clock_monotonic ()) in
  let wall = Mkernel.now () in
  let query = false in
  Log.debug (fun m ->
      m "new answer from *:%d -> %a:%d (mono: %Ldns, wall: %a)" src_port
        Ipaddr.pp dst 53 mono (Ptime.pp_human ()) wall);
  Log.debug (fun m -> m "<~ @[<hov>%a@]" (Hxd_string.pp Hxd.default) data);
  let pkt = { conn; dst; port = 53; data; mono; wall; query } in
  Miou.Mutex.protect t.mutex @@ fun () ->
  Queue.push pkt t.queue;
  Miou.Condition.signal t.condition;
  Ok ()

let handle_query3 t elt =
  ignore
    begin
      Miou.async ~orphans:t.orphans @@ fun () ->
      match handle_query3 t elt with Ok () -> () | Error _err -> ()
    end

let on_sent t ivar ~fallback =
  let fn () =
    let sent = try Miou.Computation.await_exn ivar with _ -> false in
    if not sent then fallback ()
  in
  ignore (Miou.async ~orphans:t.orphans fn)

let handle_query2 t ((_protocol, dst, data) as elt) =
  let qout = Qout.create () in
  let ivar = Qout.push qout data in
  Hashtbl.replace t.outs dst (`TCP, qout);
  let _ =
    Miou.async ~orphans:t.orphans @@ fun () ->
    new_tcp_connection t qout (dst, 53)
  in
  on_sent t ivar ~fallback:(fun () -> handle_query3 t elt)

let handle_query1 t ((protocol, dst, data) as elt) =
  let qout = Qout.create () in
  let ivar = Qout.push qout data in
  Hashtbl.replace t.outs dst (`TLS, qout);
  let _ =
    Miou.async ~orphans:t.orphans @@ fun () ->
    new_tls_connection t qout (dst, 853)
  in
  let fallback () =
    match protocol with
    | `Udp -> () (* already sent via UDP *)
    | `Tcp -> handle_query2 t elt
  in
  on_sent t ivar ~fallback

let handle_query0 t ((protocol, dst, data) as elt) =
  if protocol = `Udp then handle_query3 t elt;
  match (Hashtbl.find_opt t.outs dst, protocol, t.opportunistic) with
  | Some (_, qout), _, _ ->
      let ivar = Qout.push qout data in
      let fallback () =
        match (protocol, t.opportunistic) with
        | `Udp, false -> ()
        | `Udp, true -> handle_query1 t elt
        | `Tcp, _ -> handle_query2 t elt
      in
      on_sent t ivar ~fallback
  | None, (`Udp | `Tcp), true -> handle_query1 t elt
  | None, `Tcp, false -> handle_query2 t elt
  | None, `Udp, false -> ()

(*/*)

let handle_answer_on_udp t (`Udp, dst, port, _ttl, data) =
  match Mnet.UDP.sendto t.udp ~dst ~src_port:53 ~port data with
  | Ok () -> ()
  | Error _ ->
      Log.err (fun m -> m "Impossible to answer to %a:%d" Ipaddr.pp dst port)

let handle_answer_on_conn t (`Tcp, dst, port, ttl, data) =
  Log.debug (fun m ->
      m "search an active connection with %a:%d" Ipaddr.pp dst port);
  let from_connection = Hashtbl.find_opt t.ins (dst, port) in
  let from_user's_space = Hashtbl.find_opt t.user's_space (dst, port) in
  match (from_connection, from_user's_space) with
  | Some qout, None ->
      Log.debug (fun m -> m "found an active connection");
      let buf = Bytes.create (2 + String.length data) in
      Bytes.blit_string data 0 buf 2 (String.length data);
      Bytes.set_uint16_be buf 0 (String.length data);
      let ivar = Qout.push qout (Bytes.unsafe_to_string buf) in
      let fn () =
        let sent = try Miou.Computation.await_exn ivar with _ -> false in
        if not sent then
          Log.err (fun m ->
              m "Impossible to answer to %a:%d" Ipaddr.pp dst port)
        else Log.debug (fun m -> m "answer sent to %a:%d" Ipaddr.pp dst port)
      in
      ignore (Miou.async ~orphans:t.orphans fn)
  | None, Some ivar ->
      Log.debug (fun m -> m "found a user's space request");
      Hashtbl.remove t.user's_space (dst, port);
      ignore (Miou.Computation.try_return ivar (`Data (ttl, data)))
  | None, None ->
      Logs.err (fun m ->
          m "Impossible to answer to %a:%d: no active connections" Ipaddr.pp dst
            port)
  | Some _, Some _ -> assert false

let notify_query t dst question rcode time_taken status =
  let qi =
    { fin = Mkernel.now (); question; src = dst; rcode; time_taken; status }
  in
  Miou.Mutex.protect t.query_mutex @@ fun () ->
  t.last_query <- Some qi;
  Miou.Condition.broadcast t.query_condition

let handle_answer t = function
  | `Answer (`Udp, dst, port, ttl, data, question, rcode, time_taken, status) ->
      notify_query t dst question rcode time_taken status;
      handle_answer_on_udp t (`Udp, dst, port, ttl, data)
  | `Answer (`Tcp, dst, port, ttl, data, question, rcode, time_taken, status) ->
      notify_query t dst question rcode time_taken status;
      handle_answer_on_conn t (`Tcp, dst, port, ttl, data)
  | `Don't_answer (dst, port) -> (
      match Hashtbl.find_opt t.user's_space (dst, port) with
      | None -> ()
      | Some ivar ->
          Hashtbl.remove t.user's_space (dst, port);
          ignore (Miou.Computation.try_return ivar `Close))

(*/*)

let rec on_udp t =
  let buf = Bytes.create 4096 in
  let len, (peer, pport) = Mnet.UDP.recvfrom t.udp ~port:53 buf in
  Log.debug (fun m -> m "new UDP/DNS packet from %a:%d" Ipaddr.pp peer pport);
  let data = Bytes.sub_string buf 0 len in
  let conn = `Udp in
  let port = pport in
  let mono = Int64.of_int (Mkernel.clock_monotonic ()) in
  let wall = Mkernel.now () in
  let query = true in
  let pkt = { conn; dst = peer; port; data; mono; wall; query } in
  let () =
    Miou.Mutex.protect t.mutex @@ fun () ->
    Queue.push pkt t.queue;
    Miou.Condition.signal t.condition
  in
  on_udp t

let rec clean_up orphans =
  match Miou.care orphans with
  | Some None | None -> ()
  | Some (Some prm) ->
      begin match Miou.await prm with
      | Ok () -> clean_up orphans
      | Error Timeout -> clean_up orphans
      | Error exn ->
          Log.err (fun m ->
              m "Unexpected exception from a promise: %s"
                (Printexc.to_string exn));
          clean_up orphans
      end

let on_tcp t =
  let rec go orphans listen =
    clean_up orphans;
    let flow = Mnet.TCP.accept ~kind t.tcp listen in
    let _, (dst, port) = Mnet.TCP.peers flow in
    Log.debug (fun m ->
        m "new TCP/DNS connection from %a:%d" Ipaddr.pp dst port);
    let qout = Qout.create () in
    Hashtbl.replace t.ins (dst, port) qout;
    let fn () = incoming_tcp_connection t qout flow in
    let _ = Miou.async ~orphans fn in
    go orphans listen
  in
  go (Miou.orphans ()) (Mnet.TCP.listen t.tcp 53)

let on_tls t =
  let rec go orphans listen =
    clean_up orphans;
    let flow = Mnet.TCP.accept ~kind:Mnet.TCP.direct t.tcp listen in
    let _ =
      Miou.async ~orphans @@ fun () ->
      let res = Miou.Ownership.create ~finally:Mnet.TCP.close flow in
      Miou.Ownership.own res;
      let qout = Qout.create () in
      let _, (dst, port) = Mnet.TCP.peers flow in
      match t.tls with
      | None -> Miou.Ownership.release res
      | Some cfg ->
          Hashtbl.replace t.ins (dst, port) qout;
          let fn () = Mnet_tls.server_of_fd cfg flow in
          begin match with_timeout ~timeout:_2s fn with
          | Ok flow -> incoming_tls_connection t qout flow
          | Error `Timeout ->
              Log.debug (fun m ->
                  m "connection timeout (2s) with %a:%d" Ipaddr.pp dst port);
              Hashtbl.remove t.ins (dst, port)
          | Error (`Exn exn) ->
              Log.debug (fun m ->
                  m "impossible to initiate a TLS connection to %a:%d: %s"
                    Ipaddr.pp dst port (Printexc.to_string exn));
              Hashtbl.remove t.ins (dst, port)
          end;
          Miou.Ownership.release res
    in
    go orphans listen
  in
  go (Miou.orphans ()) (Mnet.TCP.listen t.tcp 853)

let listener t () =
  Miou.Mutex.protect t.mutex @@ fun () ->
  while Queue.is_empty t.queue do
    Miou.Condition.wait t.condition t.mutex
  done;
  let elts = Queue.to_seq t.queue in
  let elts = List.of_seq elts in
  Queue.clear t.queue;
  elts

(** the following functions are copied from
    https://github.com/mirage/ocaml-dns/blob/main/mirage/stub/dns_stub_mirage.ml,
    originally written by Hannes Mehnert under a BSD 2-Clause Simplified license
    (https://github.com/mirage/ocaml-dns/blob/main/LICENSE.md)

    - build_reply
    - query_server
    - tsig_decode_sign
    - axfr_server
    - update_server
    - server_stub
    - resolve_stub (resolve)
    - handle_stub (handle) *)

(* data in the wild:
- a request comes in hdr, q
  - q to be found in cache
  - q not found in cache (to be forwarded to the recursive resolver)
    - unless q in transit (this to-be-done if it is worth it (is it?))
    - a fresh hdr, q is generated and sent to the recursive resolver
    - now hdr, q is registered to be awaited for
    -- we can either signal the request task once we found something,
       or preserve the original hdr, q together with ip and port
- a reply goes out hdr, q, answer

the "Client" is only concerned about the connection to the resolver, with
multiplexing.

the current API is:
 dns_client calls connect .. -> flow
                  send flow data
                  recv flow (* potentially multiple times *)

i.e. our flow being (int * _):
  connect <nothing>
  send (id, _) data <- id <- data[2..3]
  recv (id, _) <- registers condition in N[id] ; waits ; removes condition

or phrased differently:
  a recv_loop reads continously, whenever a full packet is received,
   N[id] is woken up with the packet
*)

(* likely this should contain:
- a primary server (handling updates)
- a client on steroids: multiplexing on connections
- listening for DNS requests from clients:
   first find them in primary server
   if not authoritative, use the client
*)

(* task management
- multiple requests for the same name, type can be done at the same "time"
-> need to remember outstanding requests and signal to clients
*)

(* take multiple resolver IPs and round-robin / ask both (take first answer,
ignoring ServFail etc.) *)

(* timeout of resolver, retransmission (to another resolver / another flow) *)

let build_reply header question proto ?additional data =
  let open Dns in
  let ttl = Packet.minimum_ttl data in
  let packet = Packet.create ?additional header question data in
  (ttl, fst (Packet.encode proto packet))

let query_server trie question data header proto =
  let open Dns in
  match Dns_server.handle_question trie question with
  | Ok (_flags, answer, additional) ->
      (* TODO do sth with flags *)
      let data = `Answer answer in
      let ttl = Packet.minimum_ttl data in
      let packet = Packet.create ?additional header question data in
      let packet =
        match Dns_block.edns packet with
        | None -> packet
        | Some edns ->
            Dns_resolver_metrics.resolver_stats `Blocked;
            Dns.Packet.with_edns packet (Some edns)
      in
      let reply = (ttl, fst (Packet.encode proto packet)) in
      Some (reply, Packet.rcode_data data)
  | Error (Rcode.NotAuth, _) -> None
  | Error (rcode, answer) ->
      let data = `Rcode_error (rcode, Packet.opcode_data data, answer) in
      let reply = build_reply header question proto data in
      Some (reply, rcode)

let tsig_decode_sign server proto packet buf header question =
  let open Dns in
  let now = Mkernel.now () in
  match Dns_server.handle_tsig server now packet buf with
  | Error _ ->
      let data =
        `Rcode_error (Rcode.Refused, Packet.opcode_data packet.Packet.data, None)
      in
      let reply = build_reply header question proto data in
      Error (reply, Rcode.Refused)
  | Ok k ->
      let key =
        match k with None -> None | Some (keyname, _, _, _) -> Some keyname
      in
      let sign data =
        let ttl = Packet.minimum_ttl data in
        let packet = Packet.create header question data in
        match k with
        | None ->
            Some
              ((ttl, fst (Packet.encode proto packet)), Packet.rcode_data data)
        | Some (keyname, _tsig, mac, dnskey) -> (
            match
              Dns_tsig.encode_and_sign ~proto ~mac packet now dnskey keyname
            with
            | Error s ->
                Log.err (fun m ->
                    m "error %a while signing answer" Dns_tsig.pp_s s);
                None
            | Ok (cs, _) -> Some ((ttl, cs), Packet.rcode_data data))
      in
      Ok (key, sign)

let axfr_server server proto packet question buf header =
  let open Dns in
  match tsig_decode_sign server proto packet buf header question with
  | Error e -> Some e
  | Ok (key, sign) -> (
      match Dns_server.handle_axfr_request server proto key question with
      | Error rcode ->
          let err =
            `Rcode_error (rcode, Packet.opcode_data packet.Packet.data, None)
          in
          let reply = build_reply header question proto err in
          Some (reply, rcode)
      | Ok axfr -> sign (`Axfr_reply axfr))

let update_server (s : stub) proto packet question u buf header =
  let open Dns in
  let server = s.server in
  match tsig_decode_sign server proto packet buf header question with
  | Error e -> Some e
  | Ok (key, sign) -> (
      match Dns_server.handle_update server proto key question u with
      | Ok (trie, _) ->
          s.server <- Dns_server.with_data server trie;
          sign `Update_ack
      | Error rcode -> sign (`Rcode_error (rcode, Opcode.Update, None)))

let server_stub (s : stub) proto packet header question data buf =
  let open Dns in
  match data with
  | `Query -> query_server s.server question data header proto
  | `Axfr_request -> axfr_server s.server proto packet question buf header
  | `Update u -> update_server s proto packet question u buf header
  | _ ->
      let data =
        `Rcode_error (Rcode.NotImp, Packet.opcode_data packet.Packet.data, None)
      in
      let pkt = build_reply header question proto data in
      Some (pkt, Rcode.NotImp)

let resolve_stub (s : stub) question data header proto =
  let open Dns in
  let name = fst question in
  match (data, snd question) with
  | `Query, `K (Rr_map.K key) -> (
      match Mnet_dns.get_resource_record s.client key name with
      | Error (`Msg msg) ->
          Log.err (fun m -> m "couldn't resolve %s" msg);
          let data = `Rcode_error (Rcode.ServFail, Opcode.Query, None) in
          (build_reply header question proto data, Rcode.ServFail)
      | Error (`No_data (domain, soa)) ->
          let answer =
            (Name_rr_map.empty, Name_rr_map.singleton domain Soa soa)
          in
          let data = `Answer answer in
          (build_reply header question proto data, Rcode.NoError)
      | Error (`No_domain (domain, soa)) ->
          let answer =
            (Name_rr_map.empty, Name_rr_map.singleton domain Soa soa)
          in
          let data = `Rcode_error (Rcode.NXDomain, Opcode.Query, Some answer) in
          (build_reply header question proto data, Rcode.NXDomain)
      | Ok reply ->
          let answer =
            (Name_rr_map.singleton name key reply, Name_rr_map.empty)
          in
          let data = `Answer answer in
          (build_reply header question proto data, Rcode.NoError))
  | _ ->
      Log.err (fun m ->
          m "not implemented %a, data %a" Dns.Packet.Question.pp question
            Dns.Packet.pp_data data);
      let data = `Rcode_error (Rcode.NotImp, Packet.opcode_data data, None) in
      (build_reply header question proto data, Rcode.NotImp)

(* we're now doing up to three lookups for each request:
    - in authoritative server (Dns_trie) - includes block and reserved
    - in resolver cache (Dns_cache)
    - asking a remote resolver *)
let handle_stub t (s : stub) (pktin : pktin) =
  let open Dns in
  if not pktin.query then ()
  else
    match Packet.decode pktin.data with
    | Error err -> (
        Log.err (fun m -> m "couldn't decode %a" Packet.pp_err err);
        Dns_resolver_metrics.response_metric 0L;
        Dns_resolver_metrics.resolver_stats `Error;
        let question = (Domain_name.root, `Any) in
        match Packet.raw_error pktin.data Rcode.FormErr with
        | None ->
            notify_query t pktin.dst question Rcode.FormErr 0L "decode error";
            handle_answer t (`Don't_answer (pktin.dst, pktin.port))
        | Some data ->
            handle_answer t
              (`Answer
                 ( pktin.conn,
                   pktin.dst,
                   pktin.port,
                   0l,
                   data,
                   question,
                   Rcode.FormErr,
                   0L,
                   "decode error" )))
    | Ok packet -> (
        if s.record_clients && not (Ipaddr.Set.mem pktin.dst s.clients) then (
          s.clients <- Ipaddr.Set.add pktin.dst s.clients;
          Dns_resolver_metrics.resolver_stats `Clients);
        Dns_resolver_metrics.resolver_stats `Queries;
        let start = Int64.of_int (Mkernel.clock_monotonic ()) in
        let header, question, data =
          (packet.Packet.header, packet.question, packet.data)
        in
        match
          server_stub s pktin.conn packet header question data pktin.data
        with
        | Some ((ttl, out), rcode) ->
            let stop = Int64.of_int (Mkernel.clock_monotonic ()) in
            let time_taken = Int64.sub stop start in
            Dns_resolver_metrics.response_metric time_taken;
            handle_answer t
              (`Answer
                 ( pktin.conn,
                   pktin.dst,
                   pktin.port,
                   ttl,
                   out,
                   question,
                   rcode,
                   time_taken,
                   "server" ))
        | None ->
            ignore
              ( Miou.async ~orphans:t.orphans @@ fun () ->
                let (ttl, out), rcode =
                  resolve_stub s question data header pktin.conn
                in
                let stop = Int64.of_int (Mkernel.clock_monotonic ()) in
                let time_taken = Int64.sub stop start in
                Dns_resolver_metrics.response_metric time_taken;
                handle_answer t
                  (`Answer
                     ( pktin.conn,
                       pktin.dst,
                       pktin.port,
                       ttl,
                       out,
                       question,
                       rcode,
                       time_taken,
                       "resolved" )) ))

let rec tick deadline t =
  clean_up t.orphans;
  let mono () = Int64.of_int (Mkernel.clock_monotonic ()) in
  let timeout = deadline - Mkernel.clock_monotonic () in
  let result =
    if timeout <= 0 then Error `Timeout else with_timeout ~timeout (listener t)
  in
  match (result, t.state) with
  | Ok elts, Recursive state ->
      let fn (state, answers, queries) pktin =
        let state, answers', queries' =
          Dns_resolver.handle_buf state pktin.wall pktin.mono pktin.query
            pktin.conn pktin.dst pktin.port pktin.data
        in
        let answers = List.rev_append answers' answers in
        let queries = List.rev_append queries' queries in
        (state, answers, queries)
      in
      Log.debug (fun m -> m "handle %d DNS packet(s)" (List.length elts));
      let state, answers, queries = List.fold_left fn (state, [], []) elts in
      t.state <- Recursive state;
      Log.debug (fun m ->
          m "%d answer(s) and %d querie(s) produced" (List.length answers)
            (List.length queries));
      List.iter (handle_answer t) answers;
      List.iter (handle_query0 t) queries;
      tick deadline t
  | Ok elts, Stub s ->
      List.iter (handle_stub t s) elts;
      tick deadline t
  | Error `Timeout, Recursive state ->
      let state, answers, queries = Dns_resolver.timer state (mono ()) in
      t.state <- Recursive state;
      List.iter (handle_answer t) answers;
      List.iter (handle_query0 t) queries;
      tick (Mkernel.clock_monotonic () + t.timer) t
  | Error `Timeout, Stub _ -> tick (Mkernel.clock_monotonic () + t.timer) t
  | Error (`Exn _exn), _ -> tick deadline t

type daemon = {
  t : t;
  tcp_server : unit Miou.t;
  udp_server : unit Miou.t;
  ticker : unit Miou.t;
}

let kill daemon =
  Miou.cancel daemon.tcp_server;
  Miou.cancel daemon.udp_server;
  Option.iter Miou.cancel daemon.t.tls_server;
  Miou.cancel daemon.ticker

let primary_data t =
  match t.state with
  | Recursive state -> Dns_resolver.primary_data state
  | Stub s -> s.server.Dns_server.data

let update_primary_data t trie =
  Miou.Mutex.protect t.mutex @@ fun () ->
  match t.state with
  | Recursive state ->
      let now = Mkernel.now () in
      let mon = Int64.of_int (Mkernel.clock_monotonic ()) in
      let state, _ = Dns_resolver.with_primary_data state now mon trie in
      t.state <- Recursive state
  | Stub s -> s.server <- Dns_server.with_data s.server trie

let update_tls t cfg =
  t.tls <- Some cfg;
  if Option.is_none t.tls_server then
    t.tls_server <- Some (Miou.async @@ fun () -> on_tls t)

let resolve_external t (dst, _port) data =
  let port = random_src_port () in
  let ivar = Miou.Computation.create () in
  let () =
    Miou.Mutex.protect t.mutex @@ fun () ->
    Hashtbl.replace t.user's_space (dst, port) ivar;
    let mono = Int64.of_int (Mkernel.clock_monotonic ()) in
    let wall = Mkernel.now () in
    let pkt = { conn = `Tcp; dst; port; data; mono; wall; query = true } in
    Queue.push pkt t.queue;
    Miou.Condition.signal t.condition
  in
  Miou.Computation.await_exn ivar

let wait_query t =
  Miou.Mutex.protect t.query_mutex @@ fun () ->
  Miou.Condition.wait t.query_condition t.query_mutex;
  Option.get t.last_query

let default_tls_cfg =
  let authenticator ?ip:_ ~host:_ _certs = Ok None in
  Result.get_ok (Tls.Config.client ~authenticator ())

let create ?(add_reserved = true) ?(features = []) ?(ip_protocol = `Both)
    ?cache_size ?tls ?(cfg = default_tls_cfg) ?stub tcp udp primary =
  let rng len = Mirage_crypto_rng.generate len in
  let opportunistic = List.mem `Opportunistic_tls_authoritative features in
  let now = Mkernel.now () in
  let mon = Int64.of_int (Mkernel.clock_monotonic ()) in
  let state =
    match stub with
    | None ->
        Recursive
          (Dns_resolver.create ~add_reserved ~ip_protocol ?cache_size features
             now mon rng primary)
    | Some client ->
        let primary =
          if add_reserved then
            let trie = Dns_server.Primary.data primary in
            let trie' =
              Dns_trie.insert_map Dns_resolver_root.reserved_zones trie
            in
            fst (Dns_server.Primary.with_data primary now mon trie')
          else primary
        in
        let server = Dns_server.Primary.server primary in
        Stub
          { server; client; clients = Ipaddr.Set.empty; record_clients = true }
  in
  let t =
    {
      state;
      timer = _500ms;
      outs = Hashtbl.create 0x100;
      ins = Hashtbl.create 0x100;
      user's_space = Hashtbl.create 0x100;
      mutex = Miou.Mutex.create ();
      condition = Miou.Condition.create ();
      queue = Queue.create ();
      query_mutex = Miou.Mutex.create ();
      query_condition = Miou.Condition.create ();
      last_query = None;
      tls;
      tls_server = None;
      tcp;
      udp;
      cfg;
      opportunistic;
      orphans = Miou.orphans ();
    }
  in
  let tcp_server = Miou.async @@ fun () -> on_tcp t in
  Mnet.UDP.bind udp ~port:53;
  let udp_server = Miou.async @@ fun () -> on_udp t in
  Option.iter (update_tls t) tls;
  let ticker =
    Miou.async @@ fun () -> tick (Mkernel.clock_monotonic () + t.timer) t
  in
  (t, { t; tcp_server; udp_server; ticker })
