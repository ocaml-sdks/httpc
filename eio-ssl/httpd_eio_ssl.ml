(* Httpd_eio with OpenSSL (ocaml-ssl, through eio-ssl). *)

let init =
  let mutex = Mutex.create () and done_ = ref false in
  fun () ->
    if not !done_ then
      Mutex.protect mutex (fun () ->
          if not !done_ then (
            Ssl.init ();
            done_ := true))

let select_alpn protocols offered =
  let has_h2 = List.mem `Http2 protocols
  and has_h1 = List.mem `Http1 protocols in
  if has_h2 && List.mem "h2" offered then Some "h2"
  else if has_h1 && List.mem "http/1.1" offered then Some "http/1.1"
  else None

let drain_errors_first () =
  let first = Ssl.Error.get_error () in
  let rec loop n =
    if n < 64 then
      let e = Ssl.Error.get_error () in
      if e.library_number <> 0 || e.reason_code <> 0 then loop (n + 1)
  in
  if first.library_number <> 0 || first.reason_code <> 0 then loop 0;
  first

let drain_errors () = ignore (drain_errors_first () : Ssl.Error.t)

let configure ?(protocols = Httpd.Server.default_config.protocols) ctx =
  if protocols = [] then invalid_arg "Httpd_eio_ssl.configure: no protocol";
  init ();
  Ssl.set_min_protocol_version ctx Ssl.TLSv1_2;
  Ssl.set_cipher_list ctx "ECDHE+AESGCM:ECDHE+CHACHA20:@SECLEVEL=2";
  Ssl.honor_cipher_order ctx;
  Ssl.set_context_alpn_select_callback ctx (select_alpn protocols)

let use_certificate ctx (chain, key) =
  let fail m = failwith ("Httpd_eio_ssl: the server certificate: " ^ m) in
  match chain with
  | [] -> fail "no certificate"
  | first :: intermediates -> (
      try
        Ssl.use_certificate_from_string ctx
          (X509.Certificate.encode_pem first)
          (X509.Private_key.encode_pem key);
        List.iter
          (fun i ->
            Ssl.add_extra_chain_cert ctx (X509.Certificate.encode_pem i))
          intermediates
      with
      | Ssl.Certificate_error m -> fail m
      | Ssl.Private_key_error m -> fail m
      | Ssl.Unmatching_keys -> fail "the key is not the certificate's")

let use_certificate_files ctx cert_file key_file =
  let fail m = failwith ("Httpd_eio_ssl: the server certificate: " ^ m) in
  try Ssl.use_certificate ctx cert_file key_file with
  | Ssl.Certificate_error m -> fail m
  | Ssl.Private_key_error m -> fail m
  | Ssl.Unmatching_keys -> fail "the key is not the certificate's"
  | Sys_error m -> fail m

let context ?protocols ?certificate ?cert_file ?key_file () =
  let load =
    match (certificate, cert_file, key_file) with
    | Some c, None, None -> fun ctx -> use_certificate ctx c
    | None, Some cert, Some key -> fun ctx -> use_certificate_files ctx cert key
    | None, None, None ->
        invalid_arg
          "Httpd_eio_ssl.context: give ~certificate or ~cert_file and ~key_file"
    | Some _, (Some _ | None), (Some _ | None) ->
        invalid_arg
          "Httpd_eio_ssl.context: give either ~certificate or ~cert_file and \
           ~key_file, not both"
    | None, Some _, None | None, None, Some _ ->
        invalid_arg "Httpd_eio_ssl.context: give both ~cert_file and ~key_file"
  in
  init ();
  let ctx =
    Ssl.create_context (Ssl.SSLv23 [@alert "-deprecated"]) Ssl.Server_context
  in
  configure ?protocols ctx;
  load ctx;
  ctx

module S = Httpd.Server.Make (Httpd_eio.Runner)

type 'a io = 'a

module Body = S.Body
module Upgraded = S.Upgraded

type body = S.body =
  | Empty
  | String of string
  | Stream of {
      length : int64 option;
      next : unit -> string option io;
      release : unit -> unit;
    }
  | Upgrade of (Upgraded.t -> unit io)

type request = S.request = {
  meth : Navette_kit.Method.t;
  target : string;
  headers : (string * string) list;
  body : Body.t;
  protocol : Httpd.Server.protocol;
  version : int * int;
  https : bool;
  peer : Unix.sockaddr option;
  client_certificate : X509.Certificate.t option;
  context : Httpd.Server.Context.t;
}

type response = S.response = {
  status : int;
  headers : (string * string) list;
  body : body;
  trailers : unit -> (string * string) list io;
  on_sent : (Httpd.Server.sent -> unit) option;
}

let response = S.response
let stream = S.stream
let push_stream = S.push_stream
let watch_client = S.watch_client
let upgrade = S.upgrade

type handler = S.handler

let default_on_error = S.default_on_error
let compress_response = S.compress_response
let compress = S.compress

module Io = S.Io

type t = {
  server : S.t;
  sw : Eio.Switch.t;
  serving : Httpd_eio.Serving.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  ssl : Ssl.context option;
  mutable alpn_protocols : Httpd.Server.protocol list;
  on_error : request option -> exn -> Printexc.raw_backtrace -> unit;
  on_refused : Unix.sockaddr option -> Httpd.Server.refusal -> unit;
  mutable stops : (int * (unit -> unit)) list;
  mutable next_stop : int;
  mutable handshaking : int;
  hs_done : Eio.Condition.t;
  mutable draining : bool;
  mutable closed : bool;
}

let request ?headers ?body ?protocol ?version ?https ?peer ?client_certificate
    ?context ?server meth target =
  S.request ?headers ?body ?protocol ?version ?https ?peer ?client_certificate
    ?context
    ?server:(Option.map (fun t -> t.server) server)
    meth target

let connections t = S.connections t.server
let config t = S.config t.server

let sync_alpn t =
  match t.ssl with
  | None -> ()
  | Some ctx ->
      let protocols = (config t).protocols in
      if protocols <> t.alpn_protocols then (
        t.alpn_protocols <- protocols;
        Ssl.set_context_alpn_select_callback ctx (select_alpn protocols))

let set_config t config =
  S.set_config t.server config;
  sync_alpn t

let report t e =
  try t.on_error None e (Printexc.get_raw_backtrace ()) with _ -> ()

(* Why a handshake failed, or [None] if the client only left, as the checks of
   a load balancer do: that is [End_of_file], or no reason. *)
let handshake_failure = function
  | Eio_ssl.Exn.Ssl_exception { reason = Some reason; _ } ->
      Some ("TLS: " ^ reason)
  | _ -> None

let refused_because t ~peer refusal =
  try t.on_refused peer refusal with _ -> ()

let refused t ~peer why =
  refused_because t ~peer (Httpd.Server.Refused_connection why)

let too_slow t ~peer =
  refused_because t ~peer
    (Httpd.Server.Slow_client
       { during = `Handshake; meth = None; target = None })

let stop_listeners t =
  let stops = t.stops in
  t.stops <- [];
  List.iter (fun (_, stop) -> try stop () with _ -> ()) stops

let drain ?timeout t =
  (match timeout with
  | Some d when Float.is_nan d || d < 0. ->
      invalid_arg "Httpd.Server.drain: invalid timeout"
  | _ -> ());
  let started = Httpd_eio.Runner.now () in
  if not t.draining then (
    t.draining <- true;
    stop_listeners t);
  S.drain ?timeout t.server;
  if t.handshaking > 0 then
    let wait () =
      while t.handshaking > 0 do
        Eio.Condition.await_no_mutex t.hs_done
      done
    in
    match timeout with
    | Some d when Float.is_finite d ->
        let rem = Float.max 0. (d -. (Httpd_eio.Runner.now () -. started)) in
        if rem > 0. then
          ignore
            (Eio.Time.with_timeout t.clock rem (fun () ->
                 wait ();
                 Ok ())
              : (unit, [ `Timeout ]) result)
    | _ -> wait ()

let close t =
  if not t.closed then (
    t.closed <- true;
    t.draining <- true;
    S.close t.server;
    stop_listeners t)

let register_stop t stop =
  t.next_stop <- t.next_stop + 1;
  let id = t.next_stop in
  t.stops <- (id, stop) :: t.stops;
  fun () -> t.stops <- List.filter (fun (id', _) -> id' <> id) t.stops

let socket (req : request) =
  Httpd.Server.Context.find Httpd_eio.Serving.socket_key req.context

let context_of fd =
  Httpd.Server.Context.(add Httpd_eio.Serving.socket_key fd empty)

let no_trailers = (S.response 200 Empty).trailers

let counted (handler : handler) (req : request) =
  let counted f = Httpd_eio.Serving.counted req.context f in
  let resp, leave_stream =
    counted (fun () ->
        let resp = handler req in
        let leave =
          match resp.body with
          | Stream _ -> Some (Httpd_eio.Serving.enter req.context)
          | Empty | String _ | Upgrade _ -> None
        in
        (resp, leave))
  in
  let trailers =
    if resp.trailers == no_trailers then resp.trailers
    else fun () -> counted resp.trailers
  in
  let body =
    match (resp.body, leave_stream) with
    | Stream ({ next; release; _ } as s), Some leave ->
        Stream
          {
            s with
            next = (fun () -> counted next);
            release =
              (fun () -> Fun.protect ~finally:leave (fun () -> counted release));
          }
    | Upgrade f, _ -> Upgrade (fun u -> counted (fun () -> f u))
    | (Empty | String _ | Stream _), _ -> resp.body
  in
  { resp with body; trailers }

let create ?context ?tls ?(config = Httpd.Server.default_config)
    ?(on_error = default_on_error) ?(on_refused = fun _ _ -> ()) ?refusal_page
    ?current_config ?on_connection ?on_response ?pool ~sw ~clock handler =
  if context <> None && tls <> None then
    invalid_arg "Httpd_eio_ssl.create: give either ~context or ~tls, not both";
  if tls <> None then Httpd_eio.seed_rng ();
  let clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let serving = Httpd_eio.Serving.create sw in
  let server =
    S.create ?tls ~config ~on_error ~on_refused ?refusal_page ?current_config
      ?on_connection ?on_response ?pool
      ~connection_scope:(Httpd_eio.Runner.connection_scope ~clock serving.tasks)
      (Httpd_eio.Runner.handler_scope ~sw ~clock serving.tasks)
      (counted handler)
  in
  {
    server;
    sw;
    serving;
    clock;
    ssl = context;
    alpn_protocols = (S.config server).protocols;
    on_error;
    on_refused;
    stops = [];
    next_stop = 0;
    handshaking = 0;
    hs_done = Eio.Condition.create ();
    draining = false;
    closed = false;
  }

let negotiated_protocol protocols ssl =
  match Ssl.get_negotiated_alpn_protocol ssl with
  | Some "h2" when List.mem `Http2 protocols -> Some `Http2
  | Some "h2" -> None
  | _ when List.mem `Http1 protocols -> Some `Http1
  | _ -> None

(* eio-ssl gives up on a call that waited 64 times for the socket, as one
   record that comes in many segments, or leaves in many, makes it do.
   Nothing is lost then: OpenSSL goes on from there when it is called again,
   for a write with the same bytes. *)
let rec patiently f =
  match f () with v -> v | exception Eio_ssl.Exn.Too_many_polls -> patiently f

(* At most a record at a time: past one, eio-ssl would not say which bytes are
   already written. *)
let write_record flow bufs =
  match List.find_opt (fun b -> Cstruct.length b > 0) bufs with
  | None -> 0
  | Some b ->
      let b = Cstruct.sub b 0 (min (Cstruct.length b) 16384) in
      patiently (fun () -> Eio.Flow.single_write flow [ b ])

let ssl_write_cstruct ~is_fatal ~mark_fatal fd ssl bufs =
  match List.find_opt (fun b -> Cstruct.length b > 0) bufs with
  | None -> 0
  | Some b ->
      let off = b.Cstruct.off and len = min (Cstruct.length b) 16384 in
      (* OpenSSL holds a record not all written: if the wait is cancelled, or
         fails, SSL_shutdown must not be called. *)
      let await ready =
        try Eio_unix.Fd.use_exn "ssl_write" fd ready
        with e ->
          mark_fatal ();
          raise e
      in
      let rec loop () =
        if is_fatal () then failwith "TLS connection failed";
        match Ssl.Runtime_lock.write_bigarray ssl b.Cstruct.buffer off len with
        | n -> n
        | exception Ssl.Write_error Ssl.Error_want_write ->
            await Eio_unix.await_writable;
            loop ()
        | exception Ssl.Write_error Ssl.Error_want_read ->
            await Eio_unix.await_readable;
            loop ()
        | exception (Ssl.Write_error (Ssl.Error_ssl | Ssl.Error_syscall) as e)
          ->
            mark_fatal ();
            let err = drain_errors_first () in
            if err.library_number <> 0 || err.reason_code <> 0 then
              raise (Eio_ssl.Exn.Ssl_exception err)
            else raise e
        | exception e ->
            mark_fatal ();
            drain_errors ();
            raise e
      in
      loop ()

(* The secured flow. Once both sides have sent close_notify, eio-ssl reads
   the TCP socket itself, whose bytes are not TLS's: the end, once read,
   stays. *)
module Secured = struct
  type t = {
    flow : Eio.Flow.two_way_ty Eio.Resource.t;
    ssl : Ssl.socket option;
    fd : Eio_unix.Fd.t;
    mutable ended : bool;
    mutable fatal : bool;
  }

  let read_methods = []

  let single_read t buf =
    if t.ended then raise End_of_file;
    if t.fatal then failwith "TLS connection failed";
    match patiently (fun () -> Eio.Flow.single_read t.flow buf) with
    | n -> n
    | exception End_of_file ->
        t.ended <- true;
        raise End_of_file
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e ->
        t.fatal <- true;
        drain_errors ();
        raise e

  let single_write t bufs =
    if t.fatal then failwith "TLS connection failed";
    match t.ssl with
    | Some ssl ->
        ssl_write_cstruct
          ~is_fatal:(fun () -> t.fatal)
          ~mark_fatal:(fun () -> t.fatal <- true)
          t.fd ssl bufs
    | None -> write_record t.flow bufs

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src

  (* [`Send] sends close_notify whole, which a full socket holds back;
     [`All], for closing, tries once. Never invoke SSL_shutdown after a fatal
     SSL error. *)
  let rec shutdown t cmd =
    if t.fatal then ()
    else
      match Eio.Flow.shutdown t.flow cmd with
      | () -> ()
      | exception Ssl.Connection_error Ssl.Error_want_write when cmd = `Send ->
          (* Not [Ssl.file_descr_of_socket]'s, which is no descriptor on
             Windows. *)
          (try Eio_unix.Fd.use_exn "close_notify" t.fd Eio_unix.await_writable
           with e ->
             t.fatal <- true;
             raise e);
          shutdown t cmd
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e ->
          t.fatal <- true;
          drain_errors ();
          raise e
end

let secured_opt ~fd ?ssl flow : Eio.Flow.two_way_ty Eio.Resource.t =
  let handler = Eio.Flow.Pi.two_way (module Secured) in
  Eio.Resource.T
    ({ Secured.flow; ssl; fd; ended = false; fatal = false }, handler)

let secured ~fd flow = secured_opt ~fd flow

let shutdown_flow flow =
  try Eio.Flow.shutdown flow `All with _ -> drain_errors ()

let serve_openssl ?next ?peer ~context t ctx socket =
  let stream =
    (socket :> Eio_unix.Net.stream_socket_ty Eio.Net.stream_socket)
  in
  let tcp = (stream :> Eio.Flow.two_way_ty Eio.Resource.t) in
  S.accept ?next ?peer ~context t.server
    ~close:(fun () -> shutdown_flow tcp)
    (fun place ->
      let header_timeout = (config t).header_timeout in
      let stopped = ref false and cancel_ctx = ref None in
      let stop () =
        if not !stopped then (
          stopped := true;
          shutdown_flow tcp;
          Option.iter (fun c -> Eio.Cancel.cancel c Exit) !cancel_ctx)
      in
      let unregister = register_stop t stop in
      S.on_make_way place stop;
      (* The handshake and the first request's head share [header_timeout]. *)
      let started = Httpd_eio.Runner.now () in
      t.handshaking <- t.handshaking + 1;
      let accepted =
        Fun.protect
          ~finally:(fun () ->
            unregister ();
            t.handshaking <- t.handshaking - 1;
            if t.handshaking = 0 then Eio.Condition.broadcast t.hs_done)
          (fun () ->
            if !stopped || t.closed || t.draining then None
            else
              let run_accept () =
                drain_errors ();
                sync_alpn t;
                let c = Eio_ssl.Context.create ~ctx stream in
                let ssl = Eio_ssl.Context.ssl_socket c in
                let flow = patiently (fun () -> Eio_ssl.accept c) in
                (flow, ssl)
              in
              match
                Eio.Cancel.sub (fun cctx ->
                    cancel_ctx := Some cctx;
                    Fun.protect
                      ~finally:(fun () -> cancel_ctx := None)
                      (fun () ->
                        if !stopped || t.closed || t.draining then raise Exit;
                        if Float.is_finite header_timeout then (
                          match
                            Eio.Time.with_timeout t.clock header_timeout
                              (fun () -> Ok (run_accept ()))
                          with
                          | Ok res -> Some res
                          | Error `Timeout ->
                              if not !stopped then too_slow t ~peer;
                              None)
                        else Some (run_accept ())))
              with
              | res -> res
              | exception Exit when !stopped -> None
              | exception Eio.Cancel.Cancelled _ when !stopped ->
                  Eio.Fiber.check ();
                  None
              | exception (Eio.Cancel.Cancelled _ as e) ->
                  drain_errors ();
                  shutdown_flow tcp;
                  raise e
              | exception e ->
                  drain_errors ();
                  if not !stopped then
                    Option.iter (refused t ~peer) (handshake_failure e);
                  None)
      in
      match accepted with
      | None -> shutdown_flow tcp
      | Some (flow, ssl) -> (
          if !stopped || t.closed || t.draining then (
            if not !stopped then
              shutdown_flow (flow :> Eio.Flow.two_way_ty Eio.Resource.t);
            shutdown_flow tcp)
          else
            match negotiated_protocol (config t).protocols ssl with
            | None ->
                refused t ~peer
                  "TLS: the client did not negotiate a protocol that the \
                   server speaks";
                shutdown_flow (flow :> Eio.Flow.two_way_ty Eio.Resource.t);
                shutdown_flow tcp
            | Some protocol ->
                let sock =
                  Httpd_eio.Runner.of_flow ~clock:t.clock ~tcp
                    (secured_opt ~fd:(Eio_unix.Net.fd stream) ~ssl
                       (flow :> Eio.Flow.two_way_ty Eio.Resource.t))
                in
                S.serve_tls ~started ?peer ~place t.server ~protocol sock))

let serve_next ?next ?peer t socket =
  let context =
    match Eio_unix.Resource.fd_opt socket with
    | Some fd -> context_of fd
    | None -> Httpd.Server.Context.empty
  in
  Httpd_eio.Serving.run t.serving ~context (fun context ->
      match t.ssl with
      | Some ctx -> serve_openssl ?next ?peer ~context t ctx socket
      | None ->
          S.serve ?next ?peer ~context t.server
            (Httpd_eio.Runner.of_flow ~clock:t.clock socket))

let serve ?peer t socket = serve_next ?peer t socket

let listen t listening_socket =
  let listening_socket =
    (listening_socket
      :> [ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t)
  in
  if t.closed || t.draining then ()
  else
    let stopped = ref false and cancel_ctx = ref None in
    let stop () =
      if not !stopped then (
        stopped := true;
        Option.iter (fun c -> Eio.Cancel.cancel c Exit) !cancel_ctx)
    in
    let unregister = register_stop t stop in
    Fun.protect ~finally:unregister (fun () ->
        let rec loop () =
          if !stopped || t.closed || t.draining then ()
          else
            match
              Eio.Cancel.sub (fun ctx ->
                  cancel_ctx := Some ctx;
                  Fun.protect
                    ~finally:(fun () -> cancel_ctx := None)
                    (fun () ->
                      if !stopped || t.closed || t.draining then raise Exit
                      else
                        let admitted, admit = Eio.Promise.create () in
                        let release_admit () =
                          ignore (Eio.Promise.try_resolve admit () : bool)
                        in
                        Eio.Net.accept_fork ~sw:t.sw listening_socket
                          ~on_error:(fun e ->
                            release_admit ();
                            report t e)
                          (fun flow addr ->
                            Fun.protect ~finally:release_admit (fun () ->
                                serve_next ~next:release_admit
                                  ~peer:(Eio_unix.Net.sockaddr_to_unix addr)
                                  t flow));
                        (* The next one once this one has its place. *)
                        Eio.Promise.await admitted))
            with
            | () -> loop ()
            | exception Exit when !stopped -> ()
            | exception Eio.Cancel.Cancelled _ when !stopped ->
                Eio.Fiber.check ()
            | exception (Eio.Cancel.Cancelled _ as e) -> raise e
            | exception Eio.Io (Eio.Net.E (Connection_failure _), _) -> loop ()
            | exception
                Eio.Io
                  ( Eio.Exn.X
                      (Eio_unix.Unix_error
                         ( ( ECONNABORTED | ECONNRESET | EINTR | EAGAIN
                           | EWOULDBLOCK ),
                           _,
                           _ )),
                    _ ) ->
                loop ()
            | exception
                Eio.Io
                  ( Eio.Exn.X
                      (Eio_unix.Unix_error ((EBADF | EINVAL | ENOTSOCK), _, _)),
                    _ ) ->
                (* The listening socket is no longer one. *)
                ()
            | exception (Eio.Io _ as e) ->
                (* The system's or the network's, not the socket's, so it may
                   pass: no descriptor or memory left, or an error of the new
                   connection, which accept gives on Linux. *)
                report t e;
                Eio.Time.sleep t.clock 0.05;
                loop ()
            | exception e ->
                if not (!stopped || t.closed || t.draining) then report t e
        in
        loop ())
