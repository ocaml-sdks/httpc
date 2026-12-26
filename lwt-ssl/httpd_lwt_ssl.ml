(* Httpd_lwt with OpenSSL (ocaml-ssl, through lwt_ssl). *)

let init =
  let state = Atomic.make 0 in
  fun () ->
    let rec loop () =
      match Atomic.get state with
      | 2 -> ()
      | 0 ->
          if Atomic.compare_and_set state 0 1 then (
            match Ssl.init () with
            | () -> Atomic.set state 2
            | exception e ->
                Atomic.set state 0;
                raise e)
          else loop ()
      | _ -> loop ()
    in
    loop ()

let drain_errors () =
  let first = Ssl.Error.get_error () in
  let rec loop n =
    if n < 64 then
      let e = Ssl.Error.get_error () in
      if e.library_number <> 0 || e.reason_code <> 0 then loop (n + 1)
  in
  if first.library_number <> 0 || first.reason_code <> 0 then loop 0

let select_alpn protocols offered =
  let has_h2 = List.mem `Http2 protocols
  and has_h1 = List.mem `Http1 protocols in
  if has_h2 && List.mem "h2" offered then Some "h2"
  else if has_h1 && List.mem "http/1.1" offered then Some "http/1.1"
  else None

let configure ?(protocols = Httpd.Server.default_config.protocols) ctx =
  if protocols = [] then invalid_arg "Httpd_lwt_ssl.configure: no protocol";
  init ();
  Ssl.set_min_protocol_version ctx Ssl.TLSv1_2;
  Ssl.set_cipher_list ctx "ECDHE+AESGCM:ECDHE+CHACHA20:@SECLEVEL=2";
  Ssl.honor_cipher_order ctx;
  Ssl.set_context_alpn_select_callback ctx (select_alpn protocols)

let use_certificate ctx (chain, key) =
  let fail m = failwith ("Httpd_lwt_ssl: the server certificate: " ^ m) in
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
  let fail m = failwith ("Httpd_lwt_ssl: the server certificate: " ^ m) in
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
          "Httpd_lwt_ssl.context: give ~certificate or ~cert_file and ~key_file"
    | Some _, (Some _ | None), (Some _ | None) ->
        invalid_arg
          "Httpd_lwt_ssl.context: give either ~certificate or ~cert_file and \
           ~key_file, not both"
    | None, Some _, None | None, None, Some _ ->
        invalid_arg "Httpd_lwt_ssl.context: give both ~cert_file and ~key_file"
  in
  init ();
  let ctx =
    Ssl.create_context (Ssl.SSLv23 [@alert "-deprecated"]) Ssl.Server_context
  in
  configure ?protocols ctx;
  load ctx;
  ctx

module S = Httpd.Server.Make (Httpd_lwt.Runner)

type 'a io = 'a Lwt.t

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
  ssl : Ssl.context option;
  mutable alpn_protocols : Httpd.Server.protocol list;
  on_error : request option -> exn -> Printexc.raw_backtrace -> unit;
  on_refused : Unix.sockaddr option -> Httpd.Server.refusal -> unit;
  mutable stops : (int * (unit -> unit)) list;
  mutable next_stop : int;
  mutable handshaking : int;
  mutable hs_waiters : unit Lwt.u list;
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
   a load balancer do. Must be called synchronously before yielding. *)
let handshake_failure_sync () =
  let e = Ssl.Error.peek_last_error () in
  drain_errors ();
  match e.reason with
  | Some _ when e.library_number = 20 && e.reason_code = 294 ->
      None (* unexpected eof while reading *)
  | Some reason -> Some ("TLS: " ^ reason)
  | None -> None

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
  let started = Httpd_lwt.Runner.now () in
  if not t.draining then (
    t.draining <- true;
    stop_listeners t);
  Lwt.bind (S.drain ?timeout t.server) (fun () ->
      if t.handshaking = 0 then Lwt.return ()
      else
        match timeout with
        | Some d when Float.is_finite d ->
            let rem =
              Float.max 0. (d -. (Httpd_lwt.Runner.now () -. started))
            in
            if rem <= 0. then Lwt.return ()
            else
              let p, r = Lwt.task () in
              t.hs_waiters <- r :: t.hs_waiters;
              let timer = Lwt_unix.sleep rem in
              Lwt.finalize
                (fun () -> Lwt.pick [ p; timer ])
                (fun () ->
                  Lwt.cancel timer;
                  Lwt.cancel p;
                  Lwt.return ())
        | _ ->
            let p, r = Lwt.task () in
            t.hs_waiters <- r :: t.hs_waiters;
            p)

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

let close_fd fd =
  Lwt.async (fun () ->
      Lwt.catch (fun () -> Lwt_unix.close fd) (fun _ -> Lwt.return ()))

let socket (req : request) =
  Httpd.Server.Context.find Httpd_lwt.Runner.socket_key req.context

let context_of fd =
  Httpd.Server.Context.(add Httpd_lwt.Runner.socket_key fd empty)

let create ?context ?tls ?(config = Httpd.Server.default_config)
    ?(on_error = default_on_error) ?(on_refused = fun _ _ -> ()) ?refusal_page
    ?current_config ?on_connection ?on_response ?pool handler =
  if context <> None && tls <> None then
    invalid_arg "Httpd_lwt_ssl.create: give either ~context or ~tls, not both";
  Httpd_lwt.ignore_sigpipe ();
  if tls <> None then Httpd_lwt.seed_rng ();
  let server =
    S.create ?tls ~config ~on_error ~on_refused ?refusal_page ?current_config
      ?on_connection ?on_response ?pool () handler
  in
  {
    server;
    ssl = context;
    alpn_protocols = (S.config server).protocols;
    on_error;
    on_refused;
    stops = [];
    next_stop = 0;
    handshaking = 0;
    hs_waiters = [];
    draining = false;
    closed = false;
  }

let negotiated_protocol protocols ssl =
  match Ssl.get_negotiated_alpn_protocol ssl with
  | Some "h2" when List.mem `Http2 protocols -> Some `Http2
  | Some "h2" -> None
  | _ when List.mem `Http1 protocols -> Some `Http1
  | _ -> None

(* Lwt only changes the socket's mode when it next looks at it, which it does
   not do for the calls to OpenSSL made here: these would wait in a blocking
   socket, with the runtime lock. [Lwt_unix.blocking] makes the change now. *)
let set_nonblocking fd =
  Lwt_unix.set_blocking fd false;
  ignore (Lwt_unix.blocking fd : bool Lwt.t)

let ssl_flow fd ssl =
  set_nonblocking fd;
  let fd_closed () = Lwt_unix.state fd = Lwt_unix.Closed in
  let fatal = ref false in
  let wait_write_mid p k =
    Lwt.catch
      (fun () -> Lwt.bind p k)
      (function
        | Lwt.Canceled as e ->
            fatal := true;
            Lwt.fail e
        | e -> Lwt.fail e)
  in
  let rec write b off len =
    if len = 0 then Lwt.return ()
    else if !fatal || fd_closed () then
      Lwt.fail (Failure "the connection closed")
    else
      match Ssl.Runtime_lock.write ssl b off len with
      | n ->
          if n = 0 then Lwt.fail (Failure "the connection closed")
          else if n = len then Lwt.return ()
          else write b (off + n) (len - n)
      | exception Ssl.Write_error Ssl.Error_want_write ->
          wait_write_mid (Lwt_unix.wait_write fd) (fun () -> write b off len)
      | exception Ssl.Write_error Ssl.Error_want_read ->
          wait_write_mid (Lwt_unix.wait_read fd) (fun () -> write b off len)
      | exception exn ->
          fatal := true;
          drain_errors ();
          Lwt.fail exn
  in
  let rec write_bigstring b off len =
    if len = 0 then Lwt.return ()
    else if !fatal || fd_closed () then
      Lwt.fail (Failure "the connection closed")
    else
      match Ssl.Runtime_lock.write_bigarray ssl b off len with
      | n ->
          if n = 0 then Lwt.fail (Failure "the connection closed")
          else if n = len then Lwt.return ()
          else write_bigstring b (off + n) (len - n)
      | exception Ssl.Write_error Ssl.Error_want_write ->
          wait_write_mid (Lwt_unix.wait_write fd) (fun () ->
              write_bigstring b off len)
      | exception Ssl.Write_error Ssl.Error_want_read ->
          wait_write_mid (Lwt_unix.wait_read fd) (fun () ->
              write_bigstring b off len)
      | exception exn ->
          fatal := true;
          drain_errors ();
          Lwt.fail exn
  in
  (* What a read found after a full record, as it filled the buffer: the
     next read fails with it, so that the record is not lost. *)
  let later = ref None in
  let read buf ~off ~len =
    let rec drain_more total =
      if total >= len || !fatal || fd_closed () then total
      else
        match
          Ssl.Runtime_lock.read_into_bigarray ssl buf (off + total) (len - total)
        with
        | n when n > 0 ->
            let total = total + n in
            if n >= 16384 && total < len then drain_more total else total
        | _ -> total
        | exception
            Ssl.Read_error
              ( Ssl.Error_want_read | Ssl.Error_want_write
              | Ssl.Error_zero_return ) ->
            total
        | exception exn ->
            fatal := true;
            drain_errors ();
            later := Some exn;
            total
    in
    let rec loop () =
      if len = 0 || fd_closed () then Lwt.return 0
      else if Option.is_some !later then Lwt.fail (Option.get !later)
      else if !fatal then Lwt.fail (Failure "TLS connection failed")
      else
        match Ssl.Runtime_lock.read_into_bigarray ssl buf off len with
        | n ->
            if n > 0 then
              let total = if n >= 16384 && n < len then drain_more n else n in
              Lwt.return total
            else Lwt.return 0
        | exception Ssl.Read_error Ssl.Error_zero_return -> Lwt.return 0
        | exception Ssl.Read_error Ssl.Error_want_read ->
            Lwt.bind (Lwt_unix.wait_read fd) loop
        | exception Ssl.Read_error Ssl.Error_want_write ->
            Lwt.bind (Lwt_unix.wait_write fd) loop
        | exception exn ->
            fatal := true;
            drain_errors ();
            Lwt.fail exn
    in
    loop ()
  in
  {
    Httpd_lwt.read;
    write =
      (fun str -> write (Bytes.unsafe_of_string str) 0 (String.length str));
    write_bigstring = (fun b ~off ~len -> write_bigstring b off len);
    finish =
      (fun () ->
        (* All of close_notify, which a full socket holds back. *)
        let rec notify () =
          if !fatal || fd_closed () then Lwt.return ()
          else
            match Ssl.close_notify ssl with
            | (_ : bool) -> Lwt.return ()
            | exception Ssl.Connection_error Ssl.Error_want_write ->
                Lwt.bind (Lwt_unix.wait_write fd) notify
            | exception _ ->
                fatal := true;
                drain_errors ();
                Lwt.return ()
        in
        notify ());
    shutdown =
      (fun () ->
        if (not !fatal) && not (fd_closed ()) then
          try ignore (Ssl.close_notify ssl : bool) with _ -> drain_errors ());
  }

let serve_openssl ?next ?peer t ctx fd =
  S.accept ?next ?peer ~context:(context_of fd) t.server
    ~close:(fun () -> close_fd fd)
    (fun place ->
      let header_timeout = (config t).header_timeout in
      let stopped = ref false and cancel_hs = ref ignore in
      let stop () =
        if not !stopped then (
          stopped := true;
          (try Lwt_unix.shutdown fd Unix.SHUTDOWN_ALL
           with Unix.Unix_error _ -> ());
          !cancel_hs ())
      in
      let unregister = register_stop t stop in
      S.on_make_way place stop;
      (* The handshake and the first request's head share [header_timeout]. *)
      let started = Httpd_lwt.Runner.now () in
      let timeout_p =
        if Float.is_finite header_timeout then (
          let p = Lwt_unix.sleep header_timeout in
          Lwt.on_success p (fun () ->
              if not !stopped then too_slow t ~peer;
              stop ());
          Some p)
        else None
      in
      t.handshaking <- t.handshaking + 1;
      let hs =
        Lwt.finalize
          (fun () ->
            if !stopped || t.closed || t.draining then Lwt.return None
            else
              Lwt.catch
                (fun () ->
                  set_nonblocking fd;
                  sync_alpn t;
                  let u = Lwt_ssl.embed_uninitialized_socket fd ctx in
                  let ssl = Lwt_ssl.ssl_socket_of_uninitialized_socket u in
                  (* Not [Ssl.Runtime_lock.accept]: up to ocaml-ssl 0.8.1, it keeps
                     the runtime lock, which the function that chooses the
                     protocol then waits for, for ever. *)
                  let rec accept_loop () =
                    if
                      !stopped || t.closed || t.draining
                      || Lwt_unix.state fd = Lwt_unix.Closed
                    then Lwt.return None
                    else (
                      drain_errors ();
                      match Ssl.accept ssl with
                      | () -> Lwt.return (Some ssl)
                      | exception Ssl.Accept_error Ssl.Error_want_read ->
                          let w = Lwt_unix.wait_read fd in
                          (cancel_hs := fun () -> Lwt.cancel w);
                          Lwt.bind w accept_loop
                      | exception Ssl.Accept_error Ssl.Error_want_write ->
                          let w = Lwt_unix.wait_write fd in
                          (cancel_hs := fun () -> Lwt.cancel w);
                          Lwt.bind w accept_loop
                      | exception Ssl.Accept_error _ ->
                          let reason = handshake_failure_sync () in
                          if not !stopped then
                            Option.iter (refused t ~peer) reason;
                          Lwt.return None)
                  in
                  accept_loop ())
                (function
                  | Lwt.Canceled when !stopped -> Lwt.return None
                  | Lwt.Canceled as e ->
                      (try Lwt_unix.shutdown fd Unix.SHUTDOWN_ALL
                       with Unix.Unix_error _ -> ());
                      close_fd fd;
                      Lwt.fail e
                  | _ ->
                      drain_errors ();
                      Lwt.return None))
          (fun () ->
            Option.iter Lwt.cancel timeout_p;
            cancel_hs := ignore;
            unregister ();
            t.handshaking <- t.handshaking - 1;
            if t.handshaking = 0 then (
              let ws = t.hs_waiters in
              t.hs_waiters <- [];
              List.iter
                (fun w ->
                  try Lwt.wakeup_later w () with Invalid_argument _ -> ())
                ws);
            Lwt.return ())
      in
      Lwt.bind hs (function
        | None ->
            (try Lwt_unix.shutdown fd Unix.SHUTDOWN_ALL
             with Unix.Unix_error _ -> ());
            close_fd fd;
            Lwt.return ()
        | Some ssl -> (
            if !stopped || t.closed || t.draining then (
              (if not !stopped then
                 try ignore (Ssl.close_notify ssl : bool)
                 with _ -> drain_errors ());
              (try Lwt_unix.shutdown fd Unix.SHUTDOWN_ALL
               with Unix.Unix_error _ -> ());
              close_fd fd;
              Lwt.return ())
            else
              match negotiated_protocol (config t).protocols ssl with
              | None ->
                  refused t ~peer
                    "TLS: the client did not negotiate a protocol that the \
                     server speaks";
                  (try ignore (Ssl.close_notify ssl : bool)
                   with _ -> drain_errors ());
                  (try Lwt_unix.shutdown fd Unix.SHUTDOWN_ALL
                   with Unix.Unix_error _ -> ());
                  close_fd fd;
                  Lwt.return ()
              | Some protocol ->
                  let sock =
                    Httpd_lwt.Runner.of_fd ~flow:(ssl_flow fd ssl) fd
                  in
                  S.serve_tls ~started ?peer ~place t.server ~protocol sock)))

let serve_next ?next ?peer t fd =
  match t.ssl with
  | Some ctx -> serve_openssl ?next ?peer t ctx fd
  | None ->
      S.serve ?next ?peer ~context:(context_of fd) t.server
        (Httpd_lwt.Runner.of_fd fd)

let serve ?peer t fd = serve_next ?peer t fd

let listen t sock =
  if t.closed || t.draining then Lwt.return ()
  else
    let stopped = ref false and cancel_accept = ref ignore in
    let stop () =
      if not !stopped then (
        stopped := true;
        !cancel_accept ())
    in
    let unregister = register_stop t stop in
    Lwt.finalize
      (fun () ->
        let rec loop () =
          if !stopped || t.closed || t.draining then Lwt.return ()
          else
            (* Only the wait for a connection is under [Lwt.catch]: the rest
               of the loop, called from there, would keep its handler, and
               memory, for each connection. *)
            Lwt.bind (accept ()) (function
              | `Accepted (fd, peer) ->
                  cancel_accept := ignore;
                  if !stopped || t.closed || t.draining then (
                    close_fd fd;
                    Lwt.return ())
                  else
                    (* The next one once this one has its place. *)
                    let admitted, admit = Lwt.task () in
                    let released = ref false in
                    let release_admit () =
                      if not !released then (
                        released := true;
                        Lwt.wakeup_later admit ())
                    in
                    Lwt.async (fun () ->
                        Lwt.finalize
                          (fun () -> serve_next ~next:release_admit ~peer t fd)
                          (fun () ->
                            release_admit ();
                            Lwt.return ()));
                    Lwt.bind admitted loop
              | `Again -> loop ()
              | `Later -> Lwt.bind (Lwt_unix.sleep 0.05) loop
              | `Stop -> Lwt.return ())
        and accept () =
          let cancelled = ref false in
          let q =
            Lwt.catch
              (fun () ->
                let p = Lwt_unix.accept ~cloexec:true sock in
                (cancel_accept := fun () -> Lwt.cancel p);
                Lwt.on_success p (fun (fd, _) -> if !cancelled then close_fd fd);
                Lwt.map (fun accepted -> `Accepted accepted) p)
              (function
                | Lwt.Canceled when !stopped -> Lwt.return `Stop
                | Lwt.Canceled as e -> Lwt.fail e
                | Unix.Unix_error
                    ( (ECONNABORTED | ECONNRESET | EINTR | EAGAIN | EWOULDBLOCK),
                      _,
                      _ ) ->
                    Lwt.return `Again
                | Unix.Unix_error ((EBADF | EINVAL | ENOTSOCK), _, _)
                | Invalid_argument _ ->
                    (* The listening socket is no longer one. *)
                    Lwt.return `Stop
                | Unix.Unix_error _ as e ->
                    (* The system's or the network's, not the socket's, so it
                       may pass: no descriptor or memory left, or an error of
                       the new connection, which accept gives on Linux. *)
                    report t e;
                    Lwt.return `Later
                | e ->
                    if not (!stopped || t.closed || t.draining) then report t e;
                    Lwt.return `Stop)
          in
          Lwt.on_cancel q (fun () -> cancelled := true);
          q
        in
        loop ())
      (fun () ->
        cancel_accept := ignore;
        unregister ();
        Lwt.return ())
