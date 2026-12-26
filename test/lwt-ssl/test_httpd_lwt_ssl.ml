(* Httpd_lwt_ssl on real sockets against Httpc_lwt_ssl: OpenSSL HTTPS
   (HTTP/2 and HTTP/1.1, in-memory certificate and PEM files), protocol
   enforcement, ocaml-tls fallback, cleartext fallback, argument checks, and
   close stopping listen. *)

open Httpc_test_support
module C = Httpc.Client

let ( let* ) = Lwt.bind
let print fmt = Printf.printf (fmt ^^ "\n%!")
let proto_str = function `Http1 -> "http1" | `Http2 -> "http2"

(* The socket of a request is bound to the port that the client asked for. *)
let own_socket (req : Httpd_lwt_ssl.request) =
  match Httpd_lwt_ssl.socket req with
  | None -> "no socket"
  | Some fd -> (
      match Lwt_unix.getsockname fd with
      | Unix.ADDR_INET (_, port) ->
          let host =
            Option.value ~default:""
              (Navette_kit.Headers.get req.headers "host")
          in
          if String.ends_with ~suffix:(Printf.sprintf ":%d" port) host then
            "its own socket"
          else "another socket"
      | Unix.ADDR_UNIX _ -> "a Unix-domain socket")

let handler ~on_slow (req : Httpd_lwt_ssl.request) =
  let local =
    match req.peer with
    | Some (Unix.ADDR_INET (a, _)) -> a = Unix.inet_addr_loopback
    | _ -> false
  in
  let tag =
    Printf.sprintf "%s https=%b peer=%b" (proto_str req.protocol) req.https
      local
  in
  match req.target with
  | "/slow" ->
      on_slow ();
      let* () = Lwt_unix.sleep 0.05 in
      Lwt.return (Httpd_lwt_ssl.response 200 (String (tag ^ " slow-ok")))
  | "/socket" ->
      Lwt.return
        (Httpd_lwt_ssl.response 200 (String (tag ^ " " ^ own_socket req)))
  | "/echo" -> (
      let* b = Httpd_lwt_ssl.Body.to_string req.body in
      match b with
      | Ok s -> Lwt.return (Httpd_lwt_ssl.response 200 (String (tag ^ " " ^ s)))
      | Error e ->
          Lwt.return
            (Httpd_lwt_ssl.response 500
               (String (Httpd.Server.error_to_string e))))
  | "/ws" ->
      Lwt.return
        (Httpd_lwt_ssl.upgrade ~protocol:"websocket"
           ~headers:[ ("Sec-WebSocket-Accept", "lwt-ssl-ok") ]
           (fun u ->
             let* _ = Httpd_lwt_ssl.Upgraded.write u "hi" in
             let rec loop () =
               let* r = Httpd_lwt_ssl.Upgraded.read u in
               match r with
               | Ok (Some s) -> (
                   let* w = Httpd_lwt_ssl.Upgraded.write u ("echo:" ^ s) in
                   match w with Ok () -> loop () | Error _ -> Lwt.return ())
               | Ok None | Error _ -> Lwt.return ()
             in
             loop ()))
  | "/close" ->
      Lwt.return
        (Httpd_lwt_ssl.response
           ~headers:[ ("connection", "close") ]
           200
           (String (tag ^ " close")))
  | _ when req.meth = `Other "CONNECT" ->
      print "the proxy got: CONNECT %s, %s" req.target
        (Option.value ~default:"no credentials"
           (Navette_kit.Headers.get req.headers "proxy-authorization"));
      Lwt.return (Httpd_lwt_ssl.response 403 (String "no tunnel"))
  | target ->
      Lwt.return (Httpd_lwt_ssl.response 200 (String (tag ^ " " ^ target)))

let fetch ?(meth = `GET) ?(headers = []) ?(body = Httpc_lwt_ssl.Empty) client
    url =
  let* r = Httpc_lwt_ssl.send client ~headers ~body meth url in
  match r with
  | Error { reason = `Connect _; _ } ->
      print "err: connect failed";
      Lwt.return ()
  | Error e ->
      print "err: %s" (C.error_to_string e);
      Lwt.return ()
  | Ok resp -> (
      let* b = Httpc_lwt_ssl.Body.to_string resp.body in
      match b with
      | Ok s ->
          print "%d %s" resp.status s;
          Lwt.return ()
      | Error e ->
          print "body err: %s" (C.error_to_string e);
          Lwt.return ())

let with_server ?context ?tls ?config ?pool ?on_connection ?on_response
    ?on_refused ?(on_slow = ignore) ?current_config f =
  let server =
    Httpd_lwt_ssl.create ?context ?current_config ?tls ?config ?pool
      ?on_connection ?on_response ?on_refused (handler ~on_slow)
  in
  let sock = Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.setsockopt sock Unix.SO_REUSEADDR true;
  let* () = Lwt_unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
  Lwt_unix.listen sock 16;
  let port =
    match Lwt_unix.getsockname sock with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> assert false
  in
  let listening = Httpd_lwt_ssl.listen server sock in
  Lwt.finalize
    (fun () ->
      let* () = f ~port ~server in
      Httpd_lwt_ssl.close server;
      let* () = listening in
      print "listen stopped";
      Lwt.return ())
    (fun () ->
      Lwt.catch (fun () -> Lwt_unix.close sock) (fun _ -> Lwt.return ()))

let main ca_file cert_file key_file =
  let client_ctx = Httpc_lwt_ssl.context ~ca_file () in
  print "== argument checks";
  (match Httpd_lwt_ssl.context () with
  | _ -> print "unexpected ok"
  | exception Invalid_argument _ -> print "no cert rejected");
  (match
     let context =
       Httpd_lwt_ssl.context ~certificate:([ Certs.cert ], Certs.key) ()
     in
     let tls =
       Result.get_ok
         (Tls.Config.server
            ~certificates:(`Single ([ Certs.cert ], Certs.key))
            ())
     in
     ignore (Httpd_lwt_ssl.create ~context ~tls (handler ~on_slow:ignore))
   with
  | () -> print "unexpected ok"
  | exception Invalid_argument _ -> print "both context and tls rejected");
  print "== OpenSSL HTTPS HTTP/2 (in-memory certificate)";
  let ctx_h2 =
    Httpd_lwt_ssl.context ~certificate:([ Certs.cert ], Certs.key) ()
  in
  let* () =
    with_server ~context:ctx_h2 (fun ~port ~server:_ ->
        let c = Httpc_lwt_ssl.create ~context:client_ctx () in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/ssl2" port) in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/socket" port) in
        let* () =
          fetch ~meth:`POST ~body:(Httpc_lwt_ssl.String "openssl") c
            (Printf.sprintf "https://127.0.0.1:%d/echo" port)
        in
        Httpc_lwt_ssl.close c;
        Lwt.return ())
  in
  print "== current_config changes the protocols";
  (* The first handshake after the change already has them. *)
  let protocols = ref [ `Http1; `Http2 ] in
  let* () =
    with_server
      ~context:
        (Httpd_lwt_ssl.context ~certificate:([ Certs.cert ], Certs.key) ())
      ~current_config:(fun () ->
        { Httpd.Server.default_config with protocols = !protocols })
      (fun ~port ~server:_ ->
        Lwt_list.iter_s
          (fun l ->
            protocols := l;
            let c = Httpc_lwt_ssl.create ~context:client_ctx () in
            let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/" port) in
            Httpc_lwt_ssl.close c;
            Lwt.return ())
          [ [ `Http1; `Http2 ]; [ `Http1 ]; [ `Http2 ] ])
  in
  print "== OpenSSL HTTPS HTTP/1.1 (PEM files)";
  let ctx_h1 =
    Httpd_lwt_ssl.context ~protocols:[ `Http1 ] ~cert_file ~key_file ()
  in
  let* () =
    with_server ~context:ctx_h1
      ~config:{ Httpd.Server.default_config with protocols = [ `Http1 ] }
      (fun ~port ~server:_ ->
        let c = Httpc_lwt_ssl.create ~context:client_ctx () in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/ssl1" port) in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/socket" port) in
        Httpc_lwt_ssl.close c;
        Lwt.return ())
  in
  print "== behind a proxy that runs TLS: tls_proxy";
  let* () =
    with_server
      ~config:
        {
          Httpd.Server.default_config with
          tls_proxy = Proto_header "x-forwarded-proto";
        } (fun ~port ~server:_ ->
        let c = Httpc_lwt_ssl.create () in
        let url = Printf.sprintf "http://127.0.0.1:%d/proxied" port in
        let proto p = [ ("x-forwarded-proto", p) ] in
        let* () = fetch ~headers:(proto "https") c url in
        let* () = fetch ~headers:(proto "http") c url in
        let* () = fetch c url in
        Httpc_lwt_ssl.close c;
        Lwt.return ())
  in
  (* The server is the proxy: it refuses the tunnel, once it has printed the
     credentials. 192.0.2.1 is of TEST-NET-1: refused before any
     connection. *)
  print "== the password of a proxy: cleartext_proxy_password";
  let* () =
    with_server (fun ~port ~server:_ ->
        let through ?(host = Printf.sprintf "127.0.0.1:%d" port) label cleartext
            cleartext_proxy_password =
          let c =
            Httpc_lwt_ssl.create ~context:client_ctx
              ~config:
                {
                  C.default_config with
                  proxy =
                    Proxy { url = "http://user:pass@" ^ host; no_proxy = "" };
                  cleartext;
                  cleartext_proxy_password;
                }
              ()
          in
          let* r = Httpc_lwt_ssl.send c `GET "https://example.test/" in
          (match r with
          | Ok resp -> print "%s: %d" label resp.status
          | Error e ->
              print "%s: %s" label (Mask.port port (C.error_to_string e)));
          Httpc_lwt_ssl.close c;
          Lwt.return ()
        in
        let* () = through "local proxy, by default" C.Cleartext_local false in
        let* () = through "local proxy, No_cleartext" C.No_cleartext false in
        let* () =
          through "local proxy, No_cleartext, allowed" C.No_cleartext true
        in
        through ~host:"192.0.2.1:9" "another proxy, by default"
          C.Cleartext_local false)
  in
  print "== OpenSSL HTTP/2-only rejects HTTP/1.1 client";
  let ctx_h2_only =
    Httpd_lwt_ssl.context ~protocols:[ `Http2 ]
      ~certificate:([ Certs.cert ], Certs.key)
      ()
  in
  let* () =
    with_server ~context:ctx_h2_only
      ~config:{ Httpd.Server.default_config with protocols = [ `Http2 ] }
      (fun ~port ~server:_ ->
        let c =
          Httpc_lwt_ssl.create ~context:client_ctx
            ~config:{ C.default_config with protocols = [ `Http1 ] }
            ()
        in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/nope" port) in
        Httpc_lwt_ssl.close c;
        Lwt.return ())
  in
  print "== ocaml-tls fallback";
  let ocaml_tls =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ Certs.cert ], Certs.key))
         ~alpn_protocols:[ "h2"; "http/1.1" ] ())
  in
  let* () =
    with_server ~tls:ocaml_tls (fun ~port ~server:_ ->
        let c = Httpc_lwt_ssl.create ~context:client_ctx () in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/otls" port) in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/socket" port) in
        Httpc_lwt_ssl.close c;
        Lwt.return ())
  in
  print "== cleartext fallback";
  let* () =
    with_server (fun ~port ~server:_ ->
        let c = Httpc_lwt_ssl.create () in
        let* () = fetch c (Printf.sprintf "http://127.0.0.1:%d/plain" port) in
        let* () = fetch c (Printf.sprintf "http://127.0.0.1:%d/socket" port) in
        Httpc_lwt_ssl.close c;
        Lwt.return ())
  in
  let rec wait_conns server target n =
    if Httpd_lwt_ssl.connections server = target || n = 0 then Lwt.return ()
    else
      let* () = Lwt_unix.sleep 0.02 in
      wait_conns server target (n - 1)
  in
  let connect_raw port =
    let fd = Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
    let* () =
      Lwt_unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port))
    in
    Lwt.return fd
  in
  let read_all_fd fd =
    let buf = Buffer.create 64 and tmp = Bytes.create 256 in
    let rec loop () =
      Lwt.catch
        (fun () ->
          let* n = Lwt_unix.read fd tmp 0 (Bytes.length tmp) in
          if n = 0 then Lwt.return (Buffer.contents buf)
          else (
            Buffer.add_subbytes buf tmp 0 n;
            loop ()))
        (fun _ -> Lwt.return (Buffer.contents buf))
    in
    loop ()
  in
  print "== OpenSSL handshake header_timeout";
  let* () =
    with_server ~context:ctx_h2
      ~config:{ Httpd.Server.default_config with header_timeout = 0.15 }
      ~on_refused:(fun peer -> function
        | Slow_client { during = `Handshake; _ } ->
            print "slow handshake, an address: %b" (peer <> None)
        | _ -> print "another refusal")
      (fun ~port ~server ->
        let* fd = connect_raw port in
        let* resp = read_all_fd fd in
        let* () = Lwt_unix.close fd in
        let* () = wait_conns server 0 100 in
        print "openssl handshake timeout: empty=%b conns=%d" (resp = "")
          (Httpd_lwt_ssl.connections server);
        Lwt.return ())
  in
  print "== OpenSSL max_connections includes handshaking";
  let* () =
    with_server ~context:ctx_h2
      ~config:{ Httpd.Server.default_config with max_connections = 1 }
      (fun ~port ~server ->
        let c = Httpc_lwt_ssl.create ~context:client_ctx () in
        let* fd = connect_raw port in
        let* () = wait_conns server 1 100 in
        print "while handshaking: conns=%d" (Httpd_lwt_ssl.connections server);
        let* r =
          Httpc_lwt_ssl.send c `GET
            (Printf.sprintf "https://127.0.0.1:%d/excess" port)
        in
        (match r with
        | Error _ -> print "failed"
        | Ok _ -> print "the handshake that went nowhere gave its place");
        let* () = Lwt_unix.close fd in
        let* () = wait_conns server 0 100 in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/after" port) in
        Httpc_lwt_ssl.close c;
        Lwt.return ())
  in
  print "== a pool for two servers, on_connection and on_response";
  let pool = Httpd.Server.Pool.create ~max_connections:1 () in
  let refusing = ref false and opened = ref 0 and closed = ref 0 in
  let known = ref true and responses = ref [] in
  let on_connection peer =
    if peer = None then known := false;
    if !refusing then Httpd.Server.Refuse
    else (
      incr opened;
      Httpd.Server.admit ~on_close:(fun () -> incr closed) ())
  in
  let on_response (r : Httpd_lwt_ssl.request) (s : Httpd.Server.sent) =
    responses := (r.target, s.status, s.bytes, s.complete) :: !responses
  in
  let* () =
    with_server ~context:ctx_h2 ~pool ~on_connection ~on_response
      (fun ~port:p1 ~server:one ->
        with_server ~context:ctx_h2 ~pool ~on_connection ~on_response
          (fun ~port:p2 ~server:two ->
            let url p path = Printf.sprintf "https://127.0.0.1:%d%s" p path in
            let c = Httpc_lwt_ssl.create ~context:client_ctx () in
            let* () = fetch c (url p1 "/one") in
            (* The first server's connection leaves. *)
            let* () = fetch c (url p2 "/two") in
            print "connections: %d and %d, %d in the pool"
              (Httpd_lwt_ssl.connections one)
              (Httpd_lwt_ssl.connections two)
              (Httpd.Server.Pool.connections pool);
            refusing := true;
            let c' = Httpc_lwt_ssl.create ~context:client_ctx () in
            let* r = Httpc_lwt_ssl.send c' `GET (url p1 "/no") in
            (match r with
            | Ok _ -> print "not refused"
            | Error _ -> print "refused");
            Httpc_lwt_ssl.close c;
            Httpc_lwt_ssl.close c';
            Lwt.return ()))
  in
  let* () = Lwt_unix.sleep 0.2 in
  print "addresses known: %b, connections: %d opened, %d closed" !known !opened
    !closed;
  List.iter
    (fun (target, status, bytes, complete) ->
      print "%s: %d, %d bytes, complete: %b" target status bytes complete)
    (List.rev !responses);
  print "== OpenSSL graceful drain cancels handshake and finishes HTTP/2";
  let started, set_started = Lwt.wait () in
  let* () =
    with_server ~context:ctx_h2
      ~on_slow:(fun () -> Lwt.wakeup_later set_started ())
      (fun ~port ~server ->
        let c = Httpc_lwt_ssl.create ~context:client_ctx () in
        let req = fetch c (Printf.sprintf "https://127.0.0.1:%d/slow" port) in
        let* () = started in
        let* raw = connect_raw port in
        let* () = wait_conns server 2 100 in
        let* () = Httpd_lwt_ssl.drain ~timeout:2. server in
        let* () = req in
        let* _ = read_all_fd raw in
        let* () = Lwt_unix.close raw in
        let* () = wait_conns server 0 100 in
        print "openssl drained: conns=%d" (Httpd_lwt_ssl.connections server);
        Httpc_lwt_ssl.close c;
        Lwt.return ())
  in
  print "== OpenSSL upgrade wss://";
  let* () =
    with_server ~context:ctx_h2 (fun ~port ~server ->
        let c = Httpc_lwt_ssl.create ~context:client_ctx () in
        let read_exact u n =
          let buf = Buffer.create n in
          let rec loop () =
            if Buffer.length buf >= n then Lwt.return (Buffer.contents buf)
            else
              let* r = Httpc_lwt_ssl.Upgraded.read u in
              match r with
              | Ok (Some s) ->
                  Buffer.add_string buf s;
                  loop ()
              | Ok None -> Lwt.return (Buffer.contents buf)
              | Error e -> Lwt.fail_with (C.error_to_string e)
          in
          loop ()
        in
        let* r =
          Httpc_lwt_ssl.upgrade c ~protocol:"websocket" `GET
            (Printf.sprintf "wss://127.0.0.1:%d/ws" port)
        in
        let* () =
          match r with
          | Ok (`Upgraded u) ->
              let accept =
                Option.value ~default:"none"
                  (Navette_kit.Headers.get
                     (Httpc_lwt_ssl.Upgraded.headers u)
                     "sec-websocket-accept")
              in
              let* first = read_exact u 2 in
              let* _ = Httpc_lwt_ssl.Upgraded.write u "hello" in
              let* reply = read_exact u 10 in
              Httpc_lwt_ssl.Upgraded.close u;
              let* () = wait_conns server 0 100 in
              print "accept=%s first=%s reply=%s conns=%d" accept first reply
                (Httpd_lwt_ssl.connections server);
              Lwt.return ()
          | Ok (`Response resp) ->
              print "unexpected %d" resp.status;
              Lwt.return ()
          | Error e ->
              print "err: %s" (C.error_to_string e);
              Lwt.return ()
        in
        Httpc_lwt_ssl.close c;
        Lwt.return ())
  in
  print "== OpenSSL TLS 1.3 session resumption";
  with_server ~context:ctx_h1
    ~config:{ Httpd.Server.default_config with protocols = [ `Http1 ] }
    (fun ~port ~server:_ ->
      let cert_checks = ref 0 in
      let base_auth =
        X509.Authenticator.chain_of_trust
          ~time:(fun () -> Some (Ptime_clock.now ()))
          [ Certs.ca ]
      in
      let auth ?ip ~host certs =
        incr cert_checks;
        base_auth ?ip ~host certs
      in
      let c =
        Httpc_lwt.create ~tls:(Ocaml_tls auth)
          ~config:{ C.default_config with protocols = [ `Http1 ] }
          ()
      in
      let fetch_otls url =
        let* r = Httpc_lwt.send c `GET url in
        match r with
        | Error e ->
            print "err: %s" (C.error_to_string e);
            Lwt.return ()
        | Ok resp -> (
            let* b = Httpc_lwt.Body.to_string resp.body in
            match b with
            | Ok s ->
                print "%d %s" resp.status s;
                Lwt.return ()
            | Error e ->
                print "body err: %s" (C.error_to_string e);
                Lwt.return ())
      in
      let url = Printf.sprintf "https://127.0.0.1:%d/close" port in
      let* () = fetch_otls url in
      let* () = fetch_otls url in
      let* () = fetch_otls url in
      (* OpenSSL 4.1 gives tickets only to a client that announces that it takes
         them, which ocaml-tls 2.1.5 does not do before it has one: each
         connection then has its certificate checked. *)
      let { Ssl.major; minor; _ } = Ssl.native_library_version in
      let resumed =
        !cert_checks = 1 || (!cert_checks = 3 && (major, minor) >= (4, 1))
      in
      print "sessions resumed, if ocaml-tls can: %b" resumed;
      Httpc_lwt.close c;
      Lwt.return ())

(* A listening TCP socket, and its port. *)
let tcp_socket () =
  let s = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen s 16;
  Unix.set_nonblock s;
  match Unix.getsockname s with
  | Unix.ADDR_INET (_, p) -> (s, p)
  | _ -> assert false

(* What the accept loop keeps of each connection, once it has closed. *)
let test_memory () =
  print "== memory after many connections";
  let server =
    Httpd_lwt_ssl.create (fun _ ->
        Lwt.return (Httpd_lwt_ssl.response 200 Empty))
  in
  let s, p = tcp_socket () in
  let sock = Lwt_unix.of_unix_file_descr ~blocking:false s in
  let listening = Httpd_lwt_ssl.listen server sock in
  let rec connections n =
    if n = 0 then Lwt.return ()
    else
      let c = Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
      let* () =
        Lwt_unix.connect c (Unix.ADDR_INET (Unix.inet_addr_loopback, p))
      in
      let* () = Lwt_unix.close c in
      connections (n - 1)
  in
  let rec idle () =
    let* () = Lwt_unix.sleep 0.01 in
    if Httpd_lwt_ssl.connections server > 0 then idle () else Lwt.return ()
  in
  let live () =
    let* () = idle () in
    Gc.compact ();
    Lwt.return ((Gc.stat ()).live_words * (Sys.word_size / 8))
  in
  let* () = connections 200 in
  let* before = live () in
  let* () = connections 1000 in
  let* after = live () in
  let each = (after - before) / 1000 in
  if each < 60 then print "nothing kept" else print "%d bytes each" each;
  Httpd_lwt_ssl.close server;
  let* () = listening in
  Lwt_unix.close sock

(* A UDP socket, on which accept fails with EOPNOTSUPP; then a TCP one
   takes its descriptor. *)
let test_accept_errors () =
  print "== accept fails for a time";
  let errors = ref 0 in
  let server =
    Httpd_lwt_ssl.create
      ~on_error:(fun _ _ _ -> incr errors)
      (fun _ ->
        Lwt.return (Httpd_lwt_ssl.response 200 (String "accepted at last")))
  in
  let udp = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_DGRAM 0 in
  let sock = Lwt_unix.of_unix_file_descr udp in
  let listening = Httpd_lwt_ssl.listen server sock in
  let* () = Lwt_unix.sleep 0.12 in
  print "reported: %b, without a busy loop: %b" (!errors > 0) (!errors <= 10);
  let s, p = tcp_socket () in
  Unix.dup2 ~cloexec:true s udp;
  (* On Windows, the copy is a blocking socket. *)
  Unix.set_nonblock udp;
  Unix.close s;
  let c = Httpc_lwt.create () in
  let* r = Httpc_lwt.send c `GET (Printf.sprintf "http://127.0.0.1:%d/" p) in
  let* () =
    match r with
    | Error e ->
        print "err: %s" (C.error_to_string e);
        Lwt.return ()
    | Ok resp ->
        let* b = Httpc_lwt.Body.to_string resp.body in
        print "%d %s" resp.status (Result.value ~default:"failed" b);
        Lwt.return ()
  in
  Httpc_lwt.close c;
  Httpd_lwt_ssl.close server;
  let* () = listening in
  Lwt_unix.close sock

(* A blocking client of OpenSSL's, for a thread. *)
let ssl_connect ?(max = Ssl.TLSv1_3) port =
  let ctx =
    Ssl.create_context (Ssl.SSLv23 [@alert "-deprecated"]) Ssl.Client_context
  in
  Ssl.set_max_protocol_version ctx max;
  let fd = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  let ssl = Ssl.embed_socket fd ctx in
  Ssl.connect ssl;
  (fd, ssl)

(* All that OpenSSL reads, and how it ends. *)
let ssl_read_all ssl =
  let buf = Bytes.create 4096 and all = Buffer.create 100 in
  let rec loop () =
    match Ssl.read ssl buf 0 4096 with
    | n ->
        Buffer.add_subbytes all buf 0 n;
        loop ()
    | exception Ssl.Read_error Ssl.Error_zero_return ->
        (Buffer.contents all, "close_notify")
    | exception Ssl.Read_error _ -> (Buffer.contents all, "no close_notify")
  in
  loop ()

(* The server's side of a connection. *)
let accept_ssl context sock =
  let* fd, _ = Lwt_unix.accept ~cloexec:true sock in
  let u = Lwt_ssl.embed_uninitialized_socket fd context in
  let* _ = Lwt_ssl.ssl_accept_handshake u in
  let ssl = Lwt_ssl.ssl_socket_of_uninitialized_socket u in
  Lwt.return (fd, Httpd_lwt_ssl.ssl_flow fd ssl)

(* A full record, and then the end of TCP without TLS's, both there when
   the server's flow reads: it gives the record, and then fails. *)
let test_last_record context =
  print "== a full TLS record, then TCP's end";
  let s, p = tcp_socket () in
  let sock = Lwt_unix.of_unix_file_descr ~blocking:false s in
  let peer =
    Lwt_preemptive.detach
      (fun () ->
        (* TLS 1.2, where nothing follows the handshake: unread bytes, such
           as a ticket's, would make the close a reset. *)
        let fd, ssl = ssl_connect ~max:Ssl.TLSv1_2 p in
        ignore (Ssl.write_substring ssl (String.make 16384 'x') 0 16384 : int);
        Unix.close fd)
      ()
  in
  let* fd, flow = accept_ssl context sock in
  let* () = peer in
  let buf = Bigstringaf.create 65536 in
  let* n = flow.Httpd_lwt.read buf ~off:0 ~len:65536 in
  print "%d bytes" n;
  let* () =
    Lwt.catch
      (fun () ->
        let* n = flow.read buf ~off:0 ~len:65536 in
        print "then %d" n;
        Lwt.return ())
      (fun _ ->
        print "then an error";
        Lwt.return ())
  in
  let* () = Lwt_unix.close fd in
  Lwt_unix.close sock

(* The output ends with close_notify and TCP's end, also when the socket
   is full at first, and the input goes on. *)
let test_shutdown_write context =
  let module R = Httpd_lwt.Runner in
  print "== the output ends, the input goes on";
  let s, p = tcp_socket () in
  let sock = Lwt_unix.of_unix_file_descr ~blocking:false s in
  let accept () =
    let* fd, flow = accept_ssl context sock in
    Lwt.return (fd, R.of_fd ~flow fd)
  in
  let peer =
    Lwt_preemptive.detach
      (fun () ->
        let fd, ssl = ssl_connect p in
        let read, how = ssl_read_all ssl in
        let tcp_end = Unix.read fd (Bytes.create 1) 0 1 = 0 in
        ignore (Ssl.write_substring ssl "bye" 0 3 : int);
        Unix.close fd;
        Printf.sprintf "the peer read %S, %s, TCP's end: %b" read how tcp_end)
      ()
  in
  let* _, t = accept () in
  let* () = R.write t [ "hello" ] in
  let* () = R.shutdown_write t in
  let* line = peer in
  print "%s" line;
  let buf = Bigstringaf.create 100 in
  let* n = R.read t buf ~off:0 ~len:100 in
  print "it answered %S" (Bigstringaf.substring buf ~off:0 ~len:n);
  R.close t;
  let go, set_go = Lwt.wait () in
  let peer =
    (* TLS 1.2, where nothing follows the handshake, such as a ticket. *)
    let* fd, _ = Lwt_preemptive.detach (ssl_connect ~max:Ssl.TLSv1_2) p in
    let* () = go in
    (* TCP's bytes, without TLS. *)
    Lwt_preemptive.detach
      (fun () ->
        let buf = Bytes.create 65536 in
        let rec count n =
          match Unix.read fd buf 0 65536 with 0 -> n | k -> count (n + k)
        in
        let n = count 0 in
        Unix.close fd;
        n)
      ()
  in
  let* fd, t = accept () in
  let ufd = Lwt_unix.unix_file_descr fd in
  let junk = Bytes.make 65536 'x' in
  let rec fill len n =
    match Unix.write ufd junk 0 len with
    | k -> fill len (n + k)
    | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> n
  in
  (* Until it takes nothing for 50 ms: the bytes go on moving to the peer's
     side for a while. Byte by byte at the end: macOS refuses a long write when
     there is little room, but takes a short one, such as close_notify. *)
  let rec settle n quiet =
    if quiet = 5 then Lwt.return n
    else
      let* () = Lwt_unix.sleep 0.01 in
      let n' = fill 1 (fill 65536 n) in
      settle n' (if n' = n then quiet + 1 else 0)
  in
  let* filled = settle 0 0 in
  let ending = R.shutdown_write t in
  let* () = Lwt_unix.sleep 0.02 in
  print "the socket is full: it waits: %b" (Lwt.is_sleeping ending);
  Lwt.wakeup_later set_go ();
  let* () = ending in
  let* n = peer in
  print "then the peer got close_notify: %b" (n > filled);
  R.close t;
  Lwt_unix.close sock

(* Handshakes that fail, and what [on_refused] gets. What OpenSSL says
   depends on its version. *)
let test_refused () =
  print "== on_refused";
  let refused = ref 0 in
  let config = { Httpd.Server.default_config with protocols = [ `Http2 ] } in
  let server =
    Httpd_lwt_ssl.create
      ~context:
        (Httpd_lwt_ssl.context ~protocols:[ `Http2 ]
           ~certificate:([ Certs.cert ], Certs.key)
           ())
      ~config
      ~on_refused:(fun peer refusal ->
        incr refused;
        match refusal with
        | Refused_connection why ->
            print "  an address: %b, TLS: %b" (peer <> None)
              (String.starts_with ~prefix:"TLS: " why)
        | Refused_request _ | Slow_client _ -> print "  something else")
      (fun _ -> Lwt.return (Httpd_lwt_ssl.response 200 Empty))
  in
  let s, p = tcp_socket () in
  let sock = Lwt_unix.of_unix_file_descr ~blocking:false s in
  let listening = Httpd_lwt_ssl.listen server sock in
  let send data =
    let c = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.connect c (Unix.ADDR_INET (Unix.inet_addr_loopback, p));
    ignore (Unix.write_substring c data 0 (String.length data) : int);
    Unix.shutdown c Unix.SHUTDOWN_SEND;
    (* The server closes. *)
    let* () =
      Lwt_preemptive.detach
        (fun () ->
          try ignore (Unix.read c (Bytes.create 100) 0 100 : int)
          with Unix.Unix_error _ -> ())
        ()
    in
    Unix.close c;
    Lwt.return ()
  in
  print "a client that says nothing";
  let* () = send "" in
  print "clear text";
  let* () = send "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n" in
  print "no HTTP/2";
  let* () =
    Lwt_preemptive.detach
      (fun () ->
        let fd, ssl = ssl_connect p in
        ignore (ssl_read_all ssl : string * string);
        Unix.close fd)
      ()
  in
  print "refused: %d" !refused;
  Httpd_lwt_ssl.close server;
  let* () = listening in
  Lwt_unix.close sock

(* A socket that the program accepted itself, in blocking mode. If the server
   left it so, OpenSSL would wait in it with the runtime lock, and nothing else
   would run, this client included: only a signal can end the test then. *)
let test_blocking_socket context client_ctx =
  print "== a socket in blocking mode";
  if not Sys.win32 then ignore (Unix.alarm 30 : int);
  let server = Httpd_lwt_ssl.create ~context (handler ~on_slow:ignore) in
  let sock = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 1;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> assert false
  in
  let c = Httpc_lwt_ssl.create ~context:client_ctx () in
  let fetched = fetch c (Printf.sprintf "https://127.0.0.1:%d/blocking" port) in
  let* fd, peer =
    Lwt_preemptive.detach (fun () -> Unix.accept ~cloexec:true sock) ()
  in
  Unix.clear_nonblock fd;
  let served =
    Httpd_lwt_ssl.serve ~peer server (Lwt_unix.of_unix_file_descr fd)
  in
  let* () = fetched in
  Httpc_lwt_ssl.close c;
  let* () = served in
  Httpd_lwt_ssl.close server;
  Unix.close sock;
  if not Sys.win32 then ignore (Unix.alarm 0 : int);
  Lwt.return ()

let () =
  let ca_file = Filename.temp_file "httpd_lwt_ssl_ca" ".pem" in
  let cert_file = Filename.temp_file "httpd_lwt_ssl_cert" ".pem" in
  let key_file = Filename.temp_file "httpd_lwt_ssl_key" ".pem" in
  at_exit (fun () ->
      List.iter
        (fun f -> try Sys.remove f with _ -> ())
        [ ca_file; cert_file; key_file ]);
  Out_channel.with_open_bin ca_file (fun oc ->
      output_string oc (X509.Certificate.encode_pem Certs.ca));
  Out_channel.with_open_bin cert_file (fun oc ->
      output_string oc (X509.Certificate.encode_pem Certs.cert));
  Out_channel.with_open_bin key_file (fun oc ->
      output_string oc (X509.Private_key.encode_pem Certs.key));
  Lwt_main.run
    (let* () = main ca_file cert_file key_file in
     let* () = test_memory () in
     let* () = test_accept_errors () in
     let context =
       Httpd_lwt_ssl.context ~certificate:([ Certs.cert ], Certs.key) ()
     in
     let* () = test_last_record context in
     let* () = test_shutdown_write context in
     let* () = test_refused () in
     test_blocking_socket context (Httpc_lwt_ssl.context ~ca_file ()));
  exit 0
