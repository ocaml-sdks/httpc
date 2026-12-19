(* Httpd_lwt_ssl on real sockets against Httpc_lwt_ssl: OpenSSL HTTPS
   (HTTP/2 and HTTP/1.1, in-memory certificate and PEM files), protocol
   enforcement, ocaml-tls fallback, cleartext fallback, argument checks, and
   close stopping listen. *)

open Httpc_test_support
module C = Httpc.Client

let ( let* ) = Lwt.bind
let print fmt = Printf.printf (fmt ^^ "\n%!")
let proto_str = function `Http1 -> "http1" | `Http2 -> "http2"

let handler ~on_slow (req : Httpd_lwt_ssl.request) =
  let tag = Printf.sprintf "%s https=%b" (proto_str req.protocol) req.https in
  match req.target with
  | "/slow" ->
      on_slow ();
      let* () = Lwt_unix.sleep 0.05 in
      Lwt.return (Httpd_lwt_ssl.response 200 (String (tag ^ " slow-ok")))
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
  | target ->
      Lwt.return (Httpd_lwt_ssl.response 200 (String (tag ^ " " ^ target)))

let fetch ?(meth = `GET) ?(body = Httpc_lwt_ssl.Empty) client url =
  let* r = Httpc_lwt_ssl.send client { meth; url; headers = []; body } in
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

let with_server ?context ?tls ?config ?(on_slow = ignore) f =
  let server = Httpd_lwt_ssl.create ?context ?tls ?config (handler ~on_slow) in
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
        let* () =
          fetch ~meth:`POST ~body:(Httpc_lwt_ssl.String "openssl") c
            (Printf.sprintf "https://127.0.0.1:%d/echo" port)
        in
        Httpc_lwt_ssl.close c;
        Lwt.return ())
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
        Httpc_lwt_ssl.close c;
        Lwt.return ())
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
        Httpc_lwt_ssl.close c;
        Lwt.return ())
  in
  print "== cleartext fallback";
  let* () =
    with_server (fun ~port ~server:_ ->
        let c = Httpc_lwt_ssl.create () in
        let* () = fetch c (Printf.sprintf "http://127.0.0.1:%d/plain" port) in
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
          Httpc_lwt_ssl.send c
            {
              meth = `GET;
              url = Printf.sprintf "https://127.0.0.1:%d/excess" port;
              headers = [];
              body = Empty;
            }
        in
        (match r with
        | Error _ -> print "excess rejected"
        | Ok _ -> print "excess unexpectedly succeeded");
        let* () = Lwt_unix.close fd in
        let* () = wait_conns server 0 100 in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/after" port) in
        Httpc_lwt_ssl.close c;
        Lwt.return ())
  in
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
          Httpc_lwt_ssl.upgrade c ~protocol:"websocket"
            {
              meth = `GET;
              url = Printf.sprintf "wss://127.0.0.1:%d/ws" port;
              headers = [];
              body = Empty;
            }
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
        let* r =
          Httpc_lwt.send c { meth = `GET; url; headers = []; body = Empty }
        in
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
      print "cert checks: %d" !cert_checks;
      Httpc_lwt.close c;
      Lwt.return ())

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
  Lwt_main.run (main ca_file cert_file key_file);
  exit 0
