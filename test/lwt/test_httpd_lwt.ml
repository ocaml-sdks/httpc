(* Httpd_lwt on real sockets against Httpc_lwt: HTTP/1.1, HTTP/2 cleartext,
   streaming, ocaml-tls HTTPS (HTTP/1.1 and HTTP/2), and close stopping
   listen. *)

open Httpc_test_support
module C = Httpc.Client

let ( let* ) = Lwt.bind

(* What [with_response]'s function returned, whatever it is. *)
let ok p = Lwt.map Result.ok p
let print fmt = Printf.printf (fmt ^^ "\n%!")
let proto_str = function `Http1 -> "http1" | `Http2 -> "http2"

(* The socket of a request is bound to the port that the client asked for. *)
let own_socket (req : Httpd_lwt.request) =
  match Httpd_lwt.socket req with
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

let handler ~on_slow ~on_hold ~release_hold ~on_big (req : Httpd_lwt.request) =
  let tag = Printf.sprintf "%s https=%b" (proto_str req.protocol) req.https in
  match req.target with
  | "/slow" ->
      on_slow ();
      let* () = Lwt_unix.sleep 0.05 in
      Lwt.return (Httpd_lwt.response 200 (String (tag ^ " slow-ok")))
  | "/hold" ->
      on_hold ();
      let* () = release_hold () in
      Lwt.return (Httpd_lwt.response 200 (String (tag ^ " held")))
  | "/big" ->
      on_big ();
      Lwt.return
        (Httpd_lwt.response 200 (String (String.make (4 * 1024 * 1024) 'w')))
  | "/socket" ->
      Lwt.return (Httpd_lwt.response 200 (String (tag ^ " " ^ own_socket req)))
  | "/echo" -> (
      let* b = Httpd_lwt.Body.to_string req.body in
      match b with
      | Ok s -> Lwt.return (Httpd_lwt.response 200 (String (tag ^ " " ^ s)))
      | Error e ->
          Lwt.return
            (Httpd_lwt.response 500 (String (Httpd.Server.error_to_string e))))
  | "/stream" ->
      let pieces = ref [ "one-"; "two-"; "three" ] in
      let next () =
        match !pieces with
        | [] -> Lwt.return None
        | x :: rest ->
            pieces := rest;
            Lwt.return (Some x)
      in
      Lwt.return (Httpd_lwt.response 200 (Httpd_lwt.stream next))
  | "/ws" ->
      Lwt.return
        (Httpd_lwt.upgrade ~protocol:"websocket"
           ~headers:[ ("Sec-WebSocket-Accept", "lwt-ok") ]
           (fun u ->
             let* _ = Httpd_lwt.Upgraded.write u "hi" in
             let rec loop () =
               let* r = Httpd_lwt.Upgraded.read u in
               match r with
               | Ok (Some s) -> (
                   let* w = Httpd_lwt.Upgraded.write u ("echo:" ^ s) in
                   match w with Ok () -> loop () | Error _ -> Lwt.return ())
               | Ok None | Error _ -> Lwt.return ()
             in
             loop ()))
  | _ when req.meth = `Other "CONNECT" ->
      print "the proxy got: CONNECT %s, %s" req.target
        (Option.value ~default:"no credentials"
           (Navette_kit.Headers.get req.headers "proxy-authorization"));
      Lwt.return (Httpd_lwt.response 403 (String "no tunnel"))
  | target -> Lwt.return (Httpd_lwt.response 200 (String (tag ^ " " ^ target)))

let fetch ?(meth = `GET) ?(headers = []) ?(body = Httpc_lwt.Empty) client url =
  let* r = Httpc_lwt.send client ~headers ~body meth url in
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

let with_server ?tls ?config ?pool ?on_connection ?on_response
    ?(on_slow = ignore) ?(on_hold = ignore)
    ?(release_hold = fun () -> Lwt.return ()) ?(on_big = ignore) f =
  let server =
    Httpd_lwt.create ?tls ?config ?pool ?on_connection ?on_response
      ~on_error:(fun _ _ _ -> ())
      (handler ~on_slow ~on_hold ~release_hold ~on_big)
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
  let listening = Httpd_lwt.listen server sock in
  Lwt.finalize
    (fun () ->
      let* () = f ~port ~server in
      Httpd_lwt.close server;
      let* () = listening in
      print "listen stopped";
      Lwt.return ())
    (fun () ->
      Lwt.catch (fun () -> Lwt_unix.close sock) (fun _ -> Lwt.return ()))

let server_tls alpn =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:alpn ())

let main () =
  let authenticator =
    X509.Authenticator.chain_of_trust
      ~time:(fun () -> Some (Ptime_clock.now ()))
      [ Certs.ca ]
  in
  let client_tls = C.Ocaml_tls authenticator in
  print "== cleartext HTTP/1.1, POST, stream, and h2c";
  let* () =
    with_server (fun ~port ~server:_ ->
        let url p = Printf.sprintf "http://127.0.0.1:%d%s" port p in
        let c1 = Httpc_lwt.create () in
        let* () = fetch c1 (url "/hello") in
        let* () =
          fetch ~meth:`POST ~body:(Httpc_lwt.String "payload") c1 (url "/echo")
        in
        let* () = fetch c1 (url "/stream") in
        Httpc_lwt.close c1;
        let c2 =
          Httpc_lwt.create
            ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
            ()
        in
        let* () = fetch c2 (url "/h2c") in
        let* () =
          fetch ~meth:`POST ~body:(Httpc_lwt.String "h2-body") c2 (url "/echo")
        in
        Httpc_lwt.close c2;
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
        let c = Httpc_lwt.create () in
        let url = Printf.sprintf "http://127.0.0.1:%d/proxied" port in
        let proto p = [ ("x-forwarded-proto", p) ] in
        let* () = fetch ~headers:(proto "https") c url in
        let* () = fetch ~headers:(proto "http") c url in
        let* () = fetch c url in
        Httpc_lwt.close c;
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
            Httpc_lwt.create ~tls:client_tls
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
          let* r = Httpc_lwt.send c `GET "https://example.test/" in
          (match r with
          | Ok resp -> print "%s: %d" label resp.status
          | Error e ->
              print "%s: %s" label (Mask.port port (C.error_to_string e)));
          Httpc_lwt.close c;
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
  print "== ocaml-tls HTTPS HTTP/1.1";
  let* () =
    with_server ~tls:(server_tls [ "http/1.1" ]) (fun ~port ~server:_ ->
        let c = Httpc_lwt.create ~tls:client_tls () in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/tls1" port) in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/socket" port) in
        Httpc_lwt.close c;
        Lwt.return ())
  in
  print "== ocaml-tls HTTPS HTTP/2";
  let* () =
    with_server
      ~tls:(server_tls [ "h2"; "http/1.1" ])
      (fun ~port ~server:_ ->
        let c = Httpc_lwt.create ~tls:client_tls () in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/tls2" port) in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/socket" port) in
        let* () =
          fetch ~meth:`POST ~body:(Httpc_lwt.String "sec") c
            (Printf.sprintf "https://127.0.0.1:%d/echo" port)
        in
        Httpc_lwt.close c;
        Lwt.return ())
  in
  print "== pipelined HTTP/1.1 synchronous responses";
  let* () =
    with_server (fun ~port ~server:_ ->
        let fd =
          Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0
        in
        let* () =
          Lwt_unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port))
        in
        let reqs =
          "GET /p1 HTTP/1.1\r\nHost: localhost\r\n\r\n"
          ^ "GET /p2 HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
        in
        let* _ = Lwt_unix.write_string fd reqs 0 (String.length reqs) in
        let buf = Buffer.create 256 in
        let tmp = Bytes.create 1024 in
        let rec read_all () =
          let* n = Lwt_unix.read fd tmp 0 (Bytes.length tmp) in
          if n = 0 then Lwt.return (Buffer.contents buf)
          else (
            Buffer.add_subbytes buf tmp 0 n;
            read_all ())
        in
        let* resp = read_all () in
        let* () = Lwt_unix.close fd in
        let has needle =
          let n = String.length needle in
          let rec find i =
            if i + n > String.length resp then false
            else if String.sub resp i n = needle then true
            else find (i + 1)
          in
          find 0
        in
        print "got both pipelined responses: %b" (has "/p1" && has "/p2");
        Lwt.return ())
  in
  print "== graceful drain";
  let started, set_started = Lwt.wait () in
  let* () =
    with_server
      ~on_slow:(fun () -> Lwt.wakeup_later set_started ())
      (fun ~port ~server ->
        let c = Httpc_lwt.create () in
        let req = fetch c (Printf.sprintf "http://127.0.0.1:%d/slow" port) in
        let* () = started in
        let* () = Httpd_lwt.drain ~timeout:2. server in
        let* () = req in
        print "drained: conns=%d" (Httpd_lwt.connections server);
        Httpc_lwt.close c;
        Lwt.return ())
  in
  let rec wait_conns_zero server n =
    if Httpd_lwt.connections server = 0 || n = 0 then Lwt.return ()
    else
      let* () = Lwt_unix.sleep 0.02 in
      wait_conns_zero server (n - 1)
  in
  let connect_raw port =
    let fd = Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
    let* () =
      Lwt_unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port))
    in
    Lwt.return fd
  in
  let read_all_fd fd =
    let buf = Buffer.create 256 and tmp = Bytes.create 1024 in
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
  let contains haystack needle =
    let hn = String.length haystack and nn = String.length needle in
    let rec go i =
      if i + nn > hn then false
      else if String.sub haystack i nn = needle then true
      else go (i + 1)
    in
    go 0
  in
  print "== Expect: 100-continue and 417";
  let* () =
    with_server (fun ~port ~server:_ ->
        let* fd1 = connect_raw port in
        let req1 =
          "POST /echo HTTP/1.1\r\n\
           Host: localhost\r\n\
           Expect: 100-continue\r\n\
           Content-Length: 5\r\n\
           Connection: close\r\n\
           \r\n"
        in
        let* _ = Lwt_unix.write_string fd1 req1 0 (String.length req1) in
        let tmp = Bytes.create 256 in
        let* n = Lwt_unix.read fd1 tmp 0 (Bytes.length tmp) in
        let first = Bytes.sub_string tmp 0 n in
        let* _ = Lwt_unix.write_string fd1 "hello" 0 5 in
        let* rest = read_all_fd fd1 in
        let* () = Lwt_unix.close fd1 in
        print "100-continue: got100=%b got200=%b gotbody=%b"
          (contains first "100 Continue")
          (contains (first ^ rest) "200 OK")
          (contains (first ^ rest) "hello");
        let* fd2 = connect_raw port in
        let req2 =
          "POST /echo HTTP/1.1\r\n\
           Host: localhost\r\n\
           Expect: bogus\r\n\
           Content-Length: 5\r\n\
           Connection: close\r\n\
           \r\n"
        in
        let* _ = Lwt_unix.write_string fd2 req2 0 (String.length req2) in
        let* r2 = read_all_fd fd2 in
        let* () = Lwt_unix.close fd2 in
        print "unsupported expect: got417=%b" (contains r2 "417");
        Lwt.return ())
  in
  print "== header_timeout";
  let* () =
    with_server
      ~config:{ Httpd.Server.default_config with header_timeout = 0.15 }
      (fun ~port ~server ->
        let* fd = connect_raw port in
        let* resp = read_all_fd fd in
        let* () = Lwt_unix.close fd in
        let* () = wait_conns_zero server 100 in
        print "header_timeout closed: empty=%b conns=%d" (resp = "")
          (Httpd_lwt.connections server);
        Lwt.return ())
  in
  print "== idle_timeout";
  let* () =
    with_server ~config:{ Httpd.Server.default_config with idle_timeout = 0.15 }
      (fun ~port ~server ->
        let* fd = connect_raw port in
        let req = "GET /hi HTTP/1.1\r\nHost: localhost\r\n\r\n" in
        let* _ = Lwt_unix.write_string fd req 0 (String.length req) in
        let* resp = read_all_fd fd in
        let* () = Lwt_unix.close fd in
        let* () = wait_conns_zero server 100 in
        print "idle_timeout closed: got200=%b conns=%d" (contains resp "200 OK")
          (Httpd_lwt.connections server);
        Lwt.return ())
  in
  print "== read_timeout";
  let* () =
    with_server ~config:{ Httpd.Server.default_config with read_timeout = 0.15 }
      (fun ~port ~server ->
        let* fd = connect_raw port in
        let req =
          "POST /echo HTTP/1.1\r\n\
           Host: localhost\r\n\
           Content-Length: 10\r\n\
           \r\n\
           hi"
        in
        let* _ = Lwt_unix.write_string fd req 0 (String.length req) in
        let* resp = read_all_fd fd in
        let* () = Lwt_unix.close fd in
        let* () = wait_conns_zero server 100 in
        print "read_timeout: closed=%b conns=%d"
          (resp = "" || contains resp "500")
          (Httpd_lwt.connections server);
        Lwt.return ())
  in
  print "== write_timeout";
  let big_started, set_big_started = Lwt.wait () in
  let* () =
    with_server
      ~config:{ Httpd.Server.default_config with write_timeout = 0.15 }
      ~on_big:(fun () -> Lwt.wakeup_later set_big_started ())
      (fun ~port ~server ->
        let fd =
          Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0
        in
        (try Lwt_unix.setsockopt_int fd Unix.SO_RCVBUF 4096 with _ -> ());
        let* () =
          Lwt_unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port))
        in
        let req =
          "GET /big HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
        in
        let* _ = Lwt_unix.write_string fd req 0 (String.length req) in
        let* () = big_started in
        let* () = wait_conns_zero server 100 in
        let* () = Lwt_unix.close fd in
        print "write_timeout closed: conns=%d" (Httpd_lwt.connections server);
        Lwt.return ())
  in
  print "== max_connections";
  let held, set_held = Lwt.wait () in
  let rel, set_rel = Lwt.wait () in
  let* () =
    with_server
      ~config:
        {
          Httpd.Server.default_config with
          protocols = [ `Http1 ];
          max_connections = 1;
        }
      ~on_hold:(fun () -> Lwt.wakeup_later set_held ())
      ~release_hold:(fun () -> rel)
      (fun ~port ~server ->
        let url p = Printf.sprintf "http://127.0.0.1:%d%s" port p in
        let c1 =
          Httpc_lwt.create
            ~config:{ C.default_config with protocols = [ `Http1 ] }
            ()
        in
        let c2 =
          Httpc_lwt.create
            ~config:{ C.default_config with protocols = [ `Http1 ] }
            ()
        in
        let p1 = fetch c1 (url "/hold") in
        let* () = held in
        print "while held: conns=%d" (Httpd_lwt.connections server);
        let p2 = fetch c2 (url "/excess") in
        let* () = Lwt_unix.sleep 0.1 in
        print "the other waits: %b, conns=%d" (Lwt.is_sleeping p2)
          (Httpd_lwt.connections server);
        Lwt.wakeup_later set_rel ();
        let* () = p1 in
        (* The first connection, now idle, is closed for the other. *)
        let* () = p2 in
        Httpc_lwt.close c1;
        let* () = fetch c2 (url "/after") in
        let* () = fetch c2 (url "/socket") in
        Httpc_lwt.close c2;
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
  let on_response (r : Httpd_lwt.request) (s : Httpd.Server.sent) =
    responses := (r.target, s.status, s.bytes, s.complete) :: !responses
  in
  let* () =
    with_server ~pool ~on_connection ~on_response (fun ~port:p1 ~server:one ->
        with_server ~pool ~on_connection ~on_response
          (fun ~port:p2 ~server:two ->
            let url p path = Printf.sprintf "http://127.0.0.1:%d%s" p path in
            let c = Httpc_lwt.create () in
            let* () = fetch c (url p1 "/one") in
            (* The first server's connection leaves. *)
            let* () = fetch c (url p2 "/two") in
            print "connections: %d and %d, %d in the pool"
              (Httpd_lwt.connections one)
              (Httpd_lwt.connections two)
              (Httpd.Server.Pool.connections pool);
            refusing := true;
            let c' = Httpc_lwt.create () in
            let* r = Httpc_lwt.send c' `GET (url p1 "/no") in
            (match r with
            | Ok _ -> print "not refused"
            | Error _ -> print "refused");
            Httpc_lwt.close c;
            Httpc_lwt.close c';
            Lwt.return ()))
  in
  let* () = Lwt_unix.sleep 0.2 in
  print "addresses known: %b, connections: %d opened, %d closed" !known !opened
    !closed;
  List.iter
    (fun (target, status, bytes, complete) ->
      print "%s: %d, %d bytes, complete: %b" target status bytes complete)
    (List.rev !responses);
  let test_upgrade ~label ?tls scheme =
    print "== %s" label;
    with_server ?tls (fun ~port ~server ->
        let c =
          Httpc_lwt.create ~tls:(if tls = None then C.No_tls else client_tls) ()
        in
        let read_exact u n =
          let buf = Buffer.create n in
          let rec loop () =
            if Buffer.length buf >= n then Lwt.return (Buffer.contents buf)
            else
              let* r = Httpc_lwt.Upgraded.read u in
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
          Httpc_lwt.upgrade c ~protocol:"websocket" `GET
            (Printf.sprintf "%s://127.0.0.1:%d/ws" scheme port)
        in
        let* () =
          match r with
          | Ok (`Upgraded u) ->
              let accept =
                Option.value ~default:"none"
                  (Navette_kit.Headers.get
                     (Httpc_lwt.Upgraded.headers u)
                     "sec-websocket-accept")
              in
              let* first = read_exact u 2 in
              let* _ = Httpc_lwt.Upgraded.write u "hello" in
              let* reply = read_exact u 10 in
              Httpc_lwt.Upgraded.close u;
              let* () = wait_conns_zero server 100 in
              print "accept=%s first=%s reply=%s conns=%d" accept first reply
                (Httpd_lwt.connections server);
              Lwt.return ()
          | Ok (`Response resp) ->
              print "unexpected %d" resp.status;
              Lwt.return ()
          | Error e ->
              print "err: %s" (C.error_to_string e);
              Lwt.return ()
        in
        Httpc_lwt.close c;
        Lwt.return ())
  in
  let* () = test_upgrade ~label:"upgrade ws:// (cleartext)" "ws" in
  let* () =
    test_upgrade ~label:"upgrade wss:// (ocaml-tls)"
      ~tls:(server_tls [ "h2"; "http/1.1" ])
      "wss"
  in
  print "== ocaml-tls TLS 1.3 session resumption on real sockets";
  let cert_checks = ref 0 in
  let counting_auth ?ip ~host certs =
    incr cert_checks;
    authenticator ?ip ~host certs
  in
  let* () =
    let close_handler (r : Httpd_lwt.request) =
      Lwt.return
        (Httpd_lwt.response
           ~headers:[ ("connection", "close") ]
           200 (String r.target))
    in
    let server =
      Httpd_lwt.create ~tls:(server_tls [ "http/1.1" ]) close_handler
    in
    let sock = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Lwt_unix.setsockopt sock Unix.SO_REUSEADDR true;
    let* () =
      Lwt_unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0))
    in
    Lwt_unix.listen sock 16;
    let port =
      match Lwt_unix.getsockname sock with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> assert false
    in
    let rec accept () =
      Lwt.catch
        (fun () ->
          let* fd, _ = Lwt_unix.accept sock in
          Lwt.async (fun () -> Httpd_lwt.serve server fd);
          accept ())
        (fun _ -> Lwt.return ())
    in
    Lwt.async accept;
    let c = Httpc_lwt.create ~tls:(C.Ocaml_tls counting_auth) () in
    let u p = Printf.sprintf "https://127.0.0.1:%d%s" port p in
    let* () = fetch c (u "/r1") in
    let* () = fetch c (u "/r2") in
    let* () = fetch c (u "/r3") in
    let* () = fetch c (u "/r4") in
    print "cert checks: %d" !cert_checks;
    Httpc_lwt.close c;
    Httpd_lwt.close server;
    Lwt.catch (fun () -> Lwt_unix.close sock) (fun _ -> Lwt.return ())
  in
  print "== large (>128 KiB) echo via Body.next_slice (HTTP/1.1 and HTTP/2)";
  let big = String.init 150_000 (fun i -> Char.chr (65 + (i mod 26))) in
  let echo_slice (r : Httpd_lwt.request) =
    let buf = Buffer.create 150_000 in
    let rec loop () =
      let* s = Httpd_lwt.Body.next_slice r.body in
      match s with
      | Ok (Some { buf = b; off; len }) ->
          Buffer.add_string buf (Bigstringaf.substring b ~off ~len);
          loop ()
      | Ok None ->
          Lwt.return (Httpd_lwt.response 200 (String (Buffer.contents buf)))
      | Error _ -> Lwt.return (Httpd_lwt.response 400 Empty)
    in
    loop ()
  in
  let server = Httpd_lwt.create echo_slice in
  let sock = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.setsockopt sock Unix.SO_REUSEADDR true;
  let* () = Lwt_unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
  Lwt_unix.listen sock 16;
  let port =
    match Lwt_unix.getsockname sock with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> assert false
  in
  let rec accept () =
    Lwt.catch
      (fun () ->
        let* fd, _ = Lwt_unix.accept sock in
        Lwt.async (fun () -> Httpd_lwt.serve server fd);
        accept ())
      (fun _ -> Lwt.return ())
  in
  Lwt.async accept;
  let run_echo label protocols =
    let c = Httpc_lwt.create ~config:{ C.default_config with protocols } () in
    let* r =
      Httpc_lwt.with_response c ~body:(String big) `POST
        (Printf.sprintf "http://127.0.0.1:%d/echo" port) (fun resp ->
          ok
            (let* b = Httpc_lwt.Body.to_string resp.body in
             Lwt.return (resp.status, b)))
    in
    (match r with
    | Ok (st, Ok s) ->
        print "%s: %d len=%d match=%b" label st (String.length s) (s = big)
    | Ok (_, Error e) | Error e -> print "%s: %s" label (C.error_to_string e));
    Httpc_lwt.close c;
    Lwt.return ()
  in
  let* () = run_echo "h1" [ `Http1 ] in
  let* () = run_echo "h2c" [ `Http2_cleartext ] in
  Httpd_lwt.close server;
  Lwt.catch (fun () -> Lwt_unix.close sock) (fun _ -> Lwt.return ())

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
    Httpd_lwt.create (fun _ -> Lwt.return (Httpd_lwt.response 200 Empty))
  in
  let s, p = tcp_socket () in
  let sock = Lwt_unix.of_unix_file_descr ~blocking:false s in
  let listening = Httpd_lwt.listen server sock in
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
    if Httpd_lwt.connections server > 0 then idle () else Lwt.return ()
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
  Httpd_lwt.close server;
  let* () = listening in
  Lwt_unix.close sock

(* A UDP socket, on which accept fails with EOPNOTSUPP; then a TCP one
   takes its descriptor. *)
let test_accept_errors () =
  print "== accept fails for a time";
  let errors = ref 0 in
  let server =
    Httpd_lwt.create
      ~on_error:(fun _ _ _ -> incr errors)
      (fun _ -> Lwt.return (Httpd_lwt.response 200 (String "accepted at last")))
  in
  let udp = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_DGRAM 0 in
  let sock = Lwt_unix.of_unix_file_descr udp in
  let listening = Httpd_lwt.listen server sock in
  let* () = Lwt_unix.sleep 0.12 in
  print "reported: %b, without a busy loop: %b" (!errors > 0) (!errors <= 10);
  let s, p = tcp_socket () in
  Unix.dup2 ~cloexec:true s udp;
  (* On Windows, the copy is a blocking socket. *)
  Unix.set_nonblock udp;
  Unix.close s;
  let c = Httpc_lwt.create () in
  let* () = fetch c (Printf.sprintf "http://127.0.0.1:%d/" p) in
  Httpc_lwt.close c;
  Httpd_lwt.close server;
  let* () = listening in
  Lwt_unix.close sock

(* Promises cancelled by something else, in a handler, in a response's
   body and in a request's: they fail the request, not the program. *)
let test_cancelled () =
  print "== a handler or a body waits for a cancelled promise";
  let cancelled () =
    let p, _ = Lwt.task () in
    Lwt.async (fun () ->
        let* () = Lwt.pause () in
        Lwt.cancel p;
        Lwt.return ());
    p
  in
  let errors = ref 0 in
  let server =
    Httpd_lwt.create
      ~on_error:(fun _ _ _ -> incr errors)
      (fun req ->
        match req.target with
        | "/handler" -> cancelled ()
        | "/body" ->
            Lwt.return
              (Httpd_lwt.response 200 (Httpd_lwt.stream ~length:5L cancelled))
        | _ -> Lwt.return (Httpd_lwt.response 200 (String "ok")))
  in
  let s, p = tcp_socket () in
  let sock = Lwt_unix.of_unix_file_descr ~blocking:false s in
  let listening = Httpd_lwt.listen server sock in
  let c = Httpc_lwt.create () in
  let url path = Printf.sprintf "http://127.0.0.1:%d%s" p path in
  let* () = fetch c (url "/handler") in
  let* r =
    Httpc_lwt.with_response c `GET (url "/body") (fun resp ->
        ok (Httpc_lwt.Body.to_string resp.body))
  in
  print "the response failed: %b"
    (match r with Ok (Ok _) -> false | Ok (Error _) | Error _ -> true);
  print "errors: %d" !errors;
  let* r =
    Httpc_lwt.send c
      ~body:(Stream { length = None; next = cancelled; release = ignore })
      `POST (url "/upload")
  in
  (match r with
  | Error { reason = `Body _; _ } -> print "the request's body failed"
  | Error e -> print "err: %s" (C.error_to_string e)
  | Ok resp -> print "%d" resp.status);
  let* () = fetch c (url "/ok") in
  Httpc_lwt.close c;
  Httpd_lwt.close server;
  let* () = listening in
  Lwt_unix.close sock

(* The output ends, and the input goes on; and a promise that something
   else cancelled fails a background task as any error does. *)
let test_runner () =
  let module R = Httpd_lwt.Runner in
  print "== the output ends, the input goes on";
  let ours, theirs =
    Lwt_unix.socketpair ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0
  in
  let s = R.of_fd ours in
  let* () = R.write s [ "hello" ] in
  let* () = R.shutdown_write s in
  let peer = Lwt_io.of_fd ~mode:Lwt_io.input theirs in
  let* read = Lwt_io.read peer in
  print "the peer read %S" read;
  let* _ = Lwt_unix.write_string theirs "bye" 0 3 in
  let buf = Bigstringaf.create 100 in
  let* n = R.read s buf ~off:0 ~len:100 in
  print "it answered %S" (Bigstringaf.substring buf ~off:0 ~len:n);
  let* () = R.shutdown_write s in
  R.close s;
  let* () = R.shutdown_write s in
  let* () = Lwt_unix.close theirs in
  print "== a caller's function waits for a cancelled promise";
  let done_, finish = Lwt.wait () in
  R.spawn () (fun () ->
      R.catch_all
        (fun () ->
          let p, _ = Lwt.task () in
          Lwt.async (fun () ->
              let* () = Lwt.pause () in
              Lwt.cancel p;
              Lwt.return ());
          p)
        (fun e ->
          Lwt.wakeup finish (e = Lwt.Canceled);
          Lwt.return ()));
  let* ok = done_ in
  print "caught: %b" ok;
  Lwt.return ()

(* A handler that waits, and a client that closes its connection. *)
let test_watch_client () =
  print "== a client leaves while the handler waits";
  let started, set_started = Lwt.wait () and told, set_told = Lwt.wait () in
  let server =
    Httpd_lwt.create (fun req ->
        let left, set_left = Lwt.wait () in
        let stop =
          Httpd_lwt.watch_client req (fun _ -> Lwt.wakeup_later set_left ())
        in
        Lwt.wakeup_later set_started ();
        let* () = left in
        stop ();
        Lwt.wakeup_later set_told ();
        Lwt.return (Httpd_lwt.response 200 Empty))
  in
  let s, p = tcp_socket () in
  let sock = Lwt_unix.of_unix_file_descr ~blocking:false s in
  let listening = Httpd_lwt.listen server sock in
  let c = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect c (Unix.ADDR_INET (Unix.inet_addr_loopback, p));
  let request = "GET /poll HTTP/1.1\r\nHost: localhost\r\n\r\n" in
  ignore (Unix.write_substring c request 0 (String.length request) : int);
  let* () = started in
  Unix.close c;
  let* told =
    Lwt.pick
      [
        Lwt.map (fun () -> true) told;
        Lwt.map (fun () -> false) (Lwt_unix.sleep 5.);
      ]
  in
  print "told: %b" told;
  Httpd_lwt.close server;
  let* () = listening in
  Lwt_unix.close sock

let () =
  Lwt_main.run
    (let* () = main () in
     let* () = test_memory () in
     let* () = test_accept_errors () in
     let* () = test_runner () in
     let* () = test_cancelled () in
     test_watch_client ());
  exit 0
