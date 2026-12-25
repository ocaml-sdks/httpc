(* Httpd_async on real sockets against Httpc_async: HTTP/1.1, HTTP/2
   cleartext, streaming, ocaml-tls HTTPS (HTTP/1.1 and HTTP/2), and close
   stopping listen. *)

open Httpc_test_support
module C = Httpc.Client
module Deferred = Async_kernel.Deferred
module Socket = Async_unix.Unix.Socket

(* What [with_response]'s function returned, whatever it is. *)
let ok p = Deferred.map p ~f:Result.ok
let ( let* ) d f = Deferred.bind d ~f
let return = Deferred.return
let print fmt = Printf.printf (fmt ^^ "\n%!")
let proto_str = function `Http1 -> "http1" | `Http2 -> "http2"
let sleep d = Async_kernel.Clock_ns.after (Core.Time_ns.Span.of_sec d)

(* The socket of a request is bound to the port that the client asked for. *)
let own_socket (req : Httpd_async.request) =
  match Httpd_async.socket req with
  | None -> "no socket"
  | Some fd -> (
      match Unix.getsockname (Async_unix.Fd.file_descr_exn fd) with
      | Unix.ADDR_INET (_, port) ->
          let host =
            Option.value ~default:""
              (Navette_kit.Headers.get req.headers "host")
          in
          if String.ends_with ~suffix:(Printf.sprintf ":%d" port) host then
            "its own socket"
          else "another socket"
      | Unix.ADDR_UNIX _ -> "a Unix-domain socket")

let handler ~on_slow ~on_hold ~release_hold ~on_big (req : Httpd_async.request)
    =
  let tag = Printf.sprintf "%s https=%b" (proto_str req.protocol) req.https in
  match req.target with
  | "/slow" ->
      on_slow ();
      let* () = Async_kernel.Clock_ns.after (Core.Time_ns.Span.of_sec 0.05) in
      return (Httpd_async.response 200 (String (tag ^ " slow-ok")))
  | "/hold" ->
      on_hold ();
      let* () = release_hold () in
      return (Httpd_async.response 200 (String (tag ^ " held")))
  | "/big" ->
      on_big ();
      return
        (Httpd_async.response 200 (String (String.make (4 * 1024 * 1024) 'w')))
  | "/socket" ->
      return (Httpd_async.response 200 (String (tag ^ " " ^ own_socket req)))
  | "/echo" -> (
      let* b = Httpd_async.Body.to_string req.body in
      match b with
      | Ok s -> return (Httpd_async.response 200 (String (tag ^ " " ^ s)))
      | Error e ->
          return
            (Httpd_async.response 500 (String (Httpd.Server.error_to_string e)))
      )
  | "/stream" ->
      let pieces = ref [ "one-"; "two-"; "three" ] in
      let next () =
        match !pieces with
        | [] -> return None
        | x :: rest ->
            pieces := rest;
            return (Some x)
      in
      return (Httpd_async.response 200 (Httpd_async.stream next))
  | "/ws" ->
      return
        (Httpd_async.upgrade ~protocol:"websocket"
           ~headers:[ ("Sec-WebSocket-Accept", "async-ok") ]
           (fun u ->
             let* _ = Httpd_async.Upgraded.write u "hi" in
             let rec loop () =
               let* r = Httpd_async.Upgraded.read u in
               match r with
               | Ok (Some s) -> (
                   let* w = Httpd_async.Upgraded.write u ("echo:" ^ s) in
                   match w with Ok () -> loop () | Error _ -> return ())
               | Ok None | Error _ -> return ()
             in
             loop ()))
  | _ when req.meth = `Other "CONNECT" ->
      print "the proxy got: CONNECT %s, %s" req.target
        (Option.value ~default:"no credentials"
           (Navette_kit.Headers.get req.headers "proxy-authorization"));
      return (Httpd_async.response 403 (String "no tunnel"))
  | target -> return (Httpd_async.response 200 (String (tag ^ " " ^ target)))

let fetch ?(meth = `GET) ?(headers = []) ?(body = Httpc_async.Empty) client url
    =
  let* r = Httpc_async.send client ~headers ~body meth url in
  match r with
  | Error e ->
      print "err: %s" (C.error_to_string e);
      return ()
  | Ok resp -> (
      let* b = Httpc_async.Body.to_string resp.body in
      match b with
      | Ok s ->
          print "%d %s" resp.status s;
          return ()
      | Error e ->
          print "body err: %s" (C.error_to_string e);
          return ())

let with_server ?tls ?config ?pool ?on_connection ?on_response
    ?(on_slow = ignore) ?(on_hold = ignore)
    ?(release_hold = fun () -> return ()) ?(on_big = ignore) f =
  let server =
    Httpd_async.create ?tls ?config ?pool ?on_connection ?on_response
      ~on_error:(fun _ _ _ -> ())
      (handler ~on_slow ~on_hold ~release_hold ~on_big)
  in
  let sock =
    Socket.create Socket.Type.tcp |> fun s ->
    Socket.bind_inet s
      (Socket.Address.Inet.create Async_unix.Unix.Inet_addr.localhost ~port:0)
    |> Socket.listen ~backlog:16
  in
  let port = Socket.Address.Inet.port (Socket.getsockname sock) in
  let listening = Httpd_async.listen server sock in
  let* () = f ~port ~server in
  Httpd_async.close server;
  let* () = listening in
  let* () = Async_unix.Fd.close (Socket.fd sock) in
  print "listen stopped";
  return ()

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
        let c1 = Httpc_async.create () in
        let* () = fetch c1 (url "/hello") in
        let* () =
          fetch ~meth:`POST ~body:(Httpc_async.String "payload") c1
            (url "/echo")
        in
        let* () = fetch c1 (url "/stream") in
        Httpc_async.close c1;
        let c2 =
          Httpc_async.create
            ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
            ()
        in
        let* () = fetch c2 (url "/h2c") in
        let* () =
          fetch ~meth:`POST ~body:(Httpc_async.String "h2-body") c2
            (url "/echo")
        in
        Httpc_async.close c2;
        return ())
  in
  print "== behind a proxy that runs TLS: tls_proxy";
  let* () =
    with_server
      ~config:
        {
          Httpd.Server.default_config with
          tls_proxy = Proto_header "x-forwarded-proto";
        } (fun ~port ~server:_ ->
        let c = Httpc_async.create () in
        let url = Printf.sprintf "http://127.0.0.1:%d/proxied" port in
        let proto p = [ ("x-forwarded-proto", p) ] in
        let* () = fetch ~headers:(proto "https") c url in
        let* () = fetch ~headers:(proto "http") c url in
        let* () = fetch c url in
        Httpc_async.close c;
        return ())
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
            Httpc_async.create ~tls:client_tls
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
          let* r = Httpc_async.send c `GET "https://example.test/" in
          (match r with
          | Ok resp -> print "%s: %d" label resp.status
          | Error e ->
              print "%s: %s" label (Mask.port port (C.error_to_string e)));
          Httpc_async.close c;
          return ()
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
        let c = Httpc_async.create ~tls:client_tls () in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/tls1" port) in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/socket" port) in
        Httpc_async.close c;
        return ())
  in
  print "== ocaml-tls HTTPS HTTP/2";
  let* () =
    with_server
      ~tls:(server_tls [ "h2"; "http/1.1" ])
      (fun ~port ~server:_ ->
        let c = Httpc_async.create ~tls:client_tls () in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/tls2" port) in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/socket" port) in
        let* () =
          fetch ~meth:`POST ~body:(Httpc_async.String "sec") c
            (Printf.sprintf "https://127.0.0.1:%d/echo" port)
        in
        Httpc_async.close c;
        return ())
  in
  let rec wait_conns_zero server n =
    if Httpd_async.connections server = 0 || n = 0 then return ()
    else
      let* () = Async_kernel.Clock_ns.after (Core.Time_ns.Span.of_sec 0.02) in
      wait_conns_zero server (n - 1)
  in
  let connect_raw port =
    let s = Socket.create Socket.Type.tcp in
    Socket.connect s
      (Socket.Address.Inet.create Async_unix.Unix.Inet_addr.localhost ~port)
  in
  let write_all fd s =
    let rec go off =
      if off >= String.length s then return ()
      else
        match
          Async_unix.Fd.with_file_descr ~nonblocking:true fd (fun ufd ->
              Unix.single_write_substring ufd s off (String.length s - off))
        with
        | `Ok n -> go (off + n)
        | `Error (Unix.Unix_error ((EAGAIN | EWOULDBLOCK | EINTR), _, _)) -> (
            let* r = Async_unix.Fd.ready_to fd `Write in
            match r with `Ready -> go off | _ -> return ())
        | _ -> return ()
    in
    go 0
  in
  let read_once fd =
    let buf = Bytes.create 256 in
    let rec go () =
      match
        Async_unix.Fd.with_file_descr ~nonblocking:true fd (fun ufd ->
            Unix.read ufd buf 0 (Bytes.length buf))
      with
      | `Ok n -> return (Bytes.sub_string buf 0 n)
      | `Error (Unix.Unix_error ((EAGAIN | EWOULDBLOCK | EINTR), _, _)) -> (
          let* r = Async_unix.Fd.ready_to fd `Read in
          match r with `Ready -> go () | _ -> return "")
      | _ -> return ""
    in
    go ()
  in
  let read_all_fd fd =
    let out = Buffer.create 256 in
    let rec go () =
      let* s = read_once fd in
      if s = "" then return (Buffer.contents out)
      else (
        Buffer.add_string out s;
        go ())
    in
    go ()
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
  print "== graceful drain";
  let started = Async_kernel.Ivar.create () in
  let* () =
    with_server
      ~on_slow:(fun () -> Async_kernel.Ivar.fill_if_empty started ())
      (fun ~port ~server ->
        let c = Httpc_async.create () in
        let req = fetch c (Printf.sprintf "http://127.0.0.1:%d/slow" port) in
        let* () = Async_kernel.Ivar.read started in
        let* () = Httpd_async.drain ~timeout:2. server in
        let* () = req in
        print "drained: conns=%d" (Httpd_async.connections server);
        Httpc_async.close c;
        return ())
  in
  print "== Expect: 100-continue and 417";
  let* () =
    with_server (fun ~port ~server:_ ->
        let* s1 = connect_raw port in
        let fd1 = Socket.fd s1 in
        let* () =
          write_all fd1
            "POST /echo HTTP/1.1\r\n\
             Host: localhost\r\n\
             Expect: 100-continue\r\n\
             Content-Length: 5\r\n\
             Connection: close\r\n\
             \r\n"
        in
        let* first = read_once fd1 in
        let* () = write_all fd1 "hello" in
        let* rest = read_all_fd fd1 in
        let* () = Async_unix.Fd.close fd1 in
        print "100-continue: got100=%b got200=%b gotbody=%b"
          (contains first "100 Continue")
          (contains (first ^ rest) "200 OK")
          (contains (first ^ rest) "hello");
        let* s2 = connect_raw port in
        let fd2 = Socket.fd s2 in
        let* () =
          write_all fd2
            "POST /echo HTTP/1.1\r\n\
             Host: localhost\r\n\
             Expect: bogus\r\n\
             Content-Length: 5\r\n\
             Connection: close\r\n\
             \r\n"
        in
        let* r2 = read_all_fd fd2 in
        let* () = Async_unix.Fd.close fd2 in
        print "unsupported expect: got417=%b" (contains r2 "417");
        return ())
  in
  print "== header_timeout";
  let* () =
    with_server
      ~config:{ Httpd.Server.default_config with header_timeout = 0.15 }
      (fun ~port ~server ->
        let* s = connect_raw port in
        let fd = Socket.fd s in
        let* resp = read_all_fd fd in
        let* () = Async_unix.Fd.close fd in
        let* () = wait_conns_zero server 100 in
        print "header_timeout closed: empty=%b conns=%d" (resp = "")
          (Httpd_async.connections server);
        return ())
  in
  print "== idle_timeout";
  let* () =
    with_server ~config:{ Httpd.Server.default_config with idle_timeout = 0.15 }
      (fun ~port ~server ->
        let* s = connect_raw port in
        let fd = Socket.fd s in
        let* () = write_all fd "GET /hi HTTP/1.1\r\nHost: localhost\r\n\r\n" in
        let* resp = read_all_fd fd in
        let* () = Async_unix.Fd.close fd in
        let* () = wait_conns_zero server 100 in
        print "idle_timeout closed: got200=%b conns=%d" (contains resp "200 OK")
          (Httpd_async.connections server);
        return ())
  in
  print "== read_timeout";
  let* () =
    with_server ~config:{ Httpd.Server.default_config with read_timeout = 0.15 }
      (fun ~port ~server ->
        let* s = connect_raw port in
        let fd = Socket.fd s in
        let* () =
          write_all fd
            "POST /echo HTTP/1.1\r\n\
             Host: localhost\r\n\
             Content-Length: 10\r\n\
             \r\n\
             hi"
        in
        let* resp = read_all_fd fd in
        let* () = Async_unix.Fd.close fd in
        let* () = wait_conns_zero server 100 in
        print "read_timeout: closed=%b conns=%d"
          (resp = "" || contains resp "500")
          (Httpd_async.connections server);
        return ())
  in
  print "== write_timeout";
  let big_started = Async_kernel.Ivar.create () in
  let* () =
    with_server
      ~config:{ Httpd.Server.default_config with write_timeout = 0.15 }
      ~on_big:(fun () -> Async_kernel.Ivar.fill_if_empty big_started ())
      (fun ~port ~server ->
        let s = Socket.create Socket.Type.tcp in
        ignore
          (Async_unix.Fd.with_file_descr (Socket.fd s) (fun ufd ->
               try Unix.setsockopt_int ufd Unix.SO_RCVBUF 4096 with _ -> ()));
        let* s =
          Socket.connect s
            (Socket.Address.Inet.create Async_unix.Unix.Inet_addr.localhost
               ~port)
        in
        let fd = Socket.fd s in
        let* () =
          write_all fd
            "GET /big HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
        in
        let* () = Async_kernel.Ivar.read big_started in
        let* () = wait_conns_zero server 100 in
        let* () = Async_unix.Fd.close fd in
        print "write_timeout closed: conns=%d" (Httpd_async.connections server);
        return ())
  in
  print "== max_connections";
  let held = Async_kernel.Ivar.create () in
  let rel = Async_kernel.Ivar.create () in
  let* () =
    with_server
      ~config:
        {
          Httpd.Server.default_config with
          protocols = [ `Http1 ];
          max_connections = 1;
        }
      ~on_hold:(fun () -> Async_kernel.Ivar.fill_if_empty held ())
      ~release_hold:(fun () -> Async_kernel.Ivar.read rel)
      (fun ~port ~server ->
        let url p = Printf.sprintf "http://127.0.0.1:%d%s" port p in
        let c1 =
          Httpc_async.create
            ~config:{ C.default_config with protocols = [ `Http1 ] }
            ()
        in
        let c2 =
          Httpc_async.create
            ~config:{ C.default_config with protocols = [ `Http1 ] }
            ()
        in
        let p1 = fetch c1 (url "/hold") in
        let* () = Async_kernel.Ivar.read held in
        print "while held: conns=%d" (Httpd_async.connections server);
        let p2 = fetch c2 (url "/excess") in
        let* () = sleep 0.1 in
        print "the other waits: %b, conns=%d"
          (not (Deferred.is_determined p2))
          (Httpd_async.connections server);
        Async_kernel.Ivar.fill_if_empty rel ();
        let* () = p1 in
        (* The first connection, now idle, is closed for the other. *)
        let* () = p2 in
        Httpc_async.close c1;
        let* () = fetch c2 (url "/after") in
        let* () = fetch c2 (url "/socket") in
        Httpc_async.close c2;
        return ())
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
  let on_response (r : Httpd_async.request) (s : Httpd.Server.sent) =
    responses := (r.target, s.status, s.bytes, s.complete) :: !responses
  in
  let* () =
    with_server ~pool ~on_connection ~on_response (fun ~port:p1 ~server:one ->
        with_server ~pool ~on_connection ~on_response
          (fun ~port:p2 ~server:two ->
            let url p path = Printf.sprintf "http://127.0.0.1:%d%s" p path in
            let c = Httpc_async.create () in
            let* () = fetch c (url p1 "/one") in
            (* The first server's connection leaves. *)
            let* () = fetch c (url p2 "/two") in
            print "connections: %d and %d, %d in the pool"
              (Httpd_async.connections one)
              (Httpd_async.connections two)
              (Httpd.Server.Pool.connections pool);
            refusing := true;
            let c' = Httpc_async.create () in
            let* r = Httpc_async.send c' `GET (url p1 "/no") in
            (match r with
            | Ok _ -> print "not refused"
            | Error _ -> print "refused");
            Httpc_async.close c;
            Httpc_async.close c';
            return ()))
  in
  let* () = sleep 0.2 in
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
          Httpc_async.create
            ~tls:(if tls = None then C.No_tls else client_tls)
            ()
        in
        let read_exact u n =
          let buf = Buffer.create n in
          let rec loop () =
            if Buffer.length buf >= n then return (Buffer.contents buf)
            else
              let* r = Httpc_async.Upgraded.read u in
              match r with
              | Ok (Some s) ->
                  Buffer.add_string buf s;
                  loop ()
              | Ok None -> return (Buffer.contents buf)
              | Error e -> failwith (C.error_to_string e)
          in
          loop ()
        in
        let* r =
          Httpc_async.upgrade c ~protocol:"websocket" `GET
            (Printf.sprintf "%s://127.0.0.1:%d/ws" scheme port)
        in
        let* () =
          match r with
          | Ok (`Upgraded u) ->
              let accept =
                Option.value ~default:"none"
                  (Navette_kit.Headers.get
                     (Httpc_async.Upgraded.headers u)
                     "sec-websocket-accept")
              in
              let* first = read_exact u 2 in
              let* _ = Httpc_async.Upgraded.write u "hello" in
              let* reply = read_exact u 10 in
              Httpc_async.Upgraded.close u;
              let* () = wait_conns_zero server 100 in
              print "accept=%s first=%s reply=%s conns=%d" accept first reply
                (Httpd_async.connections server);
              return ()
          | Ok (`Response resp) ->
              print "unexpected %d" resp.status;
              return ()
          | Error e ->
              print "err: %s" (C.error_to_string e);
              return ()
        in
        Httpc_async.close c;
        return ())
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
    let close_handler (r : Httpd_async.request) =
      return
        (Httpd_async.response
           ~headers:[ ("connection", "close") ]
           200 (String r.target))
    in
    let server =
      Httpd_async.create ~tls:(server_tls [ "http/1.1" ]) close_handler
    in
    let sock =
      Socket.create Socket.Type.tcp |> fun s ->
      Socket.bind_inet s
        (Socket.Address.Inet.create Async_unix.Unix.Inet_addr.localhost ~port:0)
      |> Socket.listen ~backlog:16
    in
    let port = Socket.Address.Inet.port (Socket.getsockname sock) in
    let listening = Httpd_async.listen server sock in
    let c = Httpc_async.create ~tls:(C.Ocaml_tls counting_auth) () in
    let u p = Printf.sprintf "https://127.0.0.1:%d%s" port p in
    let* () = fetch c (u "/r1") in
    let* () = fetch c (u "/r2") in
    let* () = fetch c (u "/r3") in
    let* () = fetch c (u "/r4") in
    print "cert checks: %d" !cert_checks;
    Httpc_async.close c;
    Httpd_async.close server;
    let* () = listening in
    Async_unix.Fd.close (Socket.fd sock)
  in
  print "== large (>128 KiB) echo via Body.next_slice (HTTP/1.1 and HTTP/2)";
  let big = String.init 150_000 (fun i -> Char.chr (65 + (i mod 26))) in
  let echo_slice (r : Httpd_async.request) =
    let buf = Buffer.create 150_000 in
    let rec loop () =
      let* s = Httpd_async.Body.next_slice r.body in
      match s with
      | Ok (Some { buf = b; off; len }) ->
          Buffer.add_string buf (Bigstringaf.substring b ~off ~len);
          loop ()
      | Ok None ->
          return (Httpd_async.response 200 (String (Buffer.contents buf)))
      | Error _ -> return (Httpd_async.response 400 Empty)
    in
    loop ()
  in
  let server = Httpd_async.create echo_slice in
  let sock =
    Socket.create Socket.Type.tcp |> fun s ->
    Socket.bind_inet s
      (Socket.Address.Inet.create Async_unix.Unix.Inet_addr.localhost ~port:0)
    |> Socket.listen ~backlog:16
  in
  let port = Socket.Address.Inet.port (Socket.getsockname sock) in
  let listening = Httpd_async.listen server sock in
  let run_echo label protocols =
    let c = Httpc_async.create ~config:{ C.default_config with protocols } () in
    let* r =
      Httpc_async.with_response c ~body:(String big) `POST
        (Printf.sprintf "http://127.0.0.1:%d/echo" port) (fun resp ->
          ok
            (let* b = Httpc_async.Body.to_string resp.body in
             return (resp.status, b)))
    in
    (match r with
    | Ok (st, Ok s) ->
        print "%s: %d len=%d match=%b" label st (String.length s) (s = big)
    | Ok (_, Error e) | Error e -> print "%s: %s" label (C.error_to_string e));
    Httpc_async.close c;
    return ()
  in
  let* () = run_echo "h1" [ `Http1 ] in
  let* () = run_echo "h2c" [ `Http2_cleartext ] in
  Httpd_async.close server;
  let* () = listening in
  Async_unix.Fd.close (Socket.fd sock)

(* A listening TCP socket, and its port. *)
let tcp_socket () =
  let s = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen s 16;
  Unix.set_nonblock s;
  match Unix.getsockname s with
  | Unix.ADDR_INET (_, p) -> (s, p)
  | _ -> assert false

let passive fd =
  Socket.of_fd
    (Async_unix.Fd.create (Socket `Passive) fd (Core.Info.of_string "test"))
    Socket.Type.tcp

(* What the accept loop keeps of each connection, once it has closed. *)
let test_memory () =
  print "== memory after many connections";
  let server =
    Httpd_async.create (fun _ -> return (Httpd_async.response 200 Empty))
  in
  let s, p = tcp_socket () in
  let sock = passive s in
  let listening = Httpd_async.listen server sock in
  (* One after the other, each until the server closes it. *)
  let connections n =
    Async_unix.In_thread.run (fun () ->
        for _ = 1 to n do
          let c = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
          Unix.connect c (Unix.ADDR_INET (Unix.inet_addr_loopback, p));
          Unix.shutdown c Unix.SHUTDOWN_SEND;
          ignore (Unix.read c (Bytes.create 1) 0 1 : int);
          Unix.close c
        done)
  in
  let live () =
    let rec idle () =
      let* () = sleep 0.02 in
      if Httpd_async.connections server > 0 then idle () else return ()
    in
    let* () = idle () in
    Gc.compact ();
    return ((Gc.stat ()).live_words * (Sys.word_size / 8))
  in
  let* () = connections 200 in
  let* before = live () in
  let* () = connections 1000 in
  let* after = live () in
  let each = (after - before) / 1000 in
  if each < 100 then print "nothing kept" else print "%d bytes each" each;
  Httpd_async.close server;
  let* () = listening in
  Async_unix.Fd.close (Socket.fd sock)

(* A UDP socket, on which accept fails with EOPNOTSUPP; then a TCP one
   takes its descriptor. *)
let test_accept_errors () =
  print "== accept fails for a time";
  let errors = ref 0 in
  let server =
    Httpd_async.create
      ~on_error:(fun _ _ _ -> incr errors)
      (fun _ -> return (Httpd_async.response 200 (String "accepted at last")))
  in
  let udp = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_DGRAM 0 in
  let sock = passive udp in
  let listening = Httpd_async.listen server sock in
  let* () = sleep 0.12 in
  print "reported: %b, without a busy loop: %b" (!errors > 0) (!errors <= 10);
  let s, p = tcp_socket () in
  Unix.dup2 ~cloexec:true s udp;
  (* On Windows, the copy is a blocking socket. *)
  Unix.set_nonblock udp;
  Unix.close s;
  let c = Httpc_async.create () in
  let* () = fetch c (Printf.sprintf "http://127.0.0.1:%d/" p) in
  Httpc_async.close c;
  Httpd_async.close server;
  let* () = listening in
  Async_unix.Fd.close (Socket.fd sock)

let test_shutdown_write () =
  let module R = Httpd_async.Runner in
  print "== the output ends, the input goes on";
  let ours, theirs =
    Unix.socketpair ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0
  in
  let s =
    R.of_fd
      (Async_unix.Fd.create (Socket `Active) ours (Core.Info.of_string "test"))
  in
  let* () = R.write s [ "hello" ] in
  let* () = R.shutdown_write s in
  print "the peer read %S"
    (In_channel.input_all (Unix.in_channel_of_descr theirs));
  ignore (Unix.write_substring theirs "bye" 0 3 : int);
  let buf = Bigstringaf.create 100 in
  let* n = R.read s buf ~off:0 ~len:100 in
  print "it answered %S" (Bigstringaf.substring buf ~off:0 ~len:n);
  let* () = R.shutdown_write s in
  R.close s;
  let* () = R.shutdown_write s in
  Unix.close theirs;
  return ()

(* A handler that waits, and a client that closes its connection. *)
let test_watch_client () =
  print "== a client leaves while the handler waits";
  let started = Async_kernel.Ivar.create ()
  and told = Async_kernel.Ivar.create () in
  let server =
    Httpd_async.create (fun req ->
        let left = Async_kernel.Ivar.create () in
        let stop =
          Httpd_async.watch_client req (fun _ ->
              Async_kernel.Ivar.fill_if_empty left ())
        in
        Async_kernel.Ivar.fill_if_empty started ();
        let* () = Async_kernel.Ivar.read left in
        stop ();
        Async_kernel.Ivar.fill_if_empty told ();
        return (Httpd_async.response 200 Empty))
  in
  let s, p = tcp_socket () in
  let sock = passive s in
  let listening = Httpd_async.listen server sock in
  let c = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect c (Unix.ADDR_INET (Unix.inet_addr_loopback, p));
  let request = "GET /poll HTTP/1.1\r\nHost: localhost\r\n\r\n" in
  ignore (Unix.write_substring c request 0 (String.length request) : int);
  let* () = Async_kernel.Ivar.read started in
  Unix.close c;
  let* told =
    Deferred.any
      [
        Deferred.map (Async_kernel.Ivar.read told) ~f:(fun () -> true);
        Deferred.map (sleep 5.) ~f:(fun () -> false);
      ]
  in
  print "told: %b" told;
  Httpd_async.close server;
  let* () = listening in
  Async_unix.Fd.close (Socket.fd sock)

let () =
  Deferred.upon
    (let* () = main () in
     let* () = test_memory () in
     let* () = test_accept_errors () in
     let* () = test_shutdown_write () in
     test_watch_client ())
    (fun () -> Async_unix.Shutdown.shutdown 0);
  Core.never_returns (Async_unix.Scheduler.go ())
