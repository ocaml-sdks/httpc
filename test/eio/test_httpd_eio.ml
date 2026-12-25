(* Httpd_eio on real sockets against Httpc_eio: HTTP/1.1, HTTP/2 cleartext,
   streaming, ocaml-tls HTTPS (HTTP/1.1 and HTTP/2), and close stopping
   listen. *)

open Httpc_test_support
module C = Httpc.Client

(* What [with_response]'s function returned, whatever it is. *)
let ok v = Ok v
let print fmt = Printf.printf (fmt ^^ "\n%!")
let proto_str = function `Http1 -> "http1" | `Http2 -> "http2"

(* The socket of a request is bound to the port that the client asked for. *)
let own_socket (req : Httpd_eio.request) =
  match Httpd_eio.socket req with
  | None -> "no socket"
  | Some fd -> (
      match Eio_unix.Fd.use_exn "getsockname" fd Unix.getsockname with
      | Unix.ADDR_INET (_, port) ->
          let host =
            Option.value ~default:""
              (Navette_kit.Headers.get req.headers "host")
          in
          if String.ends_with ~suffix:(Printf.sprintf ":%d" port) host then
            "its own socket"
          else "another socket"
      | Unix.ADDR_UNIX _ -> "a Unix-domain socket")

let handler ~clock ~on_slow ~on_hold ~release_hold ~on_big
    (req : Httpd_eio.request) =
  let tag = Printf.sprintf "%s https=%b" (proto_str req.protocol) req.https in
  match req.target with
  | "/slow" ->
      on_slow ();
      Eio.Time.sleep clock 0.05;
      Httpd_eio.response 200 (String (tag ^ " slow-ok"))
  | "/hold" ->
      on_hold ();
      release_hold ();
      Httpd_eio.response 200 (String (tag ^ " held"))
  | "/big" ->
      on_big ();
      Httpd_eio.response 200 (String (String.make (4 * 1024 * 1024) 'w'))
  | "/socket" -> Httpd_eio.response 200 (String (tag ^ " " ^ own_socket req))
  | "/echo" -> (
      match Httpd_eio.Body.to_string req.body with
      | Ok b -> Httpd_eio.response 200 (String (tag ^ " " ^ b))
      | Error e ->
          Httpd_eio.response 500 (String (Httpd.Server.error_to_string e)))
  | "/stream" ->
      let pieces = ref [ "one-"; "two-"; "three" ] in
      let next () =
        match !pieces with
        | [] -> None
        | x :: rest ->
            pieces := rest;
            Some x
      in
      Httpd_eio.response 200 (Httpd_eio.stream next)
  | "/ws" ->
      Httpd_eio.upgrade ~protocol:"websocket"
        ~headers:[ ("Sec-WebSocket-Accept", "eio-ok") ]
        (fun u ->
          let rec loop () =
            match Httpd_eio.Upgraded.read u with
            | Ok (Some s) -> (
                match Httpd_eio.Upgraded.write u ("echo:" ^ s) with
                | Ok () -> loop ()
                | Error _ -> ())
            | Ok None | Error _ -> ()
          in
          ignore (Httpd_eio.Upgraded.write u "hi" : _ result);
          loop ())
  | _ when req.meth = `Other "CONNECT" ->
      print "the proxy got: CONNECT %s, %s" req.target
        (Option.value ~default:"no credentials"
           (Navette_kit.Headers.get req.headers "proxy-authorization"));
      Httpd_eio.response 403 (String "no tunnel")
  | target -> Httpd_eio.response 200 (String (tag ^ " " ^ target))

let fetch ?(meth = `GET) ?(headers = []) ?(body = Httpc_eio.Empty) client url =
  match Httpc_eio.send client ~headers ~body meth url with
  | Error e -> print "err: %s" (C.error_to_string e)
  | Ok resp -> (
      match Httpc_eio.Body.to_string resp.body with
      | Ok b -> print "%d %s" resp.status b
      | Error e -> print "body err: %s" (C.error_to_string e))

let with_server ~net ~clock ?tls ?config ?pool ?on_connection ?on_response
    ?(on_slow = ignore) ?(on_hold = ignore) ?(release_hold = ignore)
    ?(on_big = ignore) f =
  Eio.Switch.run @@ fun sw ->
  let server =
    Httpd_eio.create ?tls ?config ?pool ?on_connection ?on_response
      ~on_error:(fun _ _ _ -> ())
      ~sw ~clock
      (handler ~clock ~on_slow ~on_hold ~release_hold ~on_big)
  in
  let sock =
    Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr sock with
    | `Tcp (_, p) -> p
    | _ -> assert false
  in
  let listen_done, set_done = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Httpd_eio.listen server sock;
      Eio.Promise.resolve set_done ());
  f ~sw ~port ~server;
  Httpd_eio.close server;
  Eio.Promise.await listen_done;
  print "listen stopped"

let server_tls alpn =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:alpn ())

let () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let authenticator =
    X509.Authenticator.chain_of_trust
      ~time:(fun () -> Some (Ptime_clock.now ()))
      [ Certs.ca ]
  in
  let client_tls = C.Ocaml_tls authenticator in
  print "== cleartext HTTP/1.1, POST, stream, and h2c";
  with_server ~net ~clock (fun ~sw ~port ~server:_ ->
      let url p = Printf.sprintf "http://127.0.0.1:%d%s" port p in
      let c1 = Httpc_eio.create ~sw ~net ~clock () in
      fetch c1 (url "/hello");
      fetch ~meth:`POST ~body:(Httpc_eio.String "payload") c1 (url "/echo");
      fetch c1 (url "/stream");
      Httpc_eio.close c1;
      let c2 =
        Httpc_eio.create
          ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
          ~sw ~net ~clock ()
      in
      fetch c2 (url "/h2c");
      fetch ~meth:`POST ~body:(Httpc_eio.String "h2-body") c2 (url "/echo");
      Httpc_eio.close c2);
  print "== behind a proxy that runs TLS: tls_proxy";
  with_server ~net ~clock
    ~config:
      {
        Httpd.Server.default_config with
        tls_proxy = Proto_header "x-forwarded-proto";
      } (fun ~sw ~port ~server:_ ->
      let c = Httpc_eio.create ~sw ~net ~clock () in
      let url = Printf.sprintf "http://127.0.0.1:%d/proxied" port in
      let proto p = [ ("x-forwarded-proto", p) ] in
      fetch ~headers:(proto "https") c url;
      fetch ~headers:(proto "http") c url;
      fetch c url;
      Httpc_eio.close c);
  (* The server is the proxy: it refuses the tunnel, once it has printed the
     credentials. 192.0.2.1 is of TEST-NET-1: refused before any
     connection. *)
  print "== the password of a proxy: cleartext_proxy_password";
  with_server ~net ~clock (fun ~sw ~port ~server:_ ->
      let through ?(host = Printf.sprintf "127.0.0.1:%d" port) label cleartext
          cleartext_proxy_password =
        let c =
          Httpc_eio.create ~tls:client_tls
            ~config:
              {
                C.default_config with
                proxy =
                  Proxy { url = "http://user:pass@" ^ host; no_proxy = "" };
                cleartext;
                cleartext_proxy_password;
              }
            ~sw ~net ~clock ()
        in
        (match Httpc_eio.send c `GET "https://example.test/" with
        | Ok resp -> print "%s: %d" label resp.status
        | Error e -> print "%s: %s" label (Mask.port port (C.error_to_string e)));
        Httpc_eio.close c
      in
      through "local proxy, by default" C.Cleartext_local false;
      through "local proxy, No_cleartext" C.No_cleartext false;
      through "local proxy, No_cleartext, allowed" C.No_cleartext true;
      through ~host:"192.0.2.1:9" "another proxy, by default" C.Cleartext_local
        false);
  print "== ocaml-tls HTTPS HTTP/1.1";
  with_server ~net ~clock ~tls:(server_tls [ "http/1.1" ])
    (fun ~sw ~port ~server:_ ->
      let c = Httpc_eio.create ~tls:client_tls ~sw ~net ~clock () in
      fetch c (Printf.sprintf "https://127.0.0.1:%d/tls1" port);
      fetch c (Printf.sprintf "https://127.0.0.1:%d/socket" port);
      Httpc_eio.close c);
  print "== ocaml-tls HTTPS HTTP/2";
  with_server ~net ~clock
    ~tls:(server_tls [ "h2"; "http/1.1" ])
    (fun ~sw ~port ~server:_ ->
      let c = Httpc_eio.create ~tls:client_tls ~sw ~net ~clock () in
      fetch c (Printf.sprintf "https://127.0.0.1:%d/tls2" port);
      fetch c (Printf.sprintf "https://127.0.0.1:%d/socket" port);
      fetch ~meth:`POST ~body:(Httpc_eio.String "sec") c
        (Printf.sprintf "https://127.0.0.1:%d/echo" port);
      Httpc_eio.close c);
  print "== graceful drain";
  let started, set_started = Eio.Promise.create () in
  with_server ~net ~clock
    ~on_slow:(fun () -> Eio.Promise.resolve set_started ())
    (fun ~sw ~port ~server ->
      let c = Httpc_eio.create ~sw ~net ~clock () in
      let done_, set_done = Eio.Promise.create () in
      Eio.Fiber.fork ~sw (fun () ->
          fetch c (Printf.sprintf "http://127.0.0.1:%d/slow" port);
          Eio.Promise.resolve set_done ());
      Eio.Promise.await started;
      Httpd_eio.drain ~timeout:2. server;
      Eio.Promise.await done_;
      print "drained: conns=%d" (Httpd_eio.connections server);
      Httpc_eio.close c);
  let wait_conns_zero ~clock server =
    let rec loop n =
      if Httpd_eio.connections server = 0 || n = 0 then ()
      else (
        Eio.Time.sleep clock 0.02;
        loop (n - 1))
    in
    loop 100
  in
  let read_all_flow flow =
    let buf = Buffer.create 256 and tmp = Cstruct.create 1024 in
    let rec loop () =
      match Eio.Flow.single_read flow tmp with
      | n ->
          Buffer.add_string buf (Cstruct.to_string tmp ~len:n);
          loop ()
      | exception End_of_file -> Buffer.contents buf
      | exception Eio.Io _ -> Buffer.contents buf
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
  with_server ~net ~clock (fun ~sw ~port ~server:_ ->
      let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
      let f1 = Eio.Net.connect ~sw net addr in
      Eio.Flow.copy_string
        "POST /echo HTTP/1.1\r\n\
         Host: localhost\r\n\
         Expect: 100-continue\r\n\
         Content-Length: 5\r\n\
         Connection: close\r\n\
         \r\n"
        f1;
      let tmp = Cstruct.create 256 in
      let n = Eio.Flow.single_read f1 tmp in
      let first = Cstruct.to_string tmp ~len:n in
      Eio.Flow.copy_string "hello" f1;
      let rest = read_all_flow f1 in
      print "100-continue: got100=%b got200=%b gotbody=%b"
        (contains first "100 Continue")
        (contains (first ^ rest) "200 OK")
        (contains (first ^ rest) "hello");
      let f2 = Eio.Net.connect ~sw net addr in
      Eio.Flow.copy_string
        "POST /echo HTTP/1.1\r\n\
         Host: localhost\r\n\
         Expect: bogus\r\n\
         Content-Length: 5\r\n\
         Connection: close\r\n\
         \r\n"
        f2;
      let r2 = read_all_flow f2 in
      print "unsupported expect: got417=%b" (contains r2 "417"));
  print "== header_timeout";
  with_server ~net ~clock
    ~config:{ Httpd.Server.default_config with header_timeout = 0.15 }
    (fun ~sw ~port ~server ->
      let f =
        Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
      in
      let resp = read_all_flow f in
      wait_conns_zero ~clock server;
      print "header_timeout closed: empty=%b conns=%d" (resp = "")
        (Httpd_eio.connections server));
  print "== idle_timeout";
  with_server ~net ~clock
    ~config:{ Httpd.Server.default_config with idle_timeout = 0.15 }
    (fun ~sw ~port ~server ->
      let f =
        Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
      in
      Eio.Flow.copy_string "GET /hi HTTP/1.1\r\nHost: localhost\r\n\r\n" f;
      let resp = read_all_flow f in
      wait_conns_zero ~clock server;
      print "idle_timeout closed: got200=%b conns=%d" (contains resp "200 OK")
        (Httpd_eio.connections server));
  print "== read_timeout";
  with_server ~net ~clock
    ~config:{ Httpd.Server.default_config with read_timeout = 0.15 }
    (fun ~sw ~port ~server ->
      let f =
        Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
      in
      Eio.Flow.copy_string
        "POST /echo HTTP/1.1\r\nHost: localhost\r\nContent-Length: 10\r\n\r\nhi"
        f;
      let resp = read_all_flow f in
      wait_conns_zero ~clock server;
      print "read_timeout: closed=%b conns=%d"
        (resp = "" || contains resp "500")
        (Httpd_eio.connections server));
  print "== write_timeout";
  let big_started, set_big_started = Eio.Promise.create () in
  with_server ~net ~clock
    ~config:{ Httpd.Server.default_config with write_timeout = 0.15 }
    ~on_big:(fun () -> Eio.Promise.resolve set_big_started ())
    (fun ~sw ~port ~server ->
      let f =
        Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
      in
      (match Eio_unix.Resource.fd_opt f with
      | Some fd ->
          Eio_unix.Fd.use_exn "rcvbuf" fd (fun ufd ->
              try Unix.setsockopt_int ufd Unix.SO_RCVBUF 4096 with _ -> ())
      | None -> ());
      Eio.Flow.copy_string
        "GET /big HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" f;
      Eio.Promise.await big_started;
      wait_conns_zero ~clock server;
      print "write_timeout closed: conns=%d" (Httpd_eio.connections server));
  print "== max_connections";
  let held, set_held = Eio.Promise.create () in
  let rel, set_rel = Eio.Promise.create () in
  with_server ~net ~clock
    ~config:
      {
        Httpd.Server.default_config with
        protocols = [ `Http1 ];
        max_connections = 1;
      }
    ~on_hold:(fun () -> Eio.Promise.resolve set_held ())
    ~release_hold:(fun () -> Eio.Promise.await rel)
    (fun ~sw ~port ~server ->
      let url p = Printf.sprintf "http://127.0.0.1:%d%s" port p in
      let c1 =
        Httpc_eio.create
          ~config:{ C.default_config with protocols = [ `Http1 ] }
          ~sw ~net ~clock ()
      in
      let c2 =
        Httpc_eio.create
          ~config:{ C.default_config with protocols = [ `Http1 ] }
          ~sw ~net ~clock ()
      in
      let p1_done, set_p1 = Eio.Promise.create () in
      Eio.Fiber.fork ~sw (fun () ->
          fetch c1 (url "/hold");
          Eio.Promise.resolve set_p1 ());
      Eio.Promise.await held;
      print "while held: conns=%d" (Httpd_eio.connections server);
      let p2 =
        Eio.Fiber.fork_promise ~sw (fun () -> fetch c2 (url "/excess"))
      in
      Eio.Time.sleep clock 0.1;
      print "the other waits: %b, conns=%d"
        (not (Eio.Promise.is_resolved p2))
        (Httpd_eio.connections server);
      Eio.Promise.resolve set_rel ();
      Eio.Promise.await p1_done;
      (* The first connection, now idle, is closed for the other. *)
      Eio.Promise.await_exn p2;
      Httpc_eio.close c1;
      fetch c2 (url "/after");
      fetch c2 (url "/socket");
      Httpc_eio.close c2);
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
  let on_response (r : Httpd_eio.request) (s : Httpd.Server.sent) =
    responses := (r.target, s.status, s.bytes, s.complete) :: !responses
  in
  with_server ~net ~clock ~pool ~on_connection ~on_response
    (fun ~sw ~port:p1 ~server:one ->
      with_server ~net ~clock ~pool ~on_connection ~on_response
        (fun ~sw:_ ~port:p2 ~server:two ->
          let url p path = Printf.sprintf "http://127.0.0.1:%d%s" p path in
          let c = Httpc_eio.create ~sw ~net ~clock () in
          fetch c (url p1 "/one");
          (* The first server's connection leaves. *)
          fetch c (url p2 "/two");
          print "connections: %d and %d, %d in the pool"
            (Httpd_eio.connections one)
            (Httpd_eio.connections two)
            (Httpd.Server.Pool.connections pool);
          refusing := true;
          let c' = Httpc_eio.create ~sw ~net ~clock () in
          (match Httpc_eio.send c' `GET (url p1 "/no") with
          | Ok _ -> print "not refused"
          | Error _ -> print "refused");
          Httpc_eio.close c;
          Httpc_eio.close c'));
  print "addresses known: %b, connections: %d opened, %d closed" !known !opened
    !closed;
  List.iter
    (fun (target, status, bytes, complete) ->
      print "%s: %d, %d bytes, complete: %b" target status bytes complete)
    (List.rev !responses);
  let test_upgrade ~label ?tls scheme =
    print "== %s" label;
    with_server ~net ~clock ?tls (fun ~sw ~port ~server ->
        let c =
          Httpc_eio.create
            ~tls:(if tls = None then C.No_tls else client_tls)
            ~sw ~net ~clock ()
        in
        let read_exact u n =
          let buf = Buffer.create n in
          let rec loop () =
            if Buffer.length buf >= n then Buffer.contents buf
            else
              match Httpc_eio.Upgraded.read u with
              | Ok (Some s) ->
                  Buffer.add_string buf s;
                  loop ()
              | Ok None -> Buffer.contents buf
              | Error e -> failwith (C.error_to_string e)
          in
          loop ()
        in
        (match
           Httpc_eio.upgrade c ~protocol:"websocket" `GET
             (Printf.sprintf "%s://127.0.0.1:%d/ws" scheme port)
         with
        | Ok (`Upgraded u) ->
            let accept =
              Option.value ~default:"none"
                (Navette_kit.Headers.get
                   (Httpc_eio.Upgraded.headers u)
                   "sec-websocket-accept")
            in
            let first = read_exact u 2 in
            ignore (Httpc_eio.Upgraded.write u "hello" : _ result);
            let reply = read_exact u 10 in
            Httpc_eio.Upgraded.close u;
            wait_conns_zero ~clock server;
            print "accept=%s first=%s reply=%s conns=%d" accept first reply
              (Httpd_eio.connections server)
        | Ok (`Response resp) -> print "unexpected %d" resp.status
        | Error e -> print "err: %s" (C.error_to_string e));
        Httpc_eio.close c)
  in
  test_upgrade ~label:"upgrade ws:// (cleartext)" "ws";
  test_upgrade ~label:"upgrade wss:// (ocaml-tls)"
    ~tls:(server_tls [ "h2"; "http/1.1" ])
    "wss";
  print "== ocaml-tls TLS 1.3 session resumption on real sockets";
  let cert_checks = ref 0 in
  let counting_auth ?ip ~host certs =
    incr cert_checks;
    authenticator ?ip ~host certs
  in
  ( Eio.Switch.run @@ fun sw ->
    let close_handler (r : Httpd_eio.request) =
      Httpd_eio.response
        ~headers:[ ("connection", "close") ]
        200 (String r.target)
    in
    let server =
      Httpd_eio.create ~tls:(server_tls [ "http/1.1" ]) ~sw ~clock close_handler
    in
    let sock =
      Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
    in
    let port =
      match Eio.Net.listening_addr sock with
      | `Tcp (_, p) -> p
      | _ -> assert false
    in
    let listen_done, set_done = Eio.Promise.create () in
    Eio.Fiber.fork ~sw (fun () ->
        Httpd_eio.listen server sock;
        Eio.Promise.resolve set_done ());
    let c =
      Httpc_eio.create ~tls:(C.Ocaml_tls counting_auth) ~sw ~net ~clock ()
    in
    let u p = Printf.sprintf "https://127.0.0.1:%d%s" port p in
    fetch c (u "/r1");
    fetch c (u "/r2");
    fetch c (u "/r3");
    fetch c (u "/r4");
    print "cert checks: %d" !cert_checks;
    Httpc_eio.close c;
    Httpd_eio.close server;
    Eio.Promise.await listen_done );
  let on_loopback ?on_error handler listening f =
    Eio.Switch.run @@ fun sw ->
    let server = Httpd_eio.create ?on_error ~sw ~clock handler in
    let sock, port = listening ~sw in
    let listen_done, set_done = Eio.Promise.create () in
    Eio.Fiber.fork ~sw (fun () ->
        Httpd_eio.listen server sock;
        Eio.Promise.resolve set_done ());
    let c = Httpc_eio.create ~sw ~net ~clock () in
    f (fun p -> fetch c (Printf.sprintf "http://127.0.0.1:%d%s" (port ()) p));
    Httpc_eio.close c;
    Httpd_eio.close server;
    Eio.Promise.await listen_done
  in
  let tcp_socket () =
    let s = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    Unix.listen s 16;
    Unix.set_nonblock s;
    match Unix.getsockname s with
    | Unix.ADDR_INET (_, p) -> (s, p)
    | _ -> assert false
  in
  let import ~sw s =
    Eio_unix.Net.import_socket_listening ~sw ~close_unix:true s
  in
  print "== a handler waits for a fibre that was cancelled";
  let failures = ref 0 in
  on_loopback
    ~on_error:(fun _ _ _ -> incr failures)
    (fun req ->
      if req.target = "/ok" then Httpd_eio.response 200 (String "ok")
      else
        let job = ref None in
        (try
           Eio.Switch.run (fun sw ->
               job :=
                 Some
                   (Eio.Fiber.fork_promise ~sw (fun () ->
                        Eio.Fiber.await_cancel ()));
               Eio.Switch.fail sw Exit)
         with Exit -> ());
        Eio.Promise.await_exn (Option.get !job))
    (fun ~sw ->
      let s, p = tcp_socket () in
      (import ~sw s, fun () -> p))
    (fun get ->
      get "/cancelled";
      get "/ok");
  print "errors: %d" !failures;
  print "== accept fails for a time";
  (* A UDP socket, on which accept fails with EOPNOTSUPP; then a TCP one
     takes its descriptor. *)
  let udp = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_DGRAM 0 in
  let errors = ref 0 and port = ref 0 in
  on_loopback
    ~on_error:(fun _ _ _ -> incr errors)
    (fun _ -> Httpd_eio.response 200 (String "accepted at last"))
    (fun ~sw -> (import ~sw udp, fun () -> !port))
    (fun get ->
      Eio.Time.sleep clock 0.12;
      print "reported: %b, without a busy loop: %b" (!errors > 0) (!errors <= 10);
      let s, p = tcp_socket () in
      port := p;
      Unix.dup2 ~cloexec:true s udp;
      (* On Windows, the copy is a blocking socket. *)
      Unix.set_nonblock udp;
      Unix.close s;
      get "/");
  print "== a client leaves while the handler waits";
  let started, set_started = Eio.Promise.create ()
  and told, set_told = Eio.Promise.create () in
  let port = ref 0 in
  on_loopback
    (fun req ->
      let left, set_left = Eio.Promise.create () in
      let stop =
        Httpd_eio.watch_client req (fun _ ->
            ignore (Eio.Promise.try_resolve set_left () : bool))
      in
      Eio.Promise.resolve set_started ();
      Eio.Promise.await left;
      stop ();
      Eio.Promise.resolve set_told ();
      Httpd_eio.response 200 Empty)
    (fun ~sw ->
      let s, p = tcp_socket () in
      port := p;
      (import ~sw s, fun () -> p))
    (fun _ ->
      let p = !port in
      let c = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
      Unix.connect c (Unix.ADDR_INET (Unix.inet_addr_loopback, p));
      let request = "GET /poll HTTP/1.1\r\nHost: localhost\r\n\r\n" in
      ignore (Unix.write_substring c request 0 (String.length request) : int);
      Eio.Promise.await started;
      Unix.close c;
      print "told: %b"
        (match
           Eio.Time.with_timeout clock 5. (fun () ->
               Ok (Eio.Promise.await told))
         with
        | Ok () -> true
        | Error `Timeout -> false));
  print "== the output ends, the input goes on";
  ( Eio.Switch.run @@ fun sw ->
    let module R = Httpd_eio.Runner in
    let ours, theirs = Eio_unix.Net.socketpair_stream ~sw () in
    let s = R.of_flow ~clock ours in
    R.write s [ "hello" ];
    R.shutdown_write s;
    print "the peer read %S" (read_all_flow theirs);
    Eio.Flow.copy_string "bye" theirs;
    let buf = Bigstringaf.create 100 in
    let n = R.read s buf ~off:0 ~len:100 in
    print "it answered %S" (Bigstringaf.substring buf ~off:0 ~len:n);
    R.shutdown_write s;
    R.close s;
    R.shutdown_write s );
  print "== large (>128 KiB) echo via Body.next_slice (HTTP/1.1 and HTTP/2)";
  let big = String.init 150_000 (fun i -> Char.chr (65 + (i mod 26))) in
  Eio.Switch.run @@ fun sw ->
  let echo_slice (r : Httpd_eio.request) =
    let buf = Buffer.create 150_000 in
    let rec loop () =
      match Httpd_eio.Body.next_slice r.body with
      | Ok (Some { buf = b; off; len }) ->
          Buffer.add_string buf (Bigstringaf.substring b ~off ~len);
          loop ()
      | Ok None -> Httpd_eio.response 200 (String (Buffer.contents buf))
      | Error _ -> Httpd_eio.response 400 Empty
    in
    loop ()
  in
  let server = Httpd_eio.create ~sw ~clock echo_slice in
  let sock =
    Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr sock with
    | `Tcp (_, p) -> p
    | _ -> assert false
  in
  let listen_done, set_done = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Httpd_eio.listen server sock;
      Eio.Promise.resolve set_done ());
  let run_echo label protocols =
    let c =
      Httpc_eio.create
        ~config:{ C.default_config with protocols }
        ~sw ~net ~clock ()
    in
    (match
       Httpc_eio.with_response c ~body:(String big) `POST
         (Printf.sprintf "http://127.0.0.1:%d/echo" port) (fun resp ->
           ok (resp.status, Httpc_eio.Body.to_string resp.body))
     with
    | Ok (st, Ok s) ->
        print "%s: %d len=%d match=%b" label st (String.length s) (s = big)
    | Ok (_, Error e) | Error e -> print "%s: %s" label (C.error_to_string e));
    Httpc_eio.close c
  in
  run_echo "h1" [ `Http1 ];
  run_echo "h2c" [ `Http2_cleartext ];
  Httpd_eio.close server;
  Eio.Promise.await listen_done
