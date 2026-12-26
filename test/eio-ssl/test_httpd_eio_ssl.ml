(* Httpd_eio_ssl on real sockets against Httpc_eio_ssl: OpenSSL HTTPS
   (HTTP/2 and HTTP/1.1, in-memory certificate and PEM files), protocol
   enforcement, ocaml-tls fallback, cleartext fallback, argument checks, and
   close stopping listen. *)

open Httpc_test_support
module C = Httpc.Client

(* What [with_response]'s function returned, whatever it is. *)
let ok v = Ok v
let print fmt = Printf.printf (fmt ^^ "\n%!")
let proto_str = function `Http1 -> "http1" | `Http2 -> "http2"

(* The socket of a request is bound to the port that the client asked for. *)
let own_socket (req : Httpd_eio_ssl.request) =
  match Httpd_eio_ssl.socket req with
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

let handler ~clock ~on_slow (req : Httpd_eio_ssl.request) =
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
      Eio.Time.sleep clock 0.05;
      Httpd_eio_ssl.response 200 (String (tag ^ " slow-ok"))
  | "/socket" ->
      Httpd_eio_ssl.response 200 (String (tag ^ " " ^ own_socket req))
  | "/echo" -> (
      match Httpd_eio_ssl.Body.to_string req.body with
      | Ok b -> Httpd_eio_ssl.response 200 (String (tag ^ " " ^ b))
      | Error e ->
          Httpd_eio_ssl.response 500 (String (Httpd.Server.error_to_string e)))
  | "/ws" ->
      Httpd_eio_ssl.upgrade ~protocol:"websocket"
        ~headers:[ ("Sec-WebSocket-Accept", "eio-ssl-ok") ]
        (fun u ->
          let rec loop () =
            match Httpd_eio_ssl.Upgraded.read u with
            | Ok (Some s) -> (
                match Httpd_eio_ssl.Upgraded.write u ("echo:" ^ s) with
                | Ok () -> loop ()
                | Error _ -> ())
            | Ok None | Error _ -> ()
          in
          ignore (Httpd_eio_ssl.Upgraded.write u "hi" : _ result);
          loop ())
  | "/close" ->
      Httpd_eio_ssl.response
        ~headers:[ ("connection", "close") ]
        200
        (String (tag ^ " close"))
  | _ when req.meth = `Other "CONNECT" ->
      print "the proxy got: CONNECT %s, %s" req.target
        (Option.value ~default:"no credentials"
           (Navette_kit.Headers.get req.headers "proxy-authorization"));
      Httpd_eio_ssl.response 403 (String "no tunnel")
  | target -> Httpd_eio_ssl.response 200 (String (tag ^ " " ^ target))

let fetch ?(meth = `GET) ?(headers = []) ?(body = Httpc_eio_ssl.Empty) client
    url =
  match Httpc_eio_ssl.send client ~headers ~body meth url with
  | Error { reason = `Connect _; _ } -> print "err: connect failed"
  | Error e -> print "err: %s" (C.error_to_string e)
  | Ok resp -> (
      match Httpc_eio_ssl.Body.to_string resp.body with
      | Ok b -> print "%d %s" resp.status b
      | Error e -> print "body err: %s" (C.error_to_string e))

let with_server ~net ~clock ?context ?tls ?config ?pool ?on_connection
    ?on_response ?on_refused ?(on_slow = ignore) ?current_config f =
  Eio.Switch.run @@ fun sw ->
  let server =
    Httpd_eio_ssl.create ?context ?current_config ?tls ?config ?pool
      ?on_connection ?on_response ?on_refused ~sw ~clock
      (handler ~clock ~on_slow)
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
      Httpd_eio_ssl.listen server sock;
      Eio.Promise.resolve set_done ());
  f ~sw ~port ~server;
  Httpd_eio_ssl.close server;
  Eio.Promise.await listen_done;
  print "listen stopped"

let () =
  let ca_file = Filename.temp_file "httpd_eio_ssl_ca" ".pem" in
  let cert_file = Filename.temp_file "httpd_eio_ssl_cert" ".pem" in
  let key_file = Filename.temp_file "httpd_eio_ssl_key" ".pem" in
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
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let client_ctx = Httpc_eio_ssl.context ~ca_file () in
  print "== argument checks";
  (match Httpd_eio_ssl.context () with
  | _ -> print "unexpected ok"
  | exception Invalid_argument _ -> print "no cert rejected");
  (match
     Eio.Switch.run @@ fun sw ->
     let context =
       Httpd_eio_ssl.context ~certificate:([ Certs.cert ], Certs.key) ()
     in
     let tls =
       Result.get_ok
         (Tls.Config.server
            ~certificates:(`Single ([ Certs.cert ], Certs.key))
            ())
     in
     ignore
       (Httpd_eio_ssl.create ~context ~tls ~sw ~clock
          (handler ~clock ~on_slow:ignore))
   with
  | () -> print "unexpected ok"
  | exception Invalid_argument _ -> print "both context and tls rejected");
  print "== OpenSSL HTTPS HTTP/2 (in-memory certificate)";
  let ctx_h2 =
    Httpd_eio_ssl.context ~certificate:([ Certs.cert ], Certs.key) ()
  in
  with_server ~net ~clock ~context:ctx_h2 (fun ~sw ~port ~server:_ ->
      let c = Httpc_eio_ssl.create ~context:client_ctx ~sw ~net ~clock () in
      fetch c (Printf.sprintf "https://127.0.0.1:%d/ssl2" port);
      fetch c (Printf.sprintf "https://127.0.0.1:%d/socket" port);
      fetch ~meth:`POST ~body:(Httpc_eio_ssl.String "openssl") c
        (Printf.sprintf "https://127.0.0.1:%d/echo" port);
      Httpc_eio_ssl.close c);
  print "== current_config changes the protocols";
  (* The first handshake after the change already has them. *)
  let protocols = ref [ `Http1; `Http2 ] in
  with_server ~net ~clock
    ~context:(Httpd_eio_ssl.context ~certificate:([ Certs.cert ], Certs.key) ())
    ~current_config:(fun () ->
      { Httpd.Server.default_config with protocols = !protocols })
    (fun ~sw ~port ~server:_ ->
      List.iter
        (fun l ->
          protocols := l;
          let c = Httpc_eio_ssl.create ~context:client_ctx ~sw ~net ~clock () in
          fetch c (Printf.sprintf "https://127.0.0.1:%d/" port);
          Httpc_eio_ssl.close c)
        [ [ `Http1; `Http2 ]; [ `Http1 ]; [ `Http2 ] ]);
  print "== OpenSSL HTTPS HTTP/1.1 (PEM files)";
  let ctx_h1 =
    Httpd_eio_ssl.context ~protocols:[ `Http1 ] ~cert_file ~key_file ()
  in
  with_server ~net ~clock ~context:ctx_h1
    ~config:{ Httpd.Server.default_config with protocols = [ `Http1 ] }
    (fun ~sw ~port ~server:_ ->
      let c = Httpc_eio_ssl.create ~context:client_ctx ~sw ~net ~clock () in
      fetch c (Printf.sprintf "https://127.0.0.1:%d/ssl1" port);
      fetch c (Printf.sprintf "https://127.0.0.1:%d/socket" port);
      Httpc_eio_ssl.close c);
  (* eio-ssl gives up after 64 waits for the socket: a record of 12 KB in
     segments of 100 bytes makes it wait more. *)
  let through_segments ~size ~meth ~body ~path ~show =
    with_server ~net ~clock ~context:ctx_h1
      ~config:{ Httpd.Server.default_config with protocols = [ `Http1 ] }
      (fun ~sw ~port ~server:_ ->
        let relay =
          Eio.Net.listen ~sw ~backlog:1 net
            (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
        in
        let relay_port =
          match Eio.Net.listening_addr relay with
          | `Tcp (_, p) -> p
          | _ -> assert false
        in
        Eio.Fiber.fork_daemon ~sw (fun () ->
            let near, _ = Eio.Net.accept ~sw relay in
            let far =
              Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
            in
            Eio.Net.setsockopt near Eio.Net.Sockopt.TCP_NODELAY true;
            Eio.Net.setsockopt far Eio.Net.Sockopt.TCP_NODELAY true;
            let pump from into =
              let buf = Cstruct.create size in
              try
                while true do
                  let n = Eio.Flow.single_read from buf in
                  Eio.Flow.write into [ Cstruct.sub buf 0 n ];
                  Eio.Time.sleep clock 0.001
                done
              with End_of_file | Eio.Io _ -> ()
            in
            Eio.Fiber.both (fun () -> pump near far) (fun () -> pump far near);
            `Stop_daemon);
        let c = Httpc_eio_ssl.create ~context:client_ctx ~sw ~net ~clock () in
        (match
           Httpc_eio_ssl.send c ~body meth
             (Printf.sprintf "https://127.0.0.1:%d%s" relay_port path)
         with
        | Error e -> print "err: %s" (C.error_to_string e)
        | Ok resp -> (
            match Httpc_eio_ssl.Body.to_string resp.body with
            | Ok b -> print "%d, %s" resp.status (show b)
            | Error e -> print "body err: %s" (C.error_to_string e)));
        Httpc_eio_ssl.close c)
  in
  print "== records in many segments";
  let sent = String.init 12_000 (fun i -> Char.chr (97 + (i mod 26))) in
  through_segments ~size:100 ~meth:`POST ~body:(String sent) ~path:"/echo"
    ~show:(fun b ->
      Printf.sprintf "the same bytes back: %b" (String.ends_with ~suffix:sent b));
  print "== a handshake in many segments";
  (* Windows sleeps for 15 ms at least, between two segments. *)
  through_segments
    ~size:(if Sys.win32 then 15 else 3)
    ~meth:`GET ~body:Empty ~path:"/small" ~show:Fun.id;
  (* A write that gives up, as a record that leaves in many segments may, goes
     on with the same bytes. *)
  print "== a write that gives up twice";
  let module Tired = struct
    type t = { mutable left : int; mutable asked : string list }

    let single_write t bufs =
      let s = Cstruct.copyv bufs in
      t.asked <- s :: t.asked;
      if t.left > 0 then (
        t.left <- t.left - 1;
        raise Eio_ssl.Exn.Too_many_polls);
      String.length s

    let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  end in
  List.iter
    (fun (name, write) ->
      let t = { Tired.left = 2; asked = [] } in
      let flow = Eio.Resource.T (t, Eio.Flow.Pi.sink (module Tired)) in
      let n =
        write flow [ Cstruct.empty; Cstruct.of_string (String.make 20_000 'x') ]
      in
      print "%s: %d bytes written, asked for %s" name n
        (String.concat ", "
           (List.rev_map (fun s -> string_of_int (String.length s)) t.asked)))
    [
      ("client", fun f -> Httpc_eio_ssl.write_record f);
      ("server", fun f -> Httpd_eio_ssl.write_record f);
    ];
  (* A client that reads slowly, over small buffers. *)
  print "== a large write to a slow reader";
  let piece = String.init 4_000_000 (fun i -> Char.chr (97 + (i mod 26))) in
  Eio.Switch.run (fun sw ->
      let server =
        Httpd_eio_ssl.create ~context:ctx_h1
          ~config:{ Httpd.Server.default_config with protocols = [ `Http1 ] }
          ~sw ~clock (fun _ ->
            let left = ref [ piece ] in
            Httpd_eio_ssl.response 200
              (Httpd_eio_ssl.stream (fun () ->
                   match !left with
                   | [] -> None
                   | p :: l ->
                       left := l;
                       Some p)))
      in
      let near, far = Eio_unix.Net.socketpair_stream ~sw () in
      List.iter
        (fun s ->
          Eio_unix.Fd.use_exn "buffers" (Eio_unix.Net.fd s) (fun fd ->
              Unix.setsockopt_int fd Unix.SO_SNDBUF 4096;
              Unix.setsockopt_int fd Unix.SO_RCVBUF 4096))
        [ near; far ];
      Eio.Fiber.fork ~sw (fun () -> Httpd_eio_ssl.serve server near);
      let c = Eio_ssl.Context.create ~ctx:client_ctx far in
      let ssl = Eio_ssl.Context.ssl_socket c in
      Ssl.set_ip ssl "127.0.0.1";
      let flow = Eio_ssl.connect c in
      Eio.Flow.copy_string
        "GET / HTTP/1.1\r\nHost: a\r\nConnection: close\r\n\r\n" flow;
      let got = Buffer.create 4_100_000 in
      let buf = Cstruct.create 16384 in
      (try
         while true do
           let n = Eio.Flow.single_read flow buf in
           Buffer.add_string got (Cstruct.to_string ~len:n buf)
         done
       with End_of_file | Eio.Io _ | Eio_ssl.Exn.Ssl_exception _ -> ());
      let whole = Buffer.contents got in
      print "all the bytes came: %b, to the end: %b"
        (String.length whole > String.length piece)
        (String.ends_with ~suffix:"0\r\n\r\n" whole);
      Httpd_eio_ssl.close server);
  print "== behind a proxy that runs TLS: tls_proxy";
  with_server ~net ~clock
    ~config:
      {
        Httpd.Server.default_config with
        tls_proxy = Proto_header "x-forwarded-proto";
      } (fun ~sw ~port ~server:_ ->
      let c = Httpc_eio_ssl.create ~sw ~net ~clock () in
      let url = Printf.sprintf "http://127.0.0.1:%d/proxied" port in
      let proto p = [ ("x-forwarded-proto", p) ] in
      fetch ~headers:(proto "https") c url;
      fetch ~headers:(proto "http") c url;
      fetch c url;
      Httpc_eio_ssl.close c);
  (* The server is the proxy: it refuses the tunnel, once it has printed the
     credentials. 192.0.2.1 is of TEST-NET-1: refused before any
     connection. *)
  print "== the password of a proxy: cleartext_proxy_password";
  with_server ~net ~clock (fun ~sw ~port ~server:_ ->
      let through ?(host = Printf.sprintf "127.0.0.1:%d" port) label cleartext
          cleartext_proxy_password =
        let c =
          Httpc_eio_ssl.create ~context:client_ctx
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
        (match Httpc_eio_ssl.send c `GET "https://example.test/" with
        | Ok resp -> print "%s: %d" label resp.status
        | Error e -> print "%s: %s" label (Mask.port port (C.error_to_string e)));
        Httpc_eio_ssl.close c
      in
      through "local proxy, by default" C.Cleartext_local false;
      through "local proxy, No_cleartext" C.No_cleartext false;
      through "local proxy, No_cleartext, allowed" C.No_cleartext true;
      through ~host:"192.0.2.1:9" "another proxy, by default" C.Cleartext_local
        false);
  print "== OpenSSL HTTP/2-only rejects HTTP/1.1 client";
  let ctx_h2_only =
    Httpd_eio_ssl.context ~protocols:[ `Http2 ]
      ~certificate:([ Certs.cert ], Certs.key)
      ()
  in
  with_server ~net ~clock ~context:ctx_h2_only
    ~config:{ Httpd.Server.default_config with protocols = [ `Http2 ] }
    (fun ~sw ~port ~server:_ ->
      let c =
        Httpc_eio_ssl.create ~context:client_ctx
          ~config:{ C.default_config with protocols = [ `Http1 ] }
          ~sw ~net ~clock ()
      in
      fetch c (Printf.sprintf "https://127.0.0.1:%d/nope" port);
      Httpc_eio_ssl.close c);
  print "== ocaml-tls fallback";
  let ocaml_tls =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ Certs.cert ], Certs.key))
         ~alpn_protocols:[ "h2"; "http/1.1" ] ())
  in
  with_server ~net ~clock ~tls:ocaml_tls (fun ~sw ~port ~server:_ ->
      let c = Httpc_eio_ssl.create ~context:client_ctx ~sw ~net ~clock () in
      fetch c (Printf.sprintf "https://127.0.0.1:%d/otls" port);
      fetch c (Printf.sprintf "https://127.0.0.1:%d/socket" port);
      Httpc_eio_ssl.close c);
  print "== cleartext fallback";
  with_server ~net ~clock (fun ~sw ~port ~server:_ ->
      let c = Httpc_eio_ssl.create ~sw ~net ~clock () in
      fetch c (Printf.sprintf "http://127.0.0.1:%d/plain" port);
      fetch c (Printf.sprintf "http://127.0.0.1:%d/socket" port);
      Httpc_eio_ssl.close c);
  let wait_conns ~clock server target =
    let rec loop n =
      if Httpd_eio_ssl.connections server = target || n = 0 then ()
      else (
        Eio.Time.sleep clock 0.02;
        loop (n - 1))
    in
    loop 100
  in
  let read_all_flow flow =
    let buf = Buffer.create 64 and tmp = Cstruct.create 256 in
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
  print "== OpenSSL handshake header_timeout";
  with_server ~net ~clock ~context:ctx_h2
    ~config:{ Httpd.Server.default_config with header_timeout = 0.15 }
    ~on_refused:(fun peer -> function
      | Slow_client { during = `Handshake; _ } ->
          print "slow handshake, an address: %b" (peer <> None)
      | _ -> print "another refusal")
    (fun ~sw ~port ~server ->
      let f =
        Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
      in
      let resp = read_all_flow f in
      wait_conns ~clock server 0;
      print "openssl handshake timeout: empty=%b conns=%d" (resp = "")
        (Httpd_eio_ssl.connections server));
  print "== OpenSSL max_connections includes handshaking";
  with_server ~net ~clock ~context:ctx_h2
    ~config:{ Httpd.Server.default_config with max_connections = 1 }
    (fun ~sw ~port ~server ->
      let c = Httpc_eio_ssl.create ~context:client_ctx ~sw ~net ~clock () in
      Eio.Switch.run (fun raw_sw ->
          let _f =
            Eio.Net.connect ~sw:raw_sw net
              (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
          in
          wait_conns ~clock server 1;
          print "while handshaking: conns=%d" (Httpd_eio_ssl.connections server);
          match
            Httpc_eio_ssl.send c `GET
              (Printf.sprintf "https://127.0.0.1:%d/excess" port)
          with
          | Error _ -> print "failed"
          | Ok _ -> print "the handshake that went nowhere gave its place");
      wait_conns ~clock server 0;
      fetch c (Printf.sprintf "https://127.0.0.1:%d/after" port);
      Httpc_eio_ssl.close c);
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
  let on_response (r : Httpd_eio_ssl.request) (s : Httpd.Server.sent) =
    responses := (r.target, s.status, s.bytes, s.complete) :: !responses
  in
  with_server ~net ~clock ~context:ctx_h2 ~pool ~on_connection ~on_response
    (fun ~sw ~port:p1 ~server:one ->
      with_server ~net ~clock ~context:ctx_h2 ~pool ~on_connection ~on_response
        (fun ~sw:_ ~port:p2 ~server:two ->
          let url p path = Printf.sprintf "https://127.0.0.1:%d%s" p path in
          let c = Httpc_eio_ssl.create ~context:client_ctx ~sw ~net ~clock () in
          fetch c (url p1 "/one");
          (* The first server's connection leaves. *)
          fetch c (url p2 "/two");
          print "connections: %d and %d, %d in the pool"
            (Httpd_eio_ssl.connections one)
            (Httpd_eio_ssl.connections two)
            (Httpd.Server.Pool.connections pool);
          refusing := true;
          let c' =
            Httpc_eio_ssl.create ~context:client_ctx ~sw ~net ~clock ()
          in
          (match Httpc_eio_ssl.send c' `GET (url p1 "/no") with
          | Ok _ -> print "not refused"
          | Error _ -> print "refused");
          Httpc_eio_ssl.close c;
          Httpc_eio_ssl.close c'));
  print "addresses known: %b, connections: %d opened, %d closed" !known !opened
    !closed;
  List.iter
    (fun (target, status, bytes, complete) ->
      print "%s: %d, %d bytes, complete: %b" target status bytes complete)
    (List.rev !responses);
  print "== OpenSSL graceful drain cancels handshake and finishes HTTP/2";
  let started, set_started = Eio.Promise.create () in
  with_server ~net ~clock ~context:ctx_h2
    ~on_slow:(fun () -> Eio.Promise.resolve set_started ())
    (fun ~sw ~port ~server ->
      let c = Httpc_eio_ssl.create ~context:client_ctx ~sw ~net ~clock () in
      let done_, set_done = Eio.Promise.create () in
      Eio.Fiber.fork ~sw (fun () ->
          fetch c (Printf.sprintf "https://127.0.0.1:%d/slow" port);
          Eio.Promise.resolve set_done ());
      Eio.Promise.await started;
      let raw =
        Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
      in
      wait_conns ~clock server 2;
      Httpd_eio_ssl.drain ~timeout:2. server;
      Eio.Promise.await done_;
      ignore (read_all_flow raw : string);
      wait_conns ~clock server 0;
      print "openssl drained: conns=%d" (Httpd_eio_ssl.connections server);
      Httpc_eio_ssl.close c);
  print "== OpenSSL upgrade wss://";
  with_server ~net ~clock ~context:ctx_h2 (fun ~sw ~port ~server ->
      let c = Httpc_eio_ssl.create ~context:client_ctx ~sw ~net ~clock () in
      let read_exact u n =
        let buf = Buffer.create n in
        let rec loop () =
          if Buffer.length buf >= n then Buffer.contents buf
          else
            match Httpc_eio_ssl.Upgraded.read u with
            | Ok (Some s) ->
                Buffer.add_string buf s;
                loop ()
            | Ok None -> Buffer.contents buf
            | Error e -> failwith (C.error_to_string e)
        in
        loop ()
      in
      (match
         Httpc_eio_ssl.upgrade c ~protocol:"websocket" `GET
           (Printf.sprintf "wss://127.0.0.1:%d/ws" port)
       with
      | Ok (`Upgraded u) ->
          let accept =
            Option.value ~default:"none"
              (Navette_kit.Headers.get
                 (Httpc_eio_ssl.Upgraded.headers u)
                 "sec-websocket-accept")
          in
          let first = read_exact u 2 in
          ignore (Httpc_eio_ssl.Upgraded.write u "hello" : _ result);
          let reply = read_exact u 10 in
          Httpc_eio_ssl.Upgraded.close u;
          wait_conns ~clock server 0;
          print "accept=%s first=%s reply=%s conns=%d" accept first reply
            (Httpd_eio_ssl.connections server)
      | Ok (`Response resp) -> print "unexpected %d" resp.status
      | Error e -> print "err: %s" (C.error_to_string e));
      Httpc_eio_ssl.close c);
  print "== OpenSSL TLS 1.3 session resumption";
  with_server ~net ~clock ~context:ctx_h1
    ~config:{ Httpd.Server.default_config with protocols = [ `Http1 ] }
    (fun ~sw ~port ~server:_ ->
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
        Httpc_eio.create ~tls:(Ocaml_tls auth)
          ~config:{ C.default_config with protocols = [ `Http1 ] }
          ~sw ~net ~clock ()
      in
      let fetch_otls url =
        match Httpc_eio.send c `GET url with
        | Error e -> print "err: %s" (C.error_to_string e)
        | Ok resp -> (
            match Httpc_eio.Body.to_string resp.body with
            | Ok b -> print "%d %s" resp.status b
            | Error e -> print "body err: %s" (C.error_to_string e))
      in
      for _ = 1 to 3 do
        fetch_otls (Printf.sprintf "https://127.0.0.1:%d/close" port)
      done;
      (* OpenSSL 4.1 gives tickets only to a client that announces that it takes
         them, which ocaml-tls 2.1.5 does not do before it has one: each
         connection then has its certificate checked. *)
      let { Ssl.major; minor; _ } = Ssl.native_library_version in
      let resumed =
        !cert_checks = 1 || (!cert_checks = 3 && (major, minor) >= (4, 1))
      in
      print "sessions resumed, if ocaml-tls can: %b" resumed;
      Httpc_eio.close c);
  let tcp_socket () =
    let s = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    Unix.listen s 16;
    Unix.set_nonblock s;
    match Unix.getsockname s with
    | Unix.ADDR_INET (_, p) -> (s, p)
    | _ -> assert false
  in
  print "== protected from the end of the switch";
  (* See test/eio/test_protect.ml. *)
  let failing f =
    match
      Eio.Switch.run (fun sw ->
          Eio.Fiber.fork ~sw (fun () ->
              Eio.Time.sleep clock 0.3;
              failwith "the switch failed");
          f sw)
    with
    | () -> print "the switch returned"
    | exception Failure m -> print "%s" m
  in
  let slow_body () =
    let left = ref 3 in
    Httpc_eio_ssl.stream (fun () ->
        decr left;
        Eio.Time.sleep clock 0.2;
        if !left < 0 then None else Some "piece;")
  in
  let read (req : Httpd_eio_ssl.request) =
    match Httpd_eio_ssl.Body.to_string req.body with
    | Ok s -> Httpd_eio_ssl.response 200 (String s)
    | Error e ->
        Httpd_eio_ssl.response 500 (String (Httpd.Server.error_to_string e))
  in
  let listen sw handler =
    let server = Httpd_eio_ssl.create ~context:ctx_h2 ~sw ~clock handler in
    let sock =
      Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
    in
    Eio.Fiber.fork_daemon ~sw (fun () ->
        Httpd_eio_ssl.listen server sock;
        `Stop_daemon);
    match Eio.Net.listening_addr sock with
    | `Tcp (_, p) -> Printf.sprintf "https://127.0.0.1:%d/" p
    | _ -> assert false
  in
  let post sw url =
    let c = Httpc_eio_ssl.create ~context:client_ctx ~sw ~net ~clock () in
    match Httpc_eio_ssl.request c ~body:(slow_body ()) `POST url with
    | Ok r -> print "the client got: %d %s" r.status r.body
    | Error e -> print "the client: %s" (C.error_to_string e)
  in
  Eio.Switch.run (fun outer ->
      let url = listen outer read in
      failing (fun sw -> Eio.Cancel.protect (fun () -> post sw url));
      let answered = ref None in
      failing (fun sw ->
          let url =
            listen sw (fun req ->
                Eio.Cancel.protect (fun () ->
                    let resp = read req in
                    (match resp.body with
                    | String s -> print "the handler read: %s" s
                    | _ -> ());
                    resp))
          in
          answered :=
            Some
              (Eio.Fiber.fork_promise ~sw:outer (fun () ->
                   let c =
                     Httpc_eio_ssl.create ~context:client_ctx ~sw:outer ~net
                       ~clock ()
                   in
                   ignore
                     (Httpc_eio_ssl.request c ~body:(slow_body ()) `POST url
                       : _ result)));
          Eio.Fiber.await_cancel ());
      Eio.Promise.await_exn (Option.get !answered));
  print "== accept fails for a time";
  (* A UDP socket, on which accept fails with EOPNOTSUPP; then a TCP one
     takes its descriptor. *)
  ( Eio.Switch.run @@ fun sw ->
    let errors = ref 0 in
    let server =
      Httpd_eio_ssl.create
        ~on_error:(fun _ _ _ -> incr errors)
        ~sw ~clock
        (fun _ -> Httpd_eio_ssl.response 200 (String "accepted at last"))
    in
    let udp = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_DGRAM 0 in
    let sock = Eio_unix.Net.import_socket_listening ~sw ~close_unix:true udp in
    let listen_done, set_done = Eio.Promise.create () in
    Eio.Fiber.fork ~sw (fun () ->
        Httpd_eio_ssl.listen server sock;
        Eio.Promise.resolve set_done ());
    Eio.Time.sleep clock 0.12;
    print "reported: %b, without a busy loop: %b" (!errors > 0) (!errors <= 10);
    let s, p = tcp_socket () in
    Unix.dup2 ~cloexec:true s udp;
    (* On Windows, the copy is a blocking socket. *)
    Unix.set_nonblock udp;
    Unix.close s;
    let c = Httpc_eio.create ~sw ~net ~clock () in
    (match
       Httpc_eio.with_response c `GET (Printf.sprintf "http://127.0.0.1:%d/" p)
         (fun resp -> ok (Httpc_eio.Body.to_string resp.body))
     with
    | Ok (Ok b) -> print "%s" b
    | Ok (Error e) | Error e -> print "err: %s" (C.error_to_string e));
    Httpc_eio.close c;
    Httpd_eio_ssl.close server;
    Eio.Promise.await listen_done );
  print "== the output ends, the input goes on";
  (* The output ends with close_notify and TCP's end, also when the socket
     is full at first. *)
  Eio.Switch.run @@ fun sw ->
  let module R = Httpd_eio.Runner in
  let context =
    Httpd_eio_ssl.context ~certificate:([ Certs.cert ], Certs.key) ()
  in
  (* The server's side, and a blocking client of OpenSSL's, for a thread. *)
  let connection ?(max = Ssl.TLSv1_3) () =
    let s, p = tcp_socket () in
    let peer =
      Eio.Fiber.fork_promise ~sw (fun () ->
          Eio_unix.run_in_systhread (fun () ->
              let ctx =
                Ssl.create_context (Ssl.SSLv23 [@alert "-deprecated"])
                  Ssl.Client_context
              in
              Ssl.set_max_protocol_version ctx max;
              let fd =
                Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0
              in
              Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, p));
              let ssl = Ssl.embed_socket fd ctx in
              Ssl.connect ssl;
              (fd, ssl)))
    in
    let sock = Eio_unix.Net.import_socket_listening ~sw ~close_unix:true s in
    let tcp, _ = Eio.Net.accept ~sw sock in
    let c =
      Eio_ssl.Context.create ~ctx:context
        (tcp :> Eio_unix.Net.stream_socket_ty Eio.Net.stream_socket)
    in
    let flow = Eio_ssl.accept c in
    let flow =
      Httpd_eio_ssl.secured ~fd:(Eio_unix.Net.fd tcp)
        (flow :> Eio.Flow.two_way_ty Eio.Resource.t)
    in
    (tcp, R.of_flow ~clock ~tcp flow, Eio.Promise.await_exn peer)
  in
  let _, t, (fd, ssl) = connection () in
  R.write t [ "hello" ];
  R.shutdown_write t;
  print "%s"
    (Eio_unix.run_in_systhread (fun () ->
         let buf = Bytes.create 100 in
         let n = Ssl.read ssl buf 0 100 in
         let how =
           match Ssl.read ssl buf n (100 - n) with
           | _ -> "more"
           | exception Ssl.Read_error Ssl.Error_zero_return -> "close_notify"
           | exception Ssl.Read_error _ -> "no close_notify"
         in
         let tcp_end = Unix.read fd (Bytes.create 1) 0 1 = 0 in
         ignore (Ssl.write_substring ssl "bye" 0 3 : int);
         Unix.close fd;
         Printf.sprintf "the peer read %S, %s, TCP's end: %b"
           (Bytes.sub_string buf 0 n) how tcp_end));
  let buf = Bigstringaf.create 100 in
  let n = R.read t buf ~off:0 ~len:100 in
  print "it answered %S" (Bigstringaf.substring buf ~off:0 ~len:n);
  R.close t;
  (* TLS 1.2, where nothing follows the handshake, such as a ticket. *)
  let tcp, t, (fd, _) = connection ~max:Ssl.TLSv1_2 () in
  let filled =
    Eio_unix.Fd.use_exn "fill" (Eio_unix.Net.fd tcp) (fun ufd ->
        let junk = Bytes.make 65536 'x' in
        let rec fill len n =
          match Unix.write ufd junk 0 len with
          | k -> fill len (n + k)
          | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> n
        in
        (* Until it takes nothing for 50 ms: the bytes go on moving to the
           peer's side for a while. Byte by byte at the end: macOS refuses a long
           write when there is little room, but takes a short one, such as
           close_notify. *)
        let rec settle n quiet =
          if quiet = 5 then n
          else (
            Eio.Time.sleep clock 0.01;
            let n' = fill 1 (fill 65536 n) in
            settle n' (if n' = n then quiet + 1 else 0))
        in
        settle 0 0)
  in
  let ending = Eio.Fiber.fork_promise ~sw (fun () -> R.shutdown_write t) in
  Eio.Time.sleep clock 0.02;
  print "the socket is full: it waits: %b"
    (not (Eio.Promise.is_resolved ending));
  (* TCP's bytes, without TLS. *)
  let n =
    Eio_unix.run_in_systhread (fun () ->
        let buf = Bytes.create 65536 in
        let rec count n =
          match Unix.read fd buf 0 65536 with 0 -> n | k -> count (n + k)
        in
        let n = count 0 in
        Unix.close fd;
        n)
  in
  Eio.Promise.await_exn ending;
  print "then the peer got close_notify: %b" (n > filled);
  R.close t;
  (* Handshakes that fail, and what [on_refused] gets. What OpenSSL says
     depends on its version. *)
  print "== on_refused";
  let refused = ref 0 in
  let server =
    Httpd_eio_ssl.create ~sw ~clock
      ~context:
        (Httpd_eio_ssl.context ~protocols:[ `Http2 ]
           ~certificate:([ Certs.cert ], Certs.key)
           ())
      ~config:{ Httpd.Server.default_config with protocols = [ `Http2 ] }
      ~on_refused:(fun peer refusal ->
        incr refused;
        match refusal with
        | Refused_connection why ->
            print "  an address: %b, TLS: %b" (peer <> None)
              (String.starts_with ~prefix:"TLS: " why)
        | Refused_request _ | Slow_client _ -> print "  something else")
      (fun _ -> Httpd_eio_ssl.response 200 Empty)
  in
  let s, p = tcp_socket () in
  let sock = Eio_unix.Net.import_socket_listening ~sw ~close_unix:true s in
  let listening =
    Eio.Fiber.fork_promise ~sw (fun () -> Httpd_eio_ssl.listen server sock)
  in
  let connect () =
    let c = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.connect c (Unix.ADDR_INET (Unix.inet_addr_loopback, p));
    c
  in
  let send data =
    Eio_unix.run_in_systhread (fun () ->
        let c = connect () in
        ignore (Unix.write_substring c data 0 (String.length data) : int);
        (* The server closes, maybe already. *)
        (try Unix.shutdown c Unix.SHUTDOWN_SEND with Unix.Unix_error _ -> ());
        (try ignore (Unix.read c (Bytes.create 100) 0 100 : int)
         with Unix.Unix_error _ -> ());
        Unix.close c)
  in
  print "a client that says nothing";
  send "";
  print "clear text";
  send "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n";
  print "no HTTP/2";
  Eio_unix.run_in_systhread (fun () ->
      let c = connect () in
      let ctx =
        Ssl.create_context (Ssl.SSLv23 [@alert "-deprecated"])
          Ssl.Client_context
      in
      let ssl = Ssl.embed_socket c ctx in
      Ssl.connect ssl;
      (try ignore (Ssl.read ssl (Bytes.create 100) 0 100 : int)
       with Ssl.Read_error _ -> ());
      Unix.close c);
  print "refused: %d" !refused;
  Httpd_eio_ssl.close server;
  Eio.Promise.await_exn listening
