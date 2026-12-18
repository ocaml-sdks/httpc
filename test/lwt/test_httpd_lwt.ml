(* Httpd_lwt on real sockets against Httpc_lwt: HTTP/1.1, HTTP/2 cleartext,
   streaming, ocaml-tls HTTPS (HTTP/1.1 and HTTP/2), and close stopping
   listen. *)

open Httpc_test_support
module C = Httpc.Client

let ( let* ) = Lwt.bind
let print fmt = Printf.printf (fmt ^^ "\n%!")
let proto_str = function `Http1 -> "http1" | `Http2 -> "http2"

let handler ~on_slow (req : Httpd_lwt.request) =
  let tag = Printf.sprintf "%s https=%b" (proto_str req.protocol) req.https in
  match req.target with
  | "/slow" ->
      on_slow ();
      let* () = Lwt_unix.sleep 0.05 in
      Lwt.return (Httpd_lwt.response 200 (String (tag ^ " slow-ok")))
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
      Lwt.return (Httpd_lwt.response 200 (Stream { length = None; next }))
  | target -> Lwt.return (Httpd_lwt.response 200 (String (tag ^ " " ^ target)))

let fetch ?(meth = `GET) ?(body = Httpc_lwt.Empty) client url =
  let* r = Httpc_lwt.send client { meth; url; headers = []; body } in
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

let with_server ?tls ?config ?(on_slow = ignore) f =
  let server = Httpd_lwt.create ?tls ?config (handler ~on_slow) in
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
  print "== ocaml-tls HTTPS HTTP/1.1";
  let* () =
    with_server ~tls:(server_tls [ "http/1.1" ]) (fun ~port ~server:_ ->
        let c = Httpc_lwt.create ~tls:client_tls () in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/tls1" port) in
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

let () =
  Lwt_main.run (main ());
  exit 0
