(* Httpd_eio on real sockets against Httpc_eio: HTTP/1.1, HTTP/2 cleartext,
   streaming, ocaml-tls HTTPS (HTTP/1.1 and HTTP/2), and close stopping
   listen. *)

open Httpc_test_support
module C = Httpc.Client

let print fmt = Printf.printf (fmt ^^ "\n%!")
let proto_str = function `Http1 -> "http1" | `Http2 -> "http2"

let handler ~clock ~on_slow (req : Httpd_eio.request) =
  let tag = Printf.sprintf "%s https=%b" (proto_str req.protocol) req.https in
  match req.target with
  | "/slow" ->
      on_slow ();
      Eio.Time.sleep clock 0.05;
      Httpd_eio.response 200 (String (tag ^ " slow-ok"))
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
      Httpd_eio.response 200 (Stream { length = None; next })
  | target -> Httpd_eio.response 200 (String (tag ^ " " ^ target))

let fetch ?(meth = `GET) ?(body = Httpc_eio.Empty) client url =
  match Httpc_eio.send client { meth; url; headers = []; body } with
  | Error e -> print "err: %s" (C.error_to_string e)
  | Ok resp -> (
      match Httpc_eio.Body.to_string resp.body with
      | Ok b -> print "%d %s" resp.status b
      | Error e -> print "body err: %s" (C.error_to_string e))

let with_server ~net ~clock ?tls ?config ?(on_slow = ignore) f =
  Eio.Switch.run @@ fun sw ->
  let server =
    Httpd_eio.create ?tls ?config ~sw ~clock (handler ~clock ~on_slow)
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
  print "== ocaml-tls HTTPS HTTP/1.1";
  with_server ~net ~clock ~tls:(server_tls [ "http/1.1" ])
    (fun ~sw ~port ~server:_ ->
      let c = Httpc_eio.create ~tls:client_tls ~sw ~net ~clock () in
      fetch c (Printf.sprintf "https://127.0.0.1:%d/tls1" port);
      Httpc_eio.close c);
  print "== ocaml-tls HTTPS HTTP/2";
  with_server ~net ~clock
    ~tls:(server_tls [ "h2"; "http/1.1" ])
    (fun ~sw ~port ~server:_ ->
      let c = Httpc_eio.create ~tls:client_tls ~sw ~net ~clock () in
      fetch c (Printf.sprintf "https://127.0.0.1:%d/tls2" port);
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
      Httpc_eio.close c)
