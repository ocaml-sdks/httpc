(* Httpd_eio_ssl on real sockets against Httpc_eio_ssl: OpenSSL HTTPS
   (HTTP/2 and HTTP/1.1, in-memory certificate and PEM files), protocol
   enforcement, ocaml-tls fallback, cleartext fallback, argument checks, and
   close stopping listen. *)

open Httpc_test_support
module C = Httpc.Client

let print fmt = Printf.printf (fmt ^^ "\n%!")
let proto_str = function `Http1 -> "http1" | `Http2 -> "http2"

let handler (req : Httpd_eio_ssl.request) =
  let tag = Printf.sprintf "%s https=%b" (proto_str req.protocol) req.https in
  match req.target with
  | "/echo" -> (
      match Httpd_eio_ssl.Body.to_string req.body with
      | Ok b -> Httpd_eio_ssl.response 200 (String (tag ^ " " ^ b))
      | Error e ->
          Httpd_eio_ssl.response 500 (String (Httpd.Server.error_to_string e)))
  | target -> Httpd_eio_ssl.response 200 (String (tag ^ " " ^ target))

let fetch ?(meth = `GET) ?(body = Httpc_eio_ssl.Empty) client url =
  match Httpc_eio_ssl.send client { meth; url; headers = []; body } with
  | Error { reason = `Connect _; _ } -> print "err: connect failed"
  | Error e -> print "err: %s" (C.error_to_string e)
  | Ok resp -> (
      match Httpc_eio_ssl.Body.to_string resp.body with
      | Ok b -> print "%d %s" resp.status b
      | Error e -> print "body err: %s" (C.error_to_string e))

let with_server ~net ~clock ?context ?tls ?config f =
  Eio.Switch.run @@ fun sw ->
  let server = Httpd_eio_ssl.create ?context ?tls ?config ~sw ~clock handler in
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
     ignore (Httpd_eio_ssl.create ~context ~tls ~sw ~clock handler)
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
      fetch ~meth:`POST ~body:(Httpc_eio_ssl.String "openssl") c
        (Printf.sprintf "https://127.0.0.1:%d/echo" port);
      Httpc_eio_ssl.close c);
  print "== OpenSSL HTTPS HTTP/1.1 (PEM files)";
  let ctx_h1 =
    Httpd_eio_ssl.context ~protocols:[ `Http1 ] ~cert_file ~key_file ()
  in
  with_server ~net ~clock ~context:ctx_h1
    ~config:{ Httpd.Server.default_config with protocols = [ `Http1 ] }
    (fun ~sw ~port ~server:_ ->
      let c = Httpc_eio_ssl.create ~context:client_ctx ~sw ~net ~clock () in
      fetch c (Printf.sprintf "https://127.0.0.1:%d/ssl1" port);
      Httpc_eio_ssl.close c);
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
      Httpc_eio_ssl.close c);
  print "== cleartext fallback";
  with_server ~net ~clock (fun ~sw ~port ~server:_ ->
      let c = Httpc_eio_ssl.create ~sw ~net ~clock () in
      fetch c (Printf.sprintf "http://127.0.0.1:%d/plain" port);
      Httpc_eio_ssl.close c)
