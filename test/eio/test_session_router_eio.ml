(* Real-driver integration test: Httpc_session (Httpc_eio) + Httpd_router (Httpd_eio)
   over real loopback TCP (HTTP/1.1) and ocaml-tls HTTPS (HTTP/2). *)

open Httpc_test_support
module C = Httpc.Client
module Suite = Session_router_suite.Make (Httpc_eio) (Httpd_eio)

let server_tls alpn =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:alpn ())

let with_server ~net ~clock ?tls f =
  Eio.Switch.run @@ fun sw ->
  let server = Httpd_eio.create ?tls ~sw ~clock (Suite.make_handler ()) in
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
  f ~sw ~port;
  Httpd_eio.close server;
  Eio.Promise.await listen_done

let () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let authenticator =
    X509.Authenticator.chain_of_trust
      ~time:(fun () -> Some (Ptime_clock.now ()))
      [ Certs.ca ]
  in
  with_server ~net ~clock (fun ~sw ~port ->
      let client = Httpc_eio.create ~sw ~net ~clock () in
      Suite.run ~label:"eio http1"
        ~base_url:(Printf.sprintf "http://127.0.0.1:%d" port)
        client;
      Httpc_eio.close client);
  with_server ~net ~clock
    ~tls:(server_tls [ "h2"; "http/1.1" ])
    (fun ~sw ~port ->
      let client =
        Httpc_eio.create ~tls:(C.Ocaml_tls authenticator) ~sw ~net ~clock ()
      in
      Suite.run ~label:"eio https h2"
        ~base_url:(Printf.sprintf "https://127.0.0.1:%d" port)
        client;
      Httpc_eio.close client)
