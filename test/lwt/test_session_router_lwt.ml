(* Real-driver integration test: Httpc_session (Httpc_lwt) + Httpd_router (Httpd_lwt)
   over real loopback TCP (HTTP/1.1) and ocaml-tls HTTPS (HTTP/2). *)

open Httpc_test_support
module C = Httpc.Client
module Suite = Session_router_suite.Make (Httpc_lwt) (Httpd_lwt)

let ( let* ) = Lwt.bind

let server_tls alpn =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:alpn ())

let with_server ?tls f =
  let server = Httpd_lwt.create ?tls (Suite.make_handler ()) in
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
      let* () = f ~port in
      Httpd_lwt.close server;
      listening)
    (fun () ->
      Lwt.catch (fun () -> Lwt_unix.close sock) (fun _ -> Lwt.return ()))

let main () =
  let authenticator =
    X509.Authenticator.chain_of_trust
      ~time:(fun () -> Some (Ptime_clock.now ()))
      [ Certs.ca ]
  in
  let* () =
    with_server (fun ~port ->
        let client = Httpc_lwt.create () in
        let* () =
          Suite.run ~label:"lwt http1"
            ~base_url:(Printf.sprintf "http://127.0.0.1:%d" port)
            client
        in
        Httpc_lwt.close client;
        Lwt.return ())
  in
  with_server
    ~tls:(server_tls [ "h2"; "http/1.1" ])
    (fun ~port ->
      let client = Httpc_lwt.create ~tls:(C.Ocaml_tls authenticator) () in
      let* () =
        Suite.run ~label:"lwt https h2"
          ~base_url:(Printf.sprintf "https://127.0.0.1:%d" port)
          client
      in
      Httpc_lwt.close client;
      Lwt.return ())

let () = Lwt_main.run (main ())
