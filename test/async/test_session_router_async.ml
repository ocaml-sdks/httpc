(* Real-driver integration test: Httpc_session (Httpc_async) + Httpd_router (Httpd_async)
   over real loopback TCP (HTTP/1.1) and ocaml-tls HTTPS (HTTP/2). *)

open Httpc_test_support
module C = Httpc.Client
module Deferred = Async_kernel.Deferred
module Socket = Async_unix.Unix.Socket
module Suite = Session_router_suite.Make (Httpc_async) (Httpd_async)
module Session = Httpc_session.Make (Httpc_async)

let ( let* ) d f = Deferred.bind d ~f
let return = Deferred.return
let print fmt = Printf.printf (fmt ^^ "\n%!")

let server_tls alpn =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:alpn ())

let with_server ?tls f =
  let server =
    Httpd_async.create ?tls
      (Suite.make_handler
         ~pause:(fun d ->
           Async_kernel.Clock_ns.after (Core.Time_ns.Span.of_sec d))
         ())
  in
  let sock =
    Socket.create Socket.Type.tcp |> fun s ->
    Socket.bind_inet s
      (Socket.Address.Inet.create Async_unix.Unix.Inet_addr.localhost ~port:0)
    |> Socket.listen ~backlog:16
  in
  let port = Socket.Address.Inet.port (Socket.getsockname sock) in
  let listening = Httpd_async.listen server sock in
  let* () = f ~port in
  Httpd_async.close server;
  let* () = listening in
  Async_unix.Fd.close (Socket.fd sock)

let main () =
  let authenticator =
    X509.Authenticator.chain_of_trust
      ~time:(fun () -> Some (Ptime_clock.now ()))
      [ Certs.ca ]
  in
  let* () =
    with_server (fun ~port ->
        let client = Httpc_async.create () in
        let* () =
          Suite.run ~label:"async http1"
            ~base_url:(Printf.sprintf "http://127.0.0.1:%d" port)
            client
        in
        Httpc_async.close client;
        return ())
  in
  let* () =
    with_server
      ~tls:(server_tls [ "h2"; "http/1.1" ])
      (fun ~port ->
        let client = Httpc_async.create ~tls:(C.Ocaml_tls authenticator) () in
        let* () =
          Suite.run ~label:"async https h2"
            ~base_url:(Printf.sprintf "https://127.0.0.1:%d" port)
            client
        in
        Httpc_async.close client;
        return ())
  in
  (* Verify Retry-After exceeding timeout returns 503 immediately on Async *)
  with_server (fun ~port ->
      let client = Httpc_async.create () in
      let sess =
        Session.create
          ~base_url:(Printf.sprintf "http://127.0.0.1:%d" port)
          ~retry:{ Httpc_session.default_retry with max_delay = 15. }
          client
      in
      let t0 = Unix.gettimeofday () in
      let* r = Session.request sess ~headers_timeout:1. `GET "/slow-retry" in
      let dt = Unix.gettimeofday () -. t0 in
      (match r with
      | Ok r ->
          print "async slow-retry budget: %d %s fast=%b" r.status r.body
            (dt < 2.0)
      | Error e -> print "async slow-retry err: %s" (Session.error_to_string e));
      Httpc_async.close client;
      return ())

let () =
  Async_unix.Thread_safe.block_on_async_exn (fun () ->
      let* () = main () in
      return ())
