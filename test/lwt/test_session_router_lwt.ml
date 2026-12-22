(* Real-driver integration test: Httpc_session (Httpc_lwt) + Httpd_router (Httpd_lwt)
   over real loopback TCP (HTTP/1.1) and ocaml-tls HTTPS (HTTP/2). *)

open Httpc_test_support
module C = Httpc.Client
module Suite = Session_router_suite.Make (Httpc_lwt) (Httpd_lwt)
module Session = Httpc_session.Make (Httpc_lwt)
module App = Httpd_router.Make (Httpd_lwt)

let ( let* ) = Lwt.bind
let print fmt = Printf.printf (fmt ^^ "\n%!")

let server_tls alpn =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:alpn ())

let with_server ?tls ?on_slow_retry f =
  let server =
    Httpd_lwt.create ?tls
      (Suite.make_handler ?on_slow_retry ~pause:Lwt_unix.sleep ())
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
      let* () = f ~port in
      Httpd_lwt.close server;
      listening)
    (fun () ->
      Lwt.catch (fun () -> Lwt_unix.close sock) (fun _ -> Lwt.return ()))

let test_mid_retry_cancel () =
  print "== lwt mid-retry cancel";
  let sleeping, wake_sleeping = Lwt.wait () in
  let notified = ref false in
  with_server
    ~on_slow_retry:(fun () ->
      if not !notified then (
        notified := true;
        Lwt.wakeup_later wake_sleeping ()))
    (fun ~port ->
      let client = Httpc_lwt.create () in
      let sess =
        Session.create
          ~base_url:(Printf.sprintf "http://127.0.0.1:%d" port)
          ~retry:{ Httpc_session.default_retry with max_delay = 15. }
          client
      in
      let t0 = Unix.gettimeofday () in
      let p = Session.request sess `GET "/slow-retry" in
      let* () = sleeping in
      let* () = Lwt_unix.sleep 0.02 in
      Lwt.cancel p;
      let* cancelled =
        Lwt.catch
          (fun () ->
            let* _ = p in
            Lwt.return false)
          (function Lwt.Canceled -> Lwt.return true | e -> Lwt.fail e)
      in
      let dt = Unix.gettimeofday () -. t0 in
      print "mid-retry: cancelled=%b fast=%b" cancelled (dt < 2.0);
      Httpc_lwt.close client;
      Lwt.return ())

let test_recover_reraises_cancel () =
  print "== lwt recover re-raises cancel";
  let on_exn_called = ref false in
  let h =
    App.Middleware.recover
      (fun _req _e ->
        on_exn_called := true;
        Lwt.return (App.Resp.text ~status:500 "caught"))
      (fun _req ->
        let* () = Lwt_unix.sleep 10. in
        Lwt.return (App.Resp.text "done"))
  in
  let p = h (Obj.magic () : Httpd_lwt.request) in
  let* () = Lwt_unix.sleep 0.02 in
  Lwt.cancel p;
  let* cancelled =
    Lwt.catch
      (fun () ->
        let* _ = p in
        Lwt.return false)
      (function Lwt.Canceled -> Lwt.return true | e -> Lwt.fail e)
  in
  print "recover cancel: cancelled=%b on_exn_called=%b" cancelled !on_exn_called;
  Lwt.return ()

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
  let* () =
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
  in
  let* () = test_mid_retry_cancel () in
  test_recover_reraises_cancel ()

let () = Lwt_main.run (main ())
