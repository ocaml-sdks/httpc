(* Real-driver integration test: Httpc_session (Httpc_eio) + Httpd_router (Httpd_eio)
   over real loopback TCP (HTTP/1.1) and ocaml-tls HTTPS (HTTP/2). *)

open Httpc_test_support
open Navette_kit
module C = Httpc.Client
module Suite = Session_router_suite.Make (Httpc_eio) (Httpd_eio)
module Session = Httpc_session.Make (Httpc_eio)
module App = Httpd_router.Make (Httpd_eio)

let print fmt = Printf.printf (fmt ^^ "\n%!")

let server_tls alpn =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:alpn ())

let with_server ~net ~clock ?tls ?on_slow_retry f =
  Eio.Switch.run @@ fun sw ->
  let server =
    Httpd_eio.create ?tls ~sw ~clock
      (Suite.make_handler ?on_slow_retry ~pause:(Eio.Time.sleep clock) ())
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
  f ~sw ~port;
  Httpd_eio.close server;
  Eio.Promise.await listen_done

let test_mid_retry_cancel ~net ~clock =
  print "== eio mid-retry cancel";
  let sleeping, set_sleeping = Eio.Promise.create () in
  let notified = ref false in
  with_server ~net ~clock
    ~on_slow_retry:(fun () ->
      if not !notified then (
        notified := true;
        Eio.Promise.resolve set_sleeping ()))
    (fun ~sw ~port ->
      let client = Httpc_eio.create ~sw ~net ~clock () in
      let sess =
        Session.create
          ~base_url:(Printf.sprintf "http://127.0.0.1:%d" port)
          ~retry:{ Httpc_session.default_retry with max_delay = 15. }
          client
      in
      let t0 = Unix.gettimeofday () in
      let outcome =
        Eio.Fiber.first
          (fun () ->
            match Session.request sess `GET "/slow-retry" with _ -> "finished")
          (fun () ->
            Eio.Promise.await sleeping;
            Eio.Time.sleep clock 0.02;
            "cancelled")
      in
      let dt = Unix.gettimeofday () -. t0 in
      print "mid-retry: %s fast=%b" outcome (dt < 2.0);
      Httpc_eio.close client)

let test_recover_reraises_cancel ~clock =
  print "== eio recover re-raises cancel";
  let on_exn_called = ref false in
  let h =
    App.Middleware.recover
      (fun _req _e ->
        on_exn_called := true;
        App.Resp.text ~status:500 "caught")
      (fun _req ->
        Eio.Time.sleep clock 10.;
        App.Resp.text "done")
  in
  let cancelled =
    Eio.Fiber.first
      (fun () ->
        Eio.Time.sleep clock 0.02;
        true)
      (fun () ->
        let _ = h (Obj.magic () : Httpd_eio.request) in
        false)
  in
  print "recover cancel: cancelled=%b on_exn_called=%b" cancelled !on_exn_called

let test_multidomain_cookie_jar () =
  print "== ocaml5 multi-domain Cookie.Jar";
  let jar = Cookie.Jar.create ~public_suffix:(fun d -> d = "test") () in
  let ok = Atomic.make true in
  let workers =
    List.init 4 (fun id ->
        Domain.spawn (fun () ->
            let url = Printf.sprintf "https://d%d.example.test/p" id in
            for i = 0 to 199 do
              let hdrs =
                [
                  ( "Set-Cookie",
                    Printf.sprintf "k%d=%d_%d; Path=/; Secure" (i mod 20) id i
                  );
                  ( "Set-Cookie",
                    Printf.sprintf "shared=v%d_%d; Domain=example.test; Path=/"
                      id i );
                ]
              in
              Cookie.Jar.store jar ~now:(1000. +. float_of_int i) ~url hdrs;
              (match
                 Cookie.Jar.header jar ~now:(1000. +. float_of_int i) ~url
               with
              | None -> ()
              | Some h -> if not (Headers.is_value h) then Atomic.set ok false);
              if i mod 60 = 59 then Cookie.Jar.clear jar
            done))
  in
  List.iter Domain.join workers;
  print "multidomain jar ok=%b" (Atomic.get ok)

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
      Httpc_eio.close client);
  test_mid_retry_cancel ~net ~clock;
  test_recover_reraises_cancel ~clock;
  test_multidomain_cookie_jar ()
