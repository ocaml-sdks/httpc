(* Httpc_lwt on real sockets: the test server (Server) behind a TCP
   listener on 127.0.0.1. Reuse, the cap per host, cancellation, a
   timeout, idle connections, ocaml-tls, HTTP/2, and a PING that gets no
   answer. *)

open Httpc_test_support
open Lwt_listener
module C = Httpc.Client
module H = Httpun

let fetch ?timeout ?(label = "") client url =
  let* r =
    Httpc_lwt.send client ?timeout
      { meth = `GET; url; headers = []; body = Empty }
  in
  match r with
  | Error e ->
      print "%s%s" label (C.error_to_string e);
      Lwt.return ()
  | Ok resp -> (
      let* body = Httpc_lwt.Body.to_string resp.body in
      match body with
      | Ok body ->
          print "%s%d %s" label resp.status body;
          Lwt.return ()
      | Error e ->
          print "%sbody: %s" label (C.error_to_string e);
          Lwt.return ())

let config =
  { C.default_config with idle_timeout = 2.; http2_idle_timeout = 2. }

(* [counted l clients f]: [f ()], then the connections the clients opened
   and those the listener accepted. *)
let counted ?(note = "") l clients f =
  let opened () =
    List.fold_left (fun n c -> n + Httpc_lwt.opened c) 0 clients
  in
  let opened_before = opened () and accepted_before = l.accepted in
  let* () = f () in
  let opened = opened () - opened_before in
  let rec settle tries =
    if l.accepted - accepted_before < opened && tries > 0 then
      let* () = Lwt_unix.sleep 0.01 in
      settle (tries - 1)
    else Lwt.return ()
  in
  let* () = settle 500 in
  print "connections opened: %d, accepted: %d%s" opened
    (l.accepted - accepted_before)
    note;
  Lwt.return ()

let main () =
  let handler ~wake ~close:_ reqd =
    match (H.Reqd.request reqd).target with
    | "/slow" ->
        Lwt.async (fun () ->
            let* () = Lwt_unix.sleep 1. in
            respond reqd `OK "slow";
            wake ();
            Lwt.return ())
    | target -> respond reqd `OK ("you asked for " ^ target)
  in
  let* l = listen handler in
  let url path = Printf.sprintf "http://127.0.0.1:%d%s" l.port path in
  let client = Httpc_lwt.create ~config () in
  print "== three requests, one after the other";
  let* () =
    counted l [ client ] (fun () ->
        Lwt_list.iter_s (fun p -> fetch client (url p)) [ "/a"; "/b"; "/c" ])
  in
  print "== four at once, at most two connections";
  let capped =
    Httpc_lwt.create ~config:{ config with max_connections = 2 } ()
  in
  let* () =
    counted l [ capped ] (fun () ->
        Lwt_list.iter_p
          (fun p -> fetch capped (url p))
          [ "/1"; "/2"; "/3"; "/4" ])
  in
  print "== a request cancelled with its promise";
  let* () =
    counted ~note:" (the cancelled one closed)" l [ client ] (fun () ->
        let* () =
          Lwt.pick
            [
              fetch client (url "/slow");
              (let* () = Lwt_unix.sleep 0.1 in
               print "cancelled";
               Lwt.return ());
            ]
        in
        fetch client (url "/after"))
  in
  print "== a timeout";
  let* () = fetch ~timeout:0.1 client (url "/slow") in
  print "== idle connections close";
  let* () = fetch client (url "/idle") in
  print "open: %d" (Httpc_lwt.connections client);
  let* () = Lwt_unix.sleep 2.5 in
  print "open after 2.5 s: %d" (Httpc_lwt.connections client);
  print "== https with ocaml-tls";
  let server_tls alpn =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ Certs.cert ], Certs.key))
         ~alpn_protocols:alpn ())
  in
  let* ls = listen ~tls:(server_tls [ "http/1.1" ]) handler in
  let authenticator =
    X509.Authenticator.chain_of_trust
      ~time:(fun () -> Some (Ptime_clock.now ()))
      [ Certs.ca ]
  in
  let tls = Httpc.Client.Ocaml_tls authenticator in
  let secure = Httpc_lwt.create ~tls ~config () in
  let* () =
    counted ls [ secure ] (fun () ->
        let* () =
          fetch secure (Printf.sprintf "https://127.0.0.1:%d/a" ls.port)
        in
        fetch secure (Printf.sprintf "https://127.0.0.1:%d/b" ls.port))
  in
  print "== HTTP/2 over ocaml-tls: four at once";
  let h2 ~wake ~silence reqd =
    if (H2.Reqd.request reqd).target = "/silent" then silence ()
    else
      (* Later, so that the four are in progress at once. *)
      Lwt.async (fun () ->
          let* () = Lwt_unix.sleep 0.2 in
          respond2 reqd `OK
            ("HTTP/2, you asked for " ^ (H2.Reqd.request reqd).target);
          wake ();
          Lwt.return ())
  in
  let* l2 = listen ~tls:(server_tls [ "h2"; "http/1.1" ]) ~h2 handler in
  let u2 p = Printf.sprintf "https://127.0.0.1:%d%s" l2.port p in
  let secure2 = Httpc_lwt.create ~tls ~config () in
  let* () =
    counted l2 [ secure2 ] (fun () ->
        let lines = ref [] in
        let* () =
          Lwt_list.iter_p
            (fun p ->
              let* r =
                Httpc_lwt.send secure2
                  { meth = `GET; url = u2 p; headers = []; body = Empty }
              in
              let* line =
                match r with
                | Error e -> Lwt.return (C.error_to_string e)
                | Ok resp -> (
                    let* b = Httpc_lwt.Body.to_string resp.body in
                    match b with
                    | Ok body ->
                        Lwt.return (Printf.sprintf "%d %s" resp.status body)
                    | Error e -> Lwt.return ("body: " ^ C.error_to_string e))
              in
              lines := line :: !lines;
              Lwt.return ())
            [ "/1"; "/2"; "/3"; "/4" ]
        in
        (* Sorted: they end at about the same time. *)
        List.iter (print "%s") (List.sort compare !lines);
        Lwt.return ())
  in
  (* Two responses that come in the same read: the second is resolved
     before Lwt.pick, run after the first, cancels it, and Lwt.pick drops
     it. With [send], its body, which nobody reads, would hold the
     connection for ever; [with_response] releases it. *)
  print "== Lwt.pick over two responses that come together";
  let waiting = ref [] in
  let h2 ~wake ~silence:_ reqd =
    waiting := reqd :: !waiting;
    if List.length !waiting = 2 then (
      List.iter (fun r -> respond2 r `OK "both") !waiting;
      waiting := [];
      wake ())
  in
  let* l3 = listen ~tls:(server_tls [ "h2" ]) ~h2 handler in
  let picky = Httpc_lwt.create ~tls ~config () in
  let* () =
    Lwt_list.iter_s
      (fun i ->
        let one p =
          Httpc_lwt.with_response picky
            {
              meth = `GET;
              url = Printf.sprintf "https://127.0.0.1:%d/%s%d" l3.port p i;
              headers = [];
              body = Empty;
            }
            (fun resp -> Httpc_lwt.Body.to_string resp.body)
        in
        let* _ = Lwt.pick [ one "a"; one "b" ] in
        Lwt_unix.sleep 0.05)
      (List.init 20 Fun.id)
  in
  Httpc_lwt.close picky;
  let* () = Lwt_unix.sleep 0.3 in
  print "after close, open: %d" (Httpc_lwt.connections picky);
  print "== cleartext, local only: an address that is not local";
  let* () = fetch client "http://192.0.2.1:9/" in
  print "== HTTP/2: a timeout, then no answer to the PING";
  let pinging =
    Httpc_lwt.create ~tls ~config:{ config with ping_timeout = 0.5 } ()
  in
  let* () = fetch pinging (u2 "/before") in
  let* () = fetch ~timeout:0.3 pinging (u2 "/silent") in
  let* () = fetch pinging (u2 "/after") in
  print "connections opened: %d, open: %d" (Httpc_lwt.opened pinging)
    (Httpc_lwt.connections pinging);
  print "== through a SOCKS5 proxy, http and https";
  let* sr = socks_relay () in
  let socks =
    Httpc_lwt.create ~tls
      ~config:
        {
          config with
          proxy =
            Proxy
              {
                url = Printf.sprintf "socks5://127.0.0.1:%d" sr.socks_port;
                no_proxy = "";
              };
        }
      ()
  in
  let* () = fetch socks (url "/socks") in
  let* () = fetch socks (u2 "/socks") in
  let* () =
    fetch socks (Printf.sprintf "http://localhost:%d/resolved" l.port)
  in
  List.iter (print "the proxy got: %s") (List.rev sr.socks_requests);
  print "== the runner's resolver, for socks5://";
  let* a = Httpc_lwt.Runner.resolve { Httpc_lwt.Runner.tls = () } "127.0.0.1" in
  print "127.0.0.1: %s" (String.concat ", " (List.map Ipaddr.to_string a));
  let* a = Httpc_lwt.Runner.resolve { Httpc_lwt.Runner.tls = () } "localhost" in
  print "localhost has 127.0.0.1: %b"
    (List.mem (Ipaddr.of_string_exn "127.0.0.1") a);
  print "== large (>128 KiB) upload & iter_slices over HTTP/1.1 and HTTP/2";
  let big = String.init 150_000 (fun i -> Char.chr (65 + (i mod 26))) in
  let h1_big ~wake:_ ~close:_ reqd =
    let rb = H.Reqd.request_body reqd in
    let buf = Buffer.create 150_000 in
    let rec drain () =
      H.Body.Reader.schedule_read rb
        ~on_eof:(fun () -> respond reqd `OK (Buffer.contents buf))
        ~on_read:(fun bs ~off ~len ->
          Buffer.add_string buf (Bigstringaf.substring bs ~off ~len);
          drain ())
    in
    drain ()
  in
  let h2_big ~wake ~silence:_ reqd =
    let rb = H2.Reqd.request_body reqd in
    let buf = Buffer.create 150_000 in
    let rec drain () =
      H2.Body.Reader.schedule_read rb
        ~on_eof:(fun () ->
          respond2 reqd `OK (Buffer.contents buf);
          wake ())
        ~on_read:(fun bs ~off ~len ->
          Buffer.add_string buf (Bigstringaf.substring bs ~off ~len);
          drain ())
    in
    drain ()
  in
  let* lbig1 = listen h1_big in
  let* lbig2 = listen ~tls:(server_tls [ "h2" ]) ~h2:h2_big h1_big in
  let check_big label c url =
    let* r =
      Httpc_lwt.with_response c
        { meth = `POST; url; headers = []; body = String big } (fun resp ->
          let buf = Buffer.create 150_000 in
          let* res =
            Httpc_lwt.Body.iter_slices resp.body (fun { buf = b; off; len } ->
                Buffer.add_string buf (Bigstringaf.substring b ~off ~len))
          in
          Lwt.return (resp.status, res, Buffer.contents buf))
    in
    (match r with
    | Ok (st, Ok (), s) ->
        print "%s: %d len=%d match=%b" label st (String.length s) (s = big)
    | Ok (_, Error e, _) | Error e -> print "%s: %s" label (C.error_to_string e));
    Lwt.return ()
  in
  let* () =
    check_big "h1" client (Printf.sprintf "http://127.0.0.1:%d/echo" lbig1.port)
  in
  let* () =
    check_big "h2" secure2
      (Printf.sprintf "https://127.0.0.1:%d/echo" lbig2.port)
  in
  print "== HTTP CONNECT proxy and https:// proxy (TLS inside TLS)";
  let* p_http = connect_proxy () in
  let* p_https = connect_proxy ~tls:(server_tls [ "http/1.1" ]) () in
  let c_http_proxy =
    Httpc_lwt.create ~tls
      ~config:
        {
          config with
          proxy =
            Proxy
              {
                url = Printf.sprintf "http://127.0.0.1:%d" p_http;
                no_proxy = "";
              };
        }
      ()
  in
  let c_https_proxy =
    Httpc_lwt.create ~tls
      ~config:
        {
          config with
          proxy =
            Proxy
              {
                url = Printf.sprintf "https://127.0.0.1:%d" p_https;
                no_proxy = "";
              };
        }
      ()
  in
  let* () =
    fetch ~label:"http proxy h1: " c_http_proxy
      (Printf.sprintf "https://127.0.0.1:%d/via-http" ls.port)
  in
  let* () = fetch ~label:"http proxy h2: " c_http_proxy (u2 "/via-http") in
  let* () =
    fetch ~label:"https proxy h1: " c_https_proxy
      (Printf.sprintf "https://127.0.0.1:%d/via-https" ls.port)
  in
  let* () = fetch ~label:"https proxy h2: " c_https_proxy (u2 "/via-https") in
  List.iter Httpc_lwt.close [ c_http_proxy; c_https_proxy; socks ];
  List.iter Httpc_lwt.close [ client; capped; secure; secure2; pinging ];
  Lwt.return ()

let () =
  Lwt_main.run (main ());
  exit 0
