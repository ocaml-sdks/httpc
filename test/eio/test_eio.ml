(* Httpc_eio on real sockets: the test server (Server) behind a TCP
   listener on 127.0.0.1. Reuse, the cap per host, cancellation of a
   fibre, a timeout, idle connections, ocaml-tls, and HTTP/2. *)

open Httpc_test_support
module C = Httpc.Client
module H = Httpun
open Listener

let fetch ?timeout ?(label = "") client url =
  match Httpc_eio.send client ?attempt_timeout:timeout `GET url with
  | Error e -> print "%s%s" label (C.error_to_string e)
  | Ok resp -> (
      match Httpc_eio.Body.to_string resp.body with
      | Ok body -> print "%s%d %s" label resp.status body
      | Error e -> print "%sbody: %s" label (C.error_to_string e))

let config =
  { C.default_config with idle_timeout = 2.; http2_idle_timeout = 2. }

(* The runner's scope, as [Httpc_eio.create] makes it. *)
let runner_scope ~sw ~(net : _ Eio.Net.t) ~(clock : _ Eio.Time.clock) =
  {
    Httpc_eio.Runner.tasks = Navette_eio_tasks.create sw;
    net :> [ `Generic ] Eio.Net.ty Eio.Resource.t;
    clock :> float Eio.Time.clock_ty Eio.Resource.t;
    tls = ();
  }

(* A domain ends once its threads have: those of the name lookups too. *)
let () =
  let ended = Atomic.make false in
  ignore
    (Thread.create
       (fun () ->
         let rec wait n =
           if not (Atomic.get ended) then
             if n = 0 then (
               print_endline "a domain that used the client does not end";
               Unix._exit 1)
             else (
               Thread.delay 0.1;
               wait (n - 1))
         in
         wait 200)
       ()
      : Thread.t);
  Domain.join
    (Domain.spawn (fun () ->
         Eio_main.run @@ fun env ->
         Eio.Switch.run @@ fun sw ->
         let client =
           Httpc_eio.create ~sw ~net:(Eio.Stdenv.net env)
             ~clock:(Eio.Stdenv.clock env) ()
         in
         (match Httpc_eio.request client `GET "http://localhost:1/" with
         | Ok _ -> print_endline "a domain: an answer"
         | Error _ -> print_endline "a domain: no connection");
         (* More than the threads there are, at once. *)
         let n = Atomic.make 0 in
         Eio.Fiber.all
           (List.init 100 (fun _ () ->
                Httpc_eio.in_thread (fun () ->
                    Thread.delay 0.001;
                    Atomic.incr n)));
         Printf.printf "a domain: %d functions run in threads\n%!"
           (Atomic.get n)));
  Atomic.set ended true;
  print_endline "a domain: ended"

let () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  let handler ~clock ~wake ~close:_ reqd =
    match (H.Reqd.request reqd).target with
    | "/slow" ->
        Eio.Fiber.fork ~sw (fun () ->
            Eio.Time.sleep clock 1.;
            respond reqd `OK "slow";
            wake ())
    | target -> respond reqd `OK ("you asked for " ^ target)
  in
  let l =
    match listen ~sw ~net ~clock handler with
    | l -> l
    | exception Eio.Io (Eio.Net.E (Connection_failure _), _) ->
        print "cannot listen: skipped";
        exit 0
  in
  let url path = Printf.sprintf "http://127.0.0.1:%d%s" l.port path in
  let client = Httpc_eio.create ~config ~sw ~net ~clock () in
  (* [counted l clients f]: [f ()], then the connections the clients opened
     and those [l] accepted meanwhile, once [l] has caught up (its fibre
     may accept a connection after the requests are done). *)
  let counted ?(note = "") l clients f =
    let opened () =
      List.fold_left
        (fun n c -> n + (Httpc_eio.stats c).Httpc.Client.opened)
        0 clients
    in
    let opened_before = opened () and accepted_before = l.accepted in
    f ();
    let opened = opened () - opened_before in
    let rec settle tries =
      if l.accepted - accepted_before < opened && tries > 0 then begin
        Eio.Time.sleep clock 0.01;
        settle (tries - 1)
      end
    in
    settle 500;
    print "connections opened: %d, accepted: %d%s" opened
      (l.accepted - accepted_before)
      note
  in
  print "== a timer cancelled after it went off";
  (let scope = runner_scope ~sw ~net ~clock in
   let cancel = Httpc_eio.Runner.timer scope 0.01 (fun () -> print "fired") in
   Eio.Time.sleep clock 0.05;
   match cancel () with
   | () -> print "cancelled: no effect"
   | exception e -> print "cancel raised %s" (Printexc.to_string e));
  print "== three requests, one after the other";
  counted l [ client ] (fun () ->
      List.iter (fun p -> fetch client (url p)) [ "/a"; "/b"; "/c" ]);

  (* 192.0.2.1 is of TEST-NET-1: refused before any connection. localhost
     may give ::1 first, where nothing listens, then 127.0.0.1. *)
  print "== cleartext, local only: an address that is not local";
  fetch client "http://192.0.2.1:9/";
  print "== localhost, by its name";
  let local = Httpc_eio.create ~config ~sw ~net ~clock () in
  fetch local (Printf.sprintf "http://localhost:%d/local" l.port);
  Httpc_eio.close local;

  print "== four at once, at most two connections";
  let capped =
    Httpc_eio.create
      ~config:{ config with max_connections = 2 }
      ~sw ~net ~clock ()
  in
  counted l [ capped ] (fun () ->
      Eio.Fiber.List.iter
        (fun p -> fetch capped (url p))
        [ "/1"; "/2"; "/3"; "/4" ]);

  (* The waiting request is cancelled, then the place frees before its
     fibre runs again: the place must not be lost. *)
  print "== a request cancelled just as a connection frees up";
  let one =
    Httpc_eio.create
      ~config:{ config with max_connections = 1; queue_timeout = 3. }
      ~sw ~net ~clock ()
  in
  (match Httpc_eio.send one `GET (url "/first") with
  | Error e -> print "first: %s" (C.error_to_string e)
  | Ok first ->
      Eio.Time.sleep clock 0.05;
      let waiting = ref None in
      Eio.Fiber.both
        (fun () ->
          try
            Eio.Cancel.sub (fun c ->
                waiting := Some c;
                fetch ~label:"second: " one (url "/second"))
          with Eio.Cancel.Cancelled _ -> print "second: cancelled")
        (fun () ->
          Eio.Fiber.yield ();
          Eio.Cancel.cancel (Option.get !waiting) Exit;
          match Httpc_eio.Body.to_string first.body with
          | Ok body -> print "first: %d %s" first.status body
          | Error e -> print "first: body: %s" (C.error_to_string e));
      fetch ~label:"third: " one (url "/third"));
  Httpc_eio.close one;

  print "== a request cancelled with its fibre";
  counted ~note:" (the cancelled one closed)" l [ client ] (fun () ->
      Eio.Fiber.first
        (fun () -> fetch client (url "/slow"))
        (fun () ->
          Eio.Time.sleep clock 0.1;
          print "cancelled");
      fetch client (url "/after"));

  print "== a timeout";
  fetch ~timeout:0.1 client (url "/slow");

  print "== idle connections close";
  fetch client (url "/idle");
  print "open: %d" (Httpc_eio.connections client);
  Eio.Time.sleep clock 2.5;
  print "open after 2.5 s: %d" (Httpc_eio.connections client);

  print "== https with ocaml-tls";
  let server_tls =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ Certs.cert ], Certs.key))
         ~alpn_protocols:[ "http/1.1" ] ())
  in
  let ls = listen ~sw ~net ~clock ~tls:server_tls handler in
  let authenticator =
    X509.Authenticator.chain_of_trust
      ~time:(fun () -> Some (Ptime_clock.now ()))
      [ Certs.ca ]
  in
  let secure =
    Httpc_eio.create ~tls:(Ocaml_tls authenticator) ~config ~sw ~net ~clock ()
  in
  (* The certificate names 127.0.0.1 too. *)
  counted ls [ secure ] (fun () ->
      fetch secure (Printf.sprintf "https://127.0.0.1:%d/a" ls.port);
      fetch secure (Printf.sprintf "https://127.0.0.1:%d/b" ls.port));
  print "== HTTP/2 over ocaml-tls: four at once";
  let server_tls2 =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ Certs.cert ], Certs.key))
         ~alpn_protocols:[ "h2"; "http/1.1" ] ())
  in
  let h2 ~wake ~silence reqd =
    if (H2.Reqd.request reqd).target = "/silent" then silence ()
    else
      (* The answer comes later, so that the four are in progress at once. *)
      Eio.Fiber.fork ~sw (fun () ->
          Eio.Time.sleep clock 0.2;
          let body = "HTTP/2, you asked for " ^ (H2.Reqd.request reqd).target in
          H2.Reqd.respond_with_string reqd
            (H2.Response.create
               ~headers:
                 (H2.Headers.of_list
                    [ ("content-length", string_of_int (String.length body)) ])
               `OK)
            body;
          wake ())
  in
  let l2 = listen ~sw ~net ~clock ~tls:server_tls2 ~h2 handler in
  let secure2 =
    Httpc_eio.create ~tls:(Ocaml_tls authenticator) ~config ~sw ~net ~clock ()
  in
  counted l2 [ secure2 ] (fun () ->
      (* Sorted: they end at about the same time. *)
      Eio.Fiber.List.map
        (fun p ->
          match
            Httpc_eio.send secure2 `GET
              (Printf.sprintf "https://127.0.0.1:%d%s" l2.port p)
          with
          | Error e -> C.error_to_string e
          | Ok resp -> (
              match Httpc_eio.Body.to_string resp.body with
              | Ok body -> Printf.sprintf "%d %s" resp.status body
              | Error e -> "body: " ^ C.error_to_string e))
        [ "/1"; "/2"; "/3"; "/4" ]
      |> List.sort compare
      |> List.iter (print "%s"));
  Httpc_eio.close client;
  Httpc_eio.close capped;
  Httpc_eio.close secure;
  print "== HTTP/2: a timeout, then no answer to the PING";
  let pinging =
    Httpc_eio.create ~tls:(Ocaml_tls authenticator)
      ~config:{ config with ping_timeout = 0.5 }
      ~sw ~net ~clock ()
  in
  let u p = Printf.sprintf "https://127.0.0.1:%d%s" l2.port p in
  fetch pinging (u "/before");
  fetch ~timeout:1.1 pinging (u "/silent");
  fetch pinging (u "/after");
  print "connections opened: %d, open: %d"
    (Httpc_eio.stats pinging).Httpc.Client.opened
    (Httpc_eio.connections pinging);
  Httpc_eio.close pinging;
  Httpc_eio.close secure2;
  print "== https through a proxy's tunnel, HTTP/1.1 and HTTP/2";
  let r = relay ~sw ~net in
  let proxied =
    Httpc_eio.create ~tls:(Ocaml_tls authenticator)
      ~config:
        {
          config with
          proxy =
            Proxy
              {
                url = Printf.sprintf "http://user:pw@127.0.0.1:%d" r.relay_port;
                no_proxy = "";
              };
        }
      ~sw ~net ~clock ()
  in
  fetch proxied (Printf.sprintf "https://127.0.0.1:%d/a" ls.port);
  fetch proxied (Printf.sprintf "https://127.0.0.1:%d/b" ls.port);
  fetch proxied (Printf.sprintf "https://127.0.0.1:%d/c" l2.port);
  List.iter
    (fun h ->
      (* The ports change from one run to the next. *)
      print "the proxy got: %S"
        (Str.global_replace (Str.regexp ":[0-9]+") ":<port>" h))
    (List.rev r.requests);
  print "connections opened: %d" (Httpc_eio.stats proxied).Httpc.Client.opened;
  Httpc_eio.close proxied;
  print "== a proxy that wants other credentials";
  r.deny <- true;
  let denied =
    Httpc_eio.create ~tls:(Ocaml_tls authenticator)
      ~config:
        {
          config with
          proxy =
            Proxy
              {
                url = Printf.sprintf "http://127.0.0.1:%d" r.relay_port;
                no_proxy = "";
              };
        }
      ~sw ~net ~clock ()
  in
  (match
     Httpc_eio.send denied `GET
       (Printf.sprintf "https://127.0.0.1:%d/d" ls.port)
   with
  | Error e ->
      print "%s"
        (Str.global_replace (Str.regexp ":[0-9]+") ":<port>"
           (C.error_to_string e))
  | Ok resp -> print "%d" resp.status);
  Httpc_eio.close denied;
  let no_ports s = Str.global_replace (Str.regexp ":[0-9]+") ":<port>" s in
  let fetch_no_ports client url =
    match Httpc_eio.send client `GET url with
    | Error e -> print "%s" (no_ports (C.error_to_string e))
    | Ok resp -> print "%d" resp.status
  in
  let proxied_by url =
    Httpc_eio.create ~tls:(Ocaml_tls authenticator)
      ~config:{ config with proxy = Proxy { url; no_proxy = "" } }
      ~sw ~net ~clock ()
  in
  print "== an https:// proxy: TLS inside TLS, and http in absolute form";
  let proxy_tls =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ Certs.proxy_cert ], Certs.proxy_key))
         ~alpn_protocols:[ "h2"; "http/1.1" ] ())
  in
  let tr = tls_relay ~sw ~net proxy_tls in
  let over_tls =
    proxied_by (Printf.sprintf "https://user:pw@127.0.0.1:%d" tr.relay_port)
  in
  fetch over_tls (Printf.sprintf "https://127.0.0.1:%d/a" ls.port);
  fetch over_tls (Printf.sprintf "https://127.0.0.1:%d/b" ls.port);
  fetch over_tls (Printf.sprintf "https://127.0.0.1:%d/c" l2.port);
  fetch over_tls (Printf.sprintf "http://127.0.0.1:%d/d" l.port);
  List.iter
    (fun h -> print "the proxy got: %S" (no_ports h))
    (List.rev tr.requests);
  print "connections opened: %d" (Httpc_eio.stats over_tls).Httpc.Client.opened;
  Httpc_eio.close over_tls;
  print "== a SOCKS5 proxy, with a user and a password";
  let sr = socks_relay ~auth:("user", "pw") ~sw ~net () in
  let socks =
    proxied_by (Printf.sprintf "socks5h://user:pw@127.0.0.1:%d" sr.socks_port)
  in
  fetch socks (Printf.sprintf "https://127.0.0.1:%d/a" ls.port);
  fetch socks (Printf.sprintf "https://127.0.0.1:%d/b" l2.port);
  fetch socks (Printf.sprintf "http://localhost:%d/c" l.port);
  sr.refuse <- 5;
  fetch_no_ports socks (Printf.sprintf "https://localhost:%d/refused" l2.port);
  List.iter (print "the proxy got: %s") (List.rev sr.socks_requests);
  print "connections opened: %d" (Httpc_eio.stats socks).Httpc.Client.opened;
  Httpc_eio.close socks;
  print "== a SOCKS5 proxy, the wrong password";
  let wrong =
    proxied_by (Printf.sprintf "socks5://user:nope@127.0.0.1:%d" sr.socks_port)
  in
  fetch_no_ports wrong (Printf.sprintf "https://127.0.0.1:%d/" ls.port);
  Httpc_eio.close wrong;
  print "== socks5://: the client resolves the host's name";
  let sr5 = socks_relay ~sw ~net () in
  let socks5 =
    proxied_by (Printf.sprintf "socks5://127.0.0.1:%d" sr5.socks_port)
  in
  fetch socks5 (Printf.sprintf "http://localhost:%d/resolved" l.port);
  List.iter (print "the proxy got: %s") (List.rev sr5.socks_requests);
  Httpc_eio.close socks5;
  print "== the runner's resolver, for socks5://";
  let scope = runner_scope ~sw ~net ~clock in
  print "127.0.0.1: %s"
    (String.concat ", "
       (List.map Ipaddr.to_string (Httpc_eio.Runner.resolve scope "127.0.0.1")));
  print "localhost has 127.0.0.1: %b"
    (List.mem
       (Ipaddr.of_string_exn "127.0.0.1")
       (Httpc_eio.Runner.resolve scope "localhost"));
  print "== client certificates";
  (* Servers that want a certificate signed by the clients' CA. *)
  let h2_ok ~wake ~silence:_ reqd =
    H2.Reqd.respond_with_string reqd
      (H2.Response.create
         ~headers:(H2.Headers.of_list [ ("content-length", "6") ])
         `OK)
      "HTTP/2";
    wake ()
  in
  let ok ~clock:_ ~wake:_ ~close:_ reqd = respond reqd `OK "HTTP/1.1" in
  let asking1 = listen ~sw ~net ~clock ~tls:(Certs.asking [ "http/1.1" ]) ok in
  let asking2 =
    listen ~sw ~net ~clock ~tls:(Certs.asking [ "h2"; "http/1.1" ]) ~h2:h2_ok ok
  in
  let asking12 =
    listen ~sw ~net ~clock
      ~tls:(Certs.asking ~version:(`TLS_1_2, `TLS_1_2) [ "http/1.1" ])
      ok
  in
  let with_certificate certificate =
    Httpc_eio.create ~tls:(Ocaml_tls authenticator) ?certificate ~config ~sw
      ~net ~clock ()
  in
  let right = Some { C.chain = [ Certs.client_cert ]; key = Certs.client_key }
  and wrong =
    Some { C.chain = [ Certs.other_client_cert ]; key = Certs.other_client_key }
  in
  let show client url =
    match Httpc_eio.send client `GET url with
    | Error e ->
        let m = C.error_to_string e in
        print "%s (sent: %b)"
          (match String.index_opt m '\n' with
          | Some i -> String.sub m 0 i
          | None -> m)
          e.sent
    | Ok resp -> (
        match Httpc_eio.Body.to_string resp.body with
        | Ok body -> print "%d %s" resp.status body
        | Error e -> print "body: %s" (C.error_to_string e))
  in
  List.iter
    (fun (label, (l : listener)) ->
      List.iter
        (fun (which, certificate) ->
          print "%s, %s:" label which;
          let c = with_certificate certificate in
          show c (Printf.sprintf "https://127.0.0.1:%d/" l.port);
          show c (Printf.sprintf "https://127.0.0.1:%d/" l.port);
          Httpc_eio.close c)
        [ ("the right one", right); ("none", None); ("another CA's", wrong) ])
    [
      ("HTTP/1.1, TLS 1.3", asking1);
      ("HTTP/2, TLS 1.3", asking2);
      ("HTTP/1.1, TLS 1.2", asking12);
    ];
  print "through a proxy's tunnel, the right one:";
  r.deny <- false;
  let tunnelled =
    Httpc_eio.create ~tls:(Ocaml_tls authenticator) ?certificate:right
      ~config:
        {
          config with
          proxy =
            Proxy
              {
                url = Printf.sprintf "http://127.0.0.1:%d" r.relay_port;
                no_proxy = "";
              };
        }
      ~sw ~net ~clock ()
  in
  show tunnelled (Printf.sprintf "https://127.0.0.1:%d/" asking1.port);
  show tunnelled (Printf.sprintf "https://127.0.0.1:%d/" asking2.port);
  Httpc_eio.close tunnelled;

  print "== a connection handed over after a 101, on a real socket";
  (* The server answers the head with a 101 and "hi", then sends back what
     it gets, in upper case, until the client closes. *)
  let socket =
    Eio.Net.listen ~sw ~backlog:4 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> port
    | _ -> assert false
  in
  let ended, set_ended = Eio.Promise.create () in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Net.accept_fork ~sw socket ~on_error:ignore (fun flow _ ->
          let b = Buffer.create 100 and c = Cstruct.create 1 in
          let rec head () =
            let n = Buffer.length b in
            if not (n >= 4 && Buffer.sub b (n - 4) 4 = "\r\n\r\n") then (
              ignore (Eio.Flow.single_read flow c : int);
              Buffer.add_char b (Cstruct.get_char c 0);
              head ())
          in
          head ();
          Eio.Flow.copy_string
            "HTTP/1.1 101 Switching Protocols\r\n\
             Upgrade: test\r\n\
             Connection: Upgrade\r\n\
             \r\n\
             hi"
            flow;
          let buf = Cstruct.create 4096 in
          let rec echo () =
            match Eio.Flow.single_read flow buf with
            | n ->
                Eio.Flow.copy_string
                  (String.uppercase_ascii (Cstruct.to_string ~len:n buf))
                  flow;
                echo ()
            | exception (End_of_file | Eio.Io _) ->
                Eio.Promise.resolve set_ended ()
          in
          echo ());
      Eio.Fiber.await_cancel ());
  let client = Httpc_eio.create ~config ~sw ~net ~clock () in
  let pooled = Httpc_eio.connections client in
  (match
     Httpc_eio.upgrade client ~protocol:"test" `GET
       (Printf.sprintf "ws://127.0.0.1:%d/chat" port)
   with
  | Error e -> print "upgrade: %s" (C.error_to_string e)
  | Ok (`Response resp) -> print "no switch: %d" resp.status
  | Ok (`Upgraded u) ->
      let expected = "hiONETWOTHREE" in
      let got = Buffer.create 100 in
      Eio.Fiber.both
        (fun () ->
          List.iter
            (fun s ->
              match Httpc_eio.Upgraded.write u s with
              | Ok () -> ()
              | Error e -> print "write: %s" (C.error_to_string e))
            [ "one"; "two"; "three" ])
        (fun () ->
          let rec read () =
            if Buffer.length got < String.length expected then
              match Httpc_eio.Upgraded.read u with
              | Ok (Some s) ->
                  Buffer.add_string got s;
                  read ()
              | Ok None -> print "read: the end, too soon"
              | Error e -> print "read: %s" (C.error_to_string e)
          in
          read ());
      print "read: %s" (Buffer.contents got);
      print "out of the pool: %b" (Httpc_eio.connections client = pooled);
      Httpc_eio.Upgraded.close u;
      Eio.Promise.await ended;
      print "the server saw the end");
  print "== ending the switch right after close, with ocaml-tls";
  (* A server that runs ocaml-tls itself, so as to tell TLS's close_notify
     from TCP's end. *)
  let socket =
    Eio.Net.listen ~sw ~backlog:4 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> port
    | _ -> assert false
  in
  let seen, saw = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Switch.run @@ fun sw ->
      let flow, _ = Eio.Net.accept ~sw socket in
      let send s = try Eio.Flow.copy_string s flow with Eio.Io _ -> () in
      let buf = Cstruct.create 4096 in
      let rec loop st =
        match Eio.Flow.single_read flow buf with
        | exception (End_of_file | Eio.Io _) -> "TCP's end, without TLS's"
        | n -> (
            match Tls.Engine.handle_tls st (Cstruct.to_string ~len:n buf) with
            | Error _ -> "a TLS error"
            | Ok (st, eof, `Response response, `Data data) ->
                Option.iter send response;
                let st =
                  match data with
                  | None -> st
                  | Some _ -> (
                      match
                        Tls.Engine.send_application_data st
                          [ "HTTP/1.1 200 OK\r\ncontent-length: 2\r\n\r\nok" ]
                      with
                      | Some (st, out) ->
                          send out;
                          st
                      | None -> st)
                in
                if eof = Some `Eof then "TLS's close_notify" else loop st)
      in
      Eio.Promise.resolve saw (loop (Tls.Engine.server server_tls)));
  Eio.Switch.run (fun sw ->
      let client =
        Httpc_eio.create ~tls:(Ocaml_tls authenticator) ~config ~sw ~net ~clock
          ()
      in
      fetch client (Printf.sprintf "https://127.0.0.1:%d/" port);
      Httpc_eio.close client);
  print "the server saw %s" (Eio.Promise.await seen);
  (* [getaddrinfo] may block for long: neither a timeout nor the end of a
     switch waits for its thread. *)
  print "== a call that blocks, in a thread";
  let blocked () = Unix.sleepf 5. in
  let quick label f =
    let t0 = Unix.gettimeofday () in
    let r = f () in
    print "%s: %s, at once: %b" label r (Unix.gettimeofday () -. t0 < 2.)
  in
  quick "a result" (fun () -> Httpc_eio.in_thread (fun () -> "done"));
  quick "a failure" (fun () ->
      match Httpc_eio.in_thread (fun () -> failwith "no") with
      | () -> "none"
      | exception Failure m -> m);
  quick "a timeout" (fun () ->
      match
        Eio.Time.with_timeout clock 0.05 (fun () ->
            Ok (Httpc_eio.in_thread blocked))
      with
      | Ok () -> "none"
      | Error `Timeout -> "timeout");
  quick "the end of a switch" (fun () ->
      Eio.Switch.run (fun sw ->
          Eio.Fiber.fork_daemon ~sw (fun () ->
              Httpc_eio.in_thread blocked;
              `Stop_daemon);
          Eio.Time.sleep clock 0.05);
      "ended");
  (* [release] may run in a timer or in the connection's fibre: it can close
     an Eio resource there. *)
  print "== release closes a file";
  let listen reply =
    let socket =
      Eio.Net.listen ~sw ~backlog:8 ~reuse_addr:true net
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
    in
    Eio.Fiber.fork_daemon ~sw (fun () ->
        while true do
          Eio.Net.accept_fork ~sw socket ~on_error:ignore (fun flow _ ->
              ignore (Eio.Flow.single_read flow (Cstruct.create 4096) : int);
              Eio.Flow.copy_string reply flow;
              Eio.Fiber.await_cancel ())
        done;
        `Stop_daemon);
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> port
    | `Unix _ -> assert false
  in
  let mute = listen ""
  and early = listen "HTTP/1.1 413 No\r\nContent-Length: 0\r\n\r\n" in
  let released label ?headers_timeout ?cancel port =
    let errors = ref 0 and closed = ref false in
    let client =
      Httpc_eio.create ~config
        ~on_error:(fun _ -> incr errors)
        ~sw ~net ~clock ()
    in
    let file =
      Eio.Path.open_in ~sw Eio.Path.(Eio.Stdenv.fs env / Sys.executable_name)
    in
    let release () =
      Eio.Resource.close file;
      closed := true
    in
    let first = ref true in
    let next () =
      if !first then (
        first := false;
        Some "piece")
      else Eio.Fiber.await_cancel ()
    in
    let send () =
      ignore
        (Httpc_eio.request client ?headers_timeout
           ~body:(Httpc_eio.stream ~release next)
           `POST
           (Printf.sprintf "http://127.0.0.1:%d/" port)
          : _ result)
    in
    (match cancel with
    | None -> send ()
    | Some d -> Eio.Fiber.first send (fun () -> Eio.Time.sleep clock d));
    print "%s: closed: %b, errors: %d" label !closed !errors;
    Httpc_eio.close client
  in
  released "a timeout" ~headers_timeout:0.1 mute;
  released "a cancellation" ~cancel:0.1 mute;
  released "an early response" early;
  released "no connection" 1;
  exit 0
