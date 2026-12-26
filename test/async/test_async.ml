(* Httpc_async on real sockets: the test server (Server) behind a TCP
   listener on 127.0.0.1. Reuse, the cap per host, interrupts (while
   waiting for the response, for a place, and for the body), a timeout,
   idle connections, ocaml-tls, HTTP/2, and a PING that gets no answer. *)

open Httpc_test_support
open Async_listener
module C = Httpc.Client
module H = Httpun

(* What [with_response]'s function returned, whatever it is. *)
let ok p = Deferred.map p ~f:Result.ok

let fetch ?timeout ?(print = print "%s") client url =
  let* r = Httpc_async.send client ?attempt_timeout:timeout `GET url in
  match r with
  | Error e ->
      print (C.error_to_string e);
      return ()
  | Ok resp -> (
      let* body = Httpc_async.Body.to_string resp.body in
      match body with
      | Ok body ->
          print (Printf.sprintf "%d %s" resp.status body);
          return ()
      | Error e ->
          print ("body: " ^ C.error_to_string e);
          return ())

let interrupted = function
  | `Ok () -> print "not interrupted"
  | `Interrupted -> print "interrupted"

let config =
  { C.default_config with idle_timeout = 2.; http2_idle_timeout = 2. }

(* [counted l clients f]: [f ()], then the connections the clients opened
   and those the listener accepted. *)
let counted ?(note = "") l clients f =
  let opened () =
    List.fold_left
      (fun n c -> n + (Httpc_async.stats c).Httpc.Client.opened)
      0 clients
  in
  let opened_before = opened () and accepted_before = l.accepted in
  let* () = f () in
  let opened = opened () - opened_before in
  let rec settle tries =
    if l.accepted - accepted_before < opened && tries > 0 then
      let* () = sleep 0.01 in
      settle (tries - 1)
    else return ()
  in
  let* () = settle 500 in
  print "connections opened: %d, accepted: %d%s" opened
    (l.accepted - accepted_before)
    note;
  return ()

let rec iter_s f = function
  | [] -> return ()
  | x :: rest ->
      let* () = f x in
      iter_s f rest

let iter_p f l = Deferred.all_unit (List.map f l)

let main () =
  let handler ~wake ~close:_ reqd =
    match (H.Reqd.request reqd).target with
    | "/slow" ->
        Deferred.don't_wait_for
          (let* () = sleep 1. in
           respond reqd `OK "slow";
           wake ();
           return ())
    | "/stream" ->
        (* The head and a first chunk, the rest a second later. *)
        let body =
          H.Reqd.respond_with_streaming reqd
            (H.Response.create
               ~headers:(H.Headers.of_list [ ("Content-Length", "11") ])
               `OK)
        in
        H.Body.Writer.write_string body "first";
        H.Body.Writer.flush body ignore;
        wake ();
        Deferred.don't_wait_for
          (let* () = sleep 1. in
           if not (H.Body.Writer.is_closed body) then (
             H.Body.Writer.write_string body " later";
             H.Body.Writer.close body);
           wake ();
           return ())
    | target -> respond reqd `OK ("you asked for " ^ target)
  in
  let* l = listen handler in
  let url path = Printf.sprintf "http://127.0.0.1:%d%s" l.port path in
  let client = Httpc_async.create ~config () in
  print "== three requests, one after the other";
  let* () =
    counted l [ client ] (fun () ->
        iter_s (fun p -> fetch client (url p)) [ "/a"; "/b"; "/c" ])
  in
  print "== four at once, at most two connections";
  let capped =
    Httpc_async.create ~config:{ config with max_connections = 2 } ()
  in
  let* () =
    counted l [ capped ] (fun () ->
        let lines = ref [] in
        let* () =
          iter_p
            (fun p ->
              fetch capped (url p) ~print:(fun line -> lines := line :: !lines))
            [ "/1"; "/2"; "/3"; "/4" ]
        in
        (* Sorted: Async runs them in no set order. *)
        List.iter (print "%s") (List.sort compare !lines);
        return ())
  in
  print "== a request interrupted while it waits for its response";
  let* () =
    counted ~note:" (the interrupted one closed)" l [ client ] (fun () ->
        let* r =
          Httpc_async.with_interrupt ~interrupt:(sleep 0.1) (fun () ->
              fetch client (url "/slow"))
        in
        interrupted r;
        fetch client (url "/after"))
  in
  print "== a request interrupted while it waits for a place";
  let single =
    Httpc_async.create ~config:{ config with max_connections = 1 } ()
  in
  let* () =
    counted l [ single ] (fun () ->
        let slow = fetch single (url "/slow") in
        let* r =
          Httpc_async.with_interrupt ~interrupt:(sleep 0.1) (fun () ->
              fetch single (url "/queued"))
        in
        interrupted r;
        print "open: %d" (Httpc_async.connections single);
        let* () = slow in
        fetch single (url "/next"))
  in
  print "== a body interrupted while it is read";
  let* () =
    counted ~note:" (the interrupted one closed)" l [ client ] (fun () ->
        let* r = Httpc_async.send client `GET (url "/stream") in
        let* () =
          match r with
          | Error e ->
              print "%s" (C.error_to_string e);
              return ()
          | Ok resp ->
              let* r =
                Httpc_async.with_interrupt ~interrupt:(sleep 0.2) (fun () ->
                    let* first = Httpc_async.Body.next resp.body in
                    (match first with
                    | Ok (Some s) -> print "%d %s" resp.status s
                    | Ok None -> print "%d, no body" resp.status
                    | Error e -> print "body: %s" (C.error_to_string e));
                    let* rest = Httpc_async.Body.to_string resp.body in
                    (match rest with
                    | Ok s -> print "then %S" s
                    | Error e -> print "body: %s" (C.error_to_string e));
                    return ())
              in
              interrupted r;
              let* next = Httpc_async.Body.next resp.body in
              (match next with
              | Ok None -> print "the body is over"
              | Ok (Some s) -> print "more: %S" s
              | Error e -> print "body: %s" (C.error_to_string e));
              return ()
        in
        fetch client (url "/after"))
  in
  print "== an interrupt already determined";
  let* r =
    Httpc_async.with_interrupt ~interrupt:(return ()) (fun () ->
        fetch client (url "/never"))
  in
  interrupted r;
  print "== an interrupt that comes too late";
  let* r =
    Httpc_async.with_interrupt ~interrupt:(sleep 0.5) (fun () ->
        fetch client (url "/quick"))
  in
  interrupted r;
  print "== a timeout";
  let* () = fetch ~timeout:0.1 client (url "/slow") in
  print "== idle connections close";
  let* () = fetch client (url "/idle") in
  print "open: %d" (Httpc_async.connections client);
  let* () = sleep 2.5 in
  print "open after 2.5 s: %d" (Httpc_async.connections client);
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
  let secure = Httpc_async.create ~tls ~config () in
  let* () =
    counted ls [ secure ] (fun () ->
        let* () =
          fetch secure (Printf.sprintf "https://127.0.0.1:%d/a" ls.port)
        in
        fetch secure (Printf.sprintf "https://127.0.0.1:%d/b" ls.port))
  in
  print "== HTTP/2 over ocaml-tls: four at once";
  let h2 ~wake ~silence reqd =
    match (H2.Reqd.request reqd).target with
    | "/silent" -> silence ()
    | target ->
        (* Later, so that the four are in progress at once; one second for
           the one to interrupt. *)
        Deferred.don't_wait_for
          (let* () = sleep (if target = "/slow" then 1. else 0.2) in
           respond2 reqd `OK ("HTTP/2, you asked for " ^ target);
           wake ();
           return ())
  in
  let* l2 = listen ~tls:(server_tls [ "h2"; "http/1.1" ]) ~h2 handler in
  let u2 p = Printf.sprintf "https://127.0.0.1:%d%s" l2.port p in
  let secure2 = Httpc_async.create ~tls ~config () in
  let* () =
    counted l2 [ secure2 ] (fun () ->
        let lines = ref [] in
        let* () =
          iter_p
            (fun p ->
              fetch secure2 (u2 p) ~print:(fun line -> lines := line :: !lines))
            [ "/1"; "/2"; "/3"; "/4" ]
        in
        (* Sorted: they end at about the same time. *)
        List.iter (print "%s") (List.sort compare !lines);
        return ())
  in
  print "== HTTP/2: a request interrupted, the connection kept";
  let* () =
    counted l2 [ secure2 ] (fun () ->
        let* r =
          Httpc_async.with_interrupt ~interrupt:(sleep 0.1) (fun () ->
              fetch secure2 (u2 "/slow"))
        in
        interrupted r;
        fetch secure2 (u2 "/after"))
  in
  print "== HTTP/2: the request that opened the connection interrupted";
  let shared = Httpc_async.create ~tls ~config () in
  let* () =
    counted l2 [ shared ] (fun () ->
        (* The first opens the connection, which both then use. *)
        let first =
          Httpc_async.with_interrupt ~interrupt:(sleep 0.1) (fun () ->
              fetch shared (u2 "/slow"))
        in
        let other = fetch shared (u2 "/slow") in
        let* r = first in
        interrupted r;
        let* () = other in
        (* The connection still writes: the PING after the interrupt, and
           this request. *)
        fetch shared (u2 "/after"))
  in
  print "== HTTP/2: a timeout, then no answer to the PING";
  let pinging =
    Httpc_async.create ~tls ~config:{ config with ping_timeout = 0.5 } ()
  in
  let* () = fetch pinging (u2 "/before") in
  let* () = fetch ~timeout:1.1 pinging (u2 "/silent") in
  let* () = fetch pinging (u2 "/after") in
  print "connections opened: %d, open: %d"
    (Httpc_async.stats pinging).Httpc.Client.opened
    (Httpc_async.connections pinging);
  print "== large (>128 KiB) upload & iter_slices (HTTP/1.1 and HTTP/2)";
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
      Httpc_async.with_response c ~body:(String big) `POST url (fun resp ->
          ok
            (let buf = Buffer.create 150_000 in
             let* res =
               Httpc_async.Body.iter_slices resp.body
                 (fun { buf = b; off; len } ->
                   Buffer.add_string buf (Bigstringaf.substring b ~off ~len))
             in
             return (resp.status, res, Buffer.contents buf)))
    in
    (match r with
    | Ok (st, Ok (), s) ->
        print "%s: %d len=%d match=%b" label st (String.length s) (s = big)
    | Ok (_, Error e, _) | Error e -> print "%s: %s" label (C.error_to_string e));
    return ()
  in
  let* () =
    check_big "h1" client (Printf.sprintf "http://127.0.0.1:%d/echo" lbig1.port)
  in
  let* () =
    check_big "h2" secure2
      (Printf.sprintf "https://127.0.0.1:%d/echo" lbig2.port)
  in
  print "== client certificates (HTTP/1.1 and HTTP/2)";
  let ok ~wake:_ ~close:_ reqd = respond reqd `OK "HTTP/1.1" in
  let h2_ok ~wake ~silence:_ reqd =
    respond2 reqd `OK "HTTP/2";
    wake ()
  in
  let* asking1 = listen ~tls:(Certs.asking [ "http/1.1" ]) ok in
  let* asking2 = listen ~tls:(Certs.asking [ "h2"; "http/1.1" ]) ~h2:h2_ok ok in
  let right = { C.chain = [ Certs.client_cert ]; key = Certs.client_key }
  and wrong =
    { C.chain = [ Certs.other_client_cert ]; key = Certs.other_client_key }
  in
  let show_cert c url =
    let* r = Httpc_async.send c `GET url in
    match r with
    | Error e ->
        print "err (sent=%b): %s" e.sent (C.error_to_string e);
        return ()
    | Ok resp -> (
        let* b = Httpc_async.Body.to_string resp.body in
        match b with
        | Ok s ->
            print "%d %s" resp.status s;
            return ()
        | Error e ->
            print "body: %s" (C.error_to_string e);
            return ())
  in
  let rec iter_s f = function
    | [] -> return ()
    | x :: xs ->
        let* () = f x in
        iter_s f xs
  in
  let* () =
    iter_s
      (fun (label, (l : listener)) ->
        iter_s
          (fun (which, certificate) ->
            print "%s, %s:" label which;
            let c = Httpc_async.create ~tls ?certificate ~config () in
            let* () =
              show_cert c (Printf.sprintf "https://127.0.0.1:%d/" l.port)
            in
            Httpc_async.close c;
            return ())
          [ ("right", Some right); ("none", None); ("wrong", Some wrong) ])
      [ ("HTTP/1.1", asking1); ("HTTP/2", asking2) ]
  in
  List.iter Httpc_async.close
    [ client; capped; single; secure; secure2; shared; pinging ];
  return ()

(* The runner's [catch_all] sees the failures, not the interrupts. *)
let test_catch_all () =
  let module R = Httpc_async.Runner in
  print "== catch_all, a failure and an interrupt";
  let try_ f =
    R.catch_all f (fun e -> return ("caught " ^ Printexc.to_string e))
  in
  let* r = try_ (fun () -> R.bind (R.yield ()) (fun () -> failwith "no")) in
  print "%s" r;
  let interrupt = Async_kernel.Clock_ns.after (Core.Time_ns.Span.of_sec 0.01) in
  let* r =
    Httpc_async.with_interrupt ~interrupt (fun () ->
        try_ (fun () -> R.wait (fun _ -> ignore)))
  in
  (match r with `Interrupted -> print "interrupted" | `Ok s -> print "%s" s);
  return ()

(* A failure after the timeout is dropped, one before it is raised. *)
let test_with_timeout () =
  print "== with_timeout, and a function that fails";
  let client = Httpc_async.create ~tls:C.No_tls () in
  let after s = Async_kernel.Clock_ns.after (Core.Time_ns.Span.of_sec s) in
  let run label d =
    let* r =
      Async_kernel.Monitor.try_with ~extract_exn:true (fun () ->
          Httpc_async.Io.with_timeout client 0.05 (fun () ->
              let* () = after d in
              failwith "no"))
    in
    print "%s: %s" label
      (match r with
      | Ok (`Ok ()) -> "ok"
      | Ok `Timeout -> "timeout"
      | Error e -> Printexc.to_string e);
    return ()
  in
  let* () = run "before" 0.001 in
  let* () = run "after" 0.1 in
  let* () = after 0.1 in
  print "still here";
  Httpc_async.close client;
  return ()

(* Post-fire protect cleanup and outer-interrupt vs inner with_timeout. *)
let test_interrupt_regressions () =
  let module R = Httpc_async.Runner in
  print "== interrupt regressions";
  let cleaned = ref false in
  let iv = Async_kernel.Ivar.create () in
  let* r1 =
    Httpc_async.with_interrupt ~interrupt:(Async_kernel.Ivar.read iv) (fun () ->
        Async_kernel.Ivar.fill_if_empty iv ();
        let* () = R.yield () in
        R.protect
          (fun () -> R.wait (fun _ -> ignore))
          ~finally:(fun () -> cleaned := true))
  in
  print "post-fire protect: %s cleaned=%b"
    (match r1 with `Interrupted -> "interrupted" | `Ok _ -> "ok")
    !cleaned;
  (* While the function waits for something else, it goes on: its finalizer
     comes at its end, or when a wait of the runner stops it. *)
  let elsewhere label after =
    let iv = Async_kernel.Ivar.create ()
    and own = Async_kernel.Ivar.create () in
    let log = ref [] in
    let say m = log := m :: !log in
    let result =
      Httpc_async.with_interrupt ~interrupt:(Async_kernel.Ivar.read iv)
        (fun () ->
          R.protect
            (fun () ->
              let* () = Async_kernel.Ivar.read own in
              say "goes on";
              after ())
            ~finally:(fun () -> say "finalizer"))
    in
    Async_kernel.Ivar.fill_if_empty iv ();
    let* () = sleep 0.01 in
    say "after the interrupt";
    Async_kernel.Ivar.fill_if_empty own ();
    let* r = result in
    print "%s: %s: %s" label
      (String.concat ", " (List.rev !log))
      (match r with `Interrupted -> "interrupted" | `Ok () -> "ok");
    return ()
  in
  let* () = elsewhere "waiting elsewhere, then the end" return in
  let* () =
    elsewhere "waiting elsewhere, then a wait" (fun () ->
        R.wait (fun _ -> ignore))
  in
  (* Concurrent branches under one interrupt: stopping one branch must not
     prematurely run another branch's protect finalizer while it still runs. *)
  let* () =
    let iv = Async_kernel.Ivar.create ()
    and own = Async_kernel.Ivar.create () in
    let log = ref [] in
    let say m = log := m :: !log in
    let result =
      Httpc_async.with_interrupt ~interrupt:(Async_kernel.Ivar.read iv)
        (fun () ->
          let a =
            R.protect
              (fun () ->
                let* () = Async_kernel.Ivar.read own in
                say "a continues";
                return ())
              ~finally:(fun () -> say "a finalizer")
          and b = R.wait (fun _ -> ignore) in
          let* (), () = Deferred.both a b in
          return ())
    in
    Async_kernel.Ivar.fill_if_empty iv ();
    let* () = sleep 0.01 in
    say "after interrupt";
    Async_kernel.Ivar.fill_if_empty own ();
    let* () = sleep 0.01 in
    let* r = result in
    print "concurrent branches: %s: %s"
      (String.concat ", " (List.rev !log))
      (match r with `Interrupted -> "interrupted" | `Ok () -> "ok");
    return ()
  in
  let client = Httpc_async.create ~tls:C.No_tls () in
  let outer = Async_kernel.Clock_ns.after (Core.Time_ns.Span.of_sec 0.01) in
  let* r2 =
    Httpc_async.with_interrupt ~interrupt:outer (fun () ->
        Httpc_async.Io.with_timeout client 1. (fun () ->
            R.wait (fun _ -> ignore)))
  in
  print "outer interrupt over with_timeout: %s"
    (match r2 with
    | `Interrupted -> "interrupted"
    | `Ok `Timeout -> "timeout"
    | `Ok (`Ok _) -> "ok");
  Httpc_async.close client;
  return ()

let () =
  Deferred.upon
    (let* () = main () in
     let* () = test_catch_all () in
     let* () = test_with_timeout () in
     test_interrupt_regressions ())
    (fun () -> Async_unix.Shutdown.shutdown 0);
  Core.never_returns (Async_unix.Scheduler.go ())
