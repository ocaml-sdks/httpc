open Httpc_test_support
(* Httpc.Client on the virtual runner (Vrun): the pool, its queue and its
   limits, timeouts, cancellation, request bodies, errors, and both kinds
   of TLS. *)

module C = Httpc.Client
module Client = C.Make (Vrun)
module H = Httpun

let print fmt = Printf.printf (fmt ^^ "\n%!")
let ( let* ) = Vrun.bind

(* What [with_response]'s function returned, whatever it is. *)
let ok p =
  let* v = p in
  Vrun.return (Ok v)

let respond ?(headers = []) reqd status body =
  H.Reqd.respond_with_string reqd
    (H.Response.create
       ~headers:
         (H.Headers.of_list
            (("Content-Length", string_of_int (String.length body)) :: headers))
       status)
    body

(* Each connection gets a server; [handler] sees the connection's number. *)
let serve handler =
  let n = ref 0 in
  Vrun.hosts :=
    fun _ ->
      Vrun.Serve
        (fun () ->
          incr n;
          let conn = !n in
          let rec server =
            lazy
              (Server.create (fun reqd -> handler (Lazy.force server) conn reqd))
          in
          Lazy.force server)

let get ?timeout client url =
  Client.send client ?attempt_timeout:timeout `GET url

(* Sends a GET, reads its body, prints what happened. *)
let fetch ?timeout ?(label = "") client url =
  let* r = get ?timeout client url in
  match r with
  | Error e ->
      print "%s%s" label (C.error_to_string e);
      Vrun.return ()
  | Ok resp -> (
      let* body = Client.Body.to_string resp.body in
      match body with
      | Ok body ->
          print "%s%d %s (at %gs)" label resp.status body (Vrun.now ());
          Vrun.return ()
      | Error e ->
          print "%sbody: %s" label (C.error_to_string e);
          Vrun.return ())

(* Lets the tasks started so far run, so that they go first. *)
let tick () =
  Vrun.wait (fun k ->
      Vrun.after 0. k;
      ignore)

let show_exn = function
  | Vrun.Cancelled -> "cancelled"
  | e -> Printexc.to_string e

(* The counters other than [opened], when not 0. *)
let stats (s : C.stats) =
  String.concat ""
    (List.filter_map
       (fun (name, n) ->
         if n = 0 then None else Some (Printf.sprintf ", %s: %d" name n))
       [
         ("connect failures", s.connect_failures);
         ("failures", s.failures);
         ("retired", s.retired);
         ("goaways", s.goaways);
         ("requests", s.requests);
         ("reused", s.reused);
         ("sent again", s.sent_again);
         ("unanswered pings", s.unanswered_pings);
         ("idle pings", s.idle_pings);
         ("busy pings", s.busy_pings);
       ])

let test name ?(tls = C.No_tls) ?(config = C.default_config) f =
  print "== %s" name;
  Vrun.reset ();
  let client = Client.create ~tls ~config () in
  Vrun.run (fun () -> f client);
  Vrun.settle ();
  print "connections opened: %d, open: %d%s"
    (Client.stats client).Httpc.Client.opened
    (Client.connections client)
    (stats (Client.stats client))

let () =
  test "two requests, one after the other, reuse one connection" (fun client ->
      serve (fun _ conn reqd ->
          respond reqd `OK (Printf.sprintf "conn %d" conn));
      let* () = fetch client "http://example.test/a" in
      fetch client "http://example.test/b")

let () =
  test "three at once, at most two connections"
    ~config:{ C.default_config with max_connections = 2 } (fun client ->
      serve (fun _ conn reqd ->
          Vrun.after 1. (fun () ->
              respond reqd `OK (Printf.sprintf "conn %d" conn)));
      let done_ = ref 0 in
      let each label =
        Vrun.spawn () (fun () ->
            let* () = fetch ~label client "http://example.test/" in
            incr done_;
            Vrun.return ())
      in
      each "first: ";
      each "second: ";
      each "third: ";
      Vrun.wait (fun k ->
          let rec check () =
            if !done_ = 3 then k () else Vrun.after 0.1 check
          in
          check ();
          ignore))

let () =
  test "after close, new requests fail, and are not worth sending again"
    (fun client ->
      serve (fun _ conn reqd ->
          respond reqd `OK (Printf.sprintf "conn %d" conn));
      let* () = fetch client "http://example.test/a" in
      Client.close client;
      let* () = fetch client "http://example.test/b" in
      fetch client "http://example.test/c")

let () =
  test "an idle connection closes after idle_timeout" (fun client ->
      serve (fun _ _ reqd -> respond reqd `OK "ok");
      let* () = fetch client "http://example.test/" in
      print "open after the request: %d" (Client.connections client);
      Vrun.wait (fun k ->
          Vrun.after 31. k;
          ignore))

let () =
  test "requests that HTTP does not allow fail before a byte is written"
    (fun client ->
      let served = ref 0 in
      serve (fun _ _ reqd ->
          incr served;
          respond reqd `OK "ok");
      let send ~label ?(meth = `GET) ?(url = "http://example.test/")
          ?(headers = []) () =
        let* r = Client.send client ~headers meth url in
        (match r with
        | Error e ->
            print "%s: %s (sent: %b)" label (C.error_to_string e) e.sent
        | Ok resp -> print "%s: %d" label resp.status);
        match r with
        | Ok resp ->
            let* _ = Client.Body.to_string resp.body in
            Vrun.return ()
        | Error _ -> Vrun.return ()
      in
      let* () =
        send ~label:"a method with a space"
          ~meth:(`Other "GET /x HTTP/1.1\r\nX:") ()
      in
      let* () =
        send ~label:"a header value with CRLF"
          ~headers:[ ("X-a", "b\r\nX-b: c") ]
          ()
      in
      let* () =
        send ~label:"a header value with a NUL" ~headers:[ ("X-a", "b\x00") ] ()
      in
      let* () =
        send ~label:"a header name with a colon" ~headers:[ ("X-a:", "b") ] ()
      in
      let* () =
        send ~label:"a URL with a space" ~url:"http://example.test/a b" ()
      in
      let* () =
        send ~label:"a URL with CRLF in the path"
          ~url:"http://example.test/a\r\nX-b: c" ()
      in
      let* () =
        send ~label:"a URL with CRLF in the host"
          ~url:"http://example.test\r\nX-b: c/" ()
      in
      let* () =
        send ~label:"a port in hexadecimal" ~url:"http://example.test:0x50/" ()
      in
      let* () =
        send ~label:"a header value with bytes from 0x80, allowed"
          ~headers:[ ("X-a", "caf\xc3\xa9") ]
          ()
      in
      print "requests the server saw: %d" !served;
      Vrun.return ())

(* Random strings for the method, a header and the URL's path: the server
   sees exactly that request, or the request fails with nothing written. *)
let () =
  test "random request strings: exactly the request, or nothing sent"
    (fun client ->
      let seen = ref [] in
      serve (fun _ _ reqd ->
          seen := H.Reqd.request reqd :: !seen;
          respond reqd `OK "ok");
      (* Mostly bytes that HTTP allows, at times one it does not. *)
      let good = "aZ09-_:/?#%;" and bad = " \t\r\n\x00\x01\x7f\x80\xff" in
      (* A generator of its own (xorshift), since [Random] draws differently
         on OCaml 4.14 and 5, and the counts printed must not change. *)
      let int rng n =
        let x = !rng in
        let x = Int64.logxor x (Int64.shift_left x 13) in
        let x = Int64.logxor x (Int64.shift_right_logical x 7) in
        let x = Int64.logxor x (Int64.shift_left x 17) in
        rng := x;
        Int64.to_int (Int64.unsigned_rem x (Int64.of_int n))
      in
      let random rng =
        String.init (int rng 5) (fun _ ->
            let a = if int rng 12 = 0 then bad else good in
            a.[int rng (String.length a)])
      in
      let trim = String.trim in
      let problems = ref 0 and sent = ref 0 and refused = ref 0 in
      let rec go seed =
        if seed > 2000 then Vrun.return ()
        else
          let rng = ref (Int64.of_int ((seed * 2654435761) + 1)) in
          let meth = "G" ^ random rng in
          let name = "X" ^ random rng and value = random rng in
          let path = "/" ^ random rng in
          let before = List.length !seen in
          let* r =
            Client.send client
              ~headers:[ (name, value) ]
              (`Other meth)
              ("http://example.test" ^ path)
          in
          let after = List.length !seen in
          let problem m =
            incr problems;
            print "seed %d (%S %S %S: %S): %s" seed meth path name value m
          in
          let* () =
            match r with
            | Error e ->
                incr refused;
                if e.sent || after <> before then problem "bytes were sent";
                Vrun.return ()
            | Ok resp ->
                incr sent;
                (match !seen with
                | req :: _ when after = before + 1 ->
                    let target =
                      match String.index_opt path '#' with
                      | Some i -> String.sub path 0 i
                      | None -> path
                    in
                    let target = if target = "" then "/" else target in
                    if H.Method.to_string req.meth <> meth then
                      problem "another method";
                    if req.target <> target then problem "another target";
                    if
                      H.Headers.get_multi req.headers name <> [ trim value ]
                      && H.Headers.get_multi req.headers name <> [ value ]
                    then problem "another header"
                | _ -> problem "not exactly one request");
                let* _ = Client.Body.to_string resp.body in
                Vrun.return ()
          in
          go (seed + 1)
      in
      let* () = go 1 in
      print "sent %d, refused %d, %d problems" !sent !refused !problems;
      Vrun.return ())

let sleep d =
  Vrun.wait (fun k ->
      Vrun.after d k;
      ignore)

let () =
  test "Keep-Alive: timeout=5: the connection closes after 4 s idle"
    (fun client ->
      serve (fun _ conn reqd ->
          respond reqd `OK
            ~headers:[ ("Keep-Alive", "timeout=5, max=100") ]
            (Printf.sprintf "conn %d" conn));
      let* () = fetch client "http://example.test/" in
      let* () = sleep 3. in
      let* () = fetch client "http://example.test/" in
      let* () = sleep 4.5 in
      print "open after 4.5 s idle: %d" (Client.connections client);
      fetch client "http://example.test/")

let () =
  test "the connection used last takes the next request"
    ~config:{ C.default_config with max_connections = 2 } (fun client ->
      serve (fun _ conn reqd ->
          let d = if (H.Reqd.request reqd).target = "/long" then 10. else 1. in
          Vrun.after d (fun () ->
              respond reqd `OK (Printf.sprintf "conn %d" conn)));
      Vrun.spawn () (fun () ->
          fetch ~label:"long: " client "http://example.test/long");
      let* () = tick () in
      let* () = fetch ~label:"short: " client "http://example.test/a" in
      let* () = fetch ~label:"short: " client "http://example.test/b" in
      let* () = sleep 10. in
      (* conn 1 was freed last, at 10 s. *)
      fetch ~label:"next: " client "http://example.test/c")

(* A POST, whose body is the label. *)
let post ?idempotent ~label client url =
  let* r =
    Client.send client ?idempotent ~body:(Client.String label) `POST url
  in
  match r with
  | Error e ->
      print "%s: %s" label (C.error_to_string e);
      Vrun.return ()
  | Ok resp ->
      let* body = Client.Body.to_string resp.body in
      print "%s: %s (at %gs)" label
        (match body with Ok b -> b | Error e -> C.error_to_string e)
        (Vrun.now ());
      Vrun.return ()

let () =
  test "a POST reuses a connection used a moment ago, not an older one"
    (fun client ->
      serve (fun _ conn reqd ->
          respond reqd `OK (Printf.sprintf "conn %d" conn));
      let* () = fetch client "http://example.test/" in
      let* () = sleep 2. in
      let* () = post ~label:"POST 2 s later" client "http://example.test/" in
      let* () = sleep 10. in
      let* () = post ~label:"POST 10 s later" client "http://example.test/" in
      let* () = sleep 10. in
      post ~idempotent:true ~label:"POST said idempotent, 10 s later" client
        "http://example.test/")

let () =
  test "at the cap, an idle connection too old for a POST makes room"
    ~config:{ C.default_config with max_connections = 1 } (fun client ->
      serve (fun _ conn reqd ->
          respond reqd `OK (Printf.sprintf "conn %d" conn));
      let* () = fetch client "http://example.test/" in
      let* () = sleep 10. in
      post ~label:"POST" client "http://example.test/")

let () =
  test "a POST waiting for a new connection does not hold back a GET"
    ~config:{ C.default_config with max_connections = 2 } (fun client ->
      serve (fun _ conn reqd ->
          respond reqd `OK (Printf.sprintf "conn %d" conn));
      let server = !Vrun.hosts in
      (* New connections take 5 s to open. *)
      (Vrun.hosts :=
         fun host ->
           match server host with
           | Serve make when !Vrun.connects >= 2 -> Slow (5., make)
           | b -> b);
      let* () = fetch client "http://example.test/" in
      let* () = sleep 10. in
      let done_ = ref 0 in
      Vrun.spawn () (fun () ->
          let* () = post ~label:"POST" client "http://example.test/" in
          incr done_;
          Vrun.return ());
      Vrun.spawn () (fun () ->
          let* () = tick () in
          let* () =
            fetch ~label:"GET behind it: " client "http://example.test/"
          in
          incr done_;
          Vrun.return ());
      Vrun.wait (fun k ->
          let rec check () =
            if !done_ = 2 then k () else Vrun.after 0.1 check
          in
          check ();
          ignore))

let () =
  test "past its lifetime, a connection finishes its request, then closes"
    ~config:
      {
        C.default_config with
        idle_timeout = 1000.;
        http2_idle_timeout = 1000.;
        max_lifetime = 100.;
      } (fun client ->
      serve (fun _ conn reqd ->
          let d = if (H.Reqd.request reqd).target = "/long" then 30. else 0. in
          Vrun.after d (fun () ->
              respond reqd `OK (Printf.sprintf "conn %d" conn)));
      let* () = fetch client "http://example.test/" in
      let* () = sleep 80. in
      (* Retired between 90 s and 110 s, with this request in progress. *)
      let* () = fetch client "http://example.test/long" in
      let* () = sleep 10. in
      print "open at %gs: %d" (Vrun.now ()) (Client.connections client);
      fetch client "http://example.test/")

let () =
  test "the server closes an idle connection: the next request opens another"
    (fun client ->
      let servers = ref [] in
      serve (fun s _ reqd ->
          servers := s :: !servers;
          respond reqd `OK "ok");
      let* () = fetch client "http://example.test/" in
      List.iter Server.close !servers;
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 1. k;
            ignore)
      in
      print "open after the server's close: %d" (Client.connections client);
      fetch client "http://example.test/")

let () =
  test "connection refused" (fun client ->
      (Vrun.hosts := fun _ -> Vrun.Refuse);
      fetch client "http://example.test/")

let () =
  test "a host that does not answer: connect timeout" (fun client ->
      (Vrun.hosts := fun _ -> Vrun.Hang);
      let* () = fetch client "http://example.test/" in
      print "connection attempts stopped: %d" !Vrun.connects_stopped;
      Vrun.return ())

let () =
  test
    "a host that does not answer, with fail_fast: the next requests fail at \
     once"
    ~config:{ C.default_config with fail_fast = 10.; connect_timeout = 5. }
    (fun client ->
      (Vrun.hosts := fun _ -> Vrun.Hang);
      let* () = fetch client "http://example.test/" in
      print "at %gs" (Vrun.now ());
      let* () = fetch client "http://example.test/" in
      print "at %gs" (Vrun.now ());
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 10. k;
            ignore)
      in
      (* Past fail_fast: a new try, which the server answers. *)
      serve (fun _ conn reqd ->
          respond reqd `OK (Printf.sprintf "conn %d" conn));
      fetch client "http://example.test/")

let () =
  test "a slow response: timeout" (fun client ->
      serve (fun _ _ reqd -> Vrun.after 10. (fun () -> respond reqd `OK "late"));
      fetch ~timeout:5. client "http://example.test/")

let () =
  test "the wait for a connection is not in the timeout"
    ~config:{ C.default_config with max_connections = 1 } (fun client ->
      serve (fun _ _ reqd ->
          let path = (H.Reqd.request reqd).target in
          if path = "/slow" then
            Vrun.after 8. (fun () -> respond reqd `OK "slow")
          else respond reqd `OK "fast");
      let slow_done = ref false in
      Vrun.spawn () (fun () ->
          let* () = fetch ~label:"slow: " client "http://example.test/slow" in
          slow_done := true;
          Vrun.return ());
      let* () = tick () in
      fetch ~label:"queued, 5 s timeout: " ~timeout:5. client
        "http://example.test/fast")

let () =
  test "a request cancelled in the queue gives its place back"
    ~config:{ C.default_config with max_connections = 1 } (fun client ->
      serve (fun _ _ reqd -> Vrun.after 2. (fun () -> respond reqd `OK "ok"));
      Vrun.spawn () (fun () ->
          fetch ~label:"first: " client "http://example.test/1");
      let* () = tick () in
      let p = get client "http://example.test/2" in
      Vrun.after 1. (fun () ->
          print "cancelling the second, queued";
          Vrun.cancel p);
      Vrun.spawn () (fun () ->
          Vrun.catch
            (fun () ->
              let* _ = p in
              print "second: not cancelled?";
              Vrun.return ())
            (fun e ->
              print "second: %s" (show_exn e);
              Vrun.return ()));
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 1.5 k;
            ignore)
      in
      fetch ~label:"third: " client "http://example.test/3")

let () =
  test "a body cancelled while it arrives closes the connection" (fun client ->
      serve (fun _ _ reqd ->
          let w =
            H.Reqd.respond_with_streaming reqd
              (H.Response.create
                 ~headers:(H.Headers.of_list [ ("Content-Length", "10") ])
                 `OK)
          in
          H.Body.Writer.write_string w "hello";
          H.Body.Writer.flush w ignore);
      let* r = get client "http://example.test/" in
      match r with
      | Error e ->
          print "%s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp ->
          let* chunk = Client.Body.next resp.body in
          (match chunk with
          | Ok (Some s) -> print "first chunk: %s" s
          | _ -> print "no chunk?");
          let p = Client.Body.next resp.body in
          Vrun.after 1. (fun () -> Vrun.cancel p);
          Vrun.catch
            (fun () ->
              let* _ = p in
              Vrun.return ())
            (fun e ->
              print "next: %s" (show_exn e);
              Vrun.return ()))

let () =
  test "a streamed request body, chunked, with an empty chunk" (fun client ->
      serve (fun _ _ reqd ->
          let body = H.Reqd.request_body reqd in
          let b = Buffer.create 10 in
          let rec go () =
            H.Body.Reader.schedule_read body
              ~on_eof:(fun () ->
                respond reqd `OK
                  (Printf.sprintf "got %S, %s" (Buffer.contents b)
                     (Option.value ~default:"no length"
                        (H.Headers.get (H.Reqd.request reqd).headers
                           "transfer-encoding"))))
              ~on_read:(fun bs ~off ~len ->
                Buffer.add_string b (Bigstringaf.substring bs ~off ~len);
                go ())
          in
          go ());
      let chunks = ref [ "one, "; ""; "two, "; "three" ] in
      let next () =
        match !chunks with
        | [] -> Vrun.return None
        | c :: rest ->
            chunks := rest;
            let* () =
              Vrun.wait (fun k ->
                  Vrun.after 0.5 k;
                  ignore)
            in
            Vrun.return (Some c)
      in
      let* r =
        Client.send client
          ~body:(Client.Stream { length = None; next; release = ignore })
          `POST "http://example.test/"
      in
      match r with
      | Error e ->
          print "%s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp ->
          let* body = Client.Body.to_string resp.body in
          print "%d %s" resp.status
            (match body with Ok s -> s | Error e -> C.error_to_string e);
          Vrun.return ())

let () =
  test "a reused connection closed before the response: a GET goes again"
    (fun client ->
      serve (fun s conn reqd ->
          if (H.Reqd.request reqd).target = "/1" then respond reqd `OK "first"
          else if conn = 1 then Server.close s
          else respond reqd `OK (Printf.sprintf "sent again, conn %d" conn));
      let* () = fetch client "http://example.test/1" in
      fetch client "http://example.test/2")

let () =
  test "a reused connection closed before the response: a POST does not"
    (fun client ->
      serve (fun s conn reqd ->
          if (H.Reqd.request reqd).target = "/1" then respond reqd `OK "first"
          else if conn = 1 then Server.close s
          else respond reqd `OK (Printf.sprintf "sent again, conn %d" conn));
      let* () = fetch client "http://example.test/1" in
      let* r =
        Client.send client ~body:(Client.String "{}") `POST
          "http://example.test/2"
      in
      (match r with
      | Error e -> print "%s" (C.error_to_string e)
      | Ok _ -> print "a response?");
      Vrun.return ())

(* As a server that closes an idle connection does when a request comes at the
   same time: the reads fail. *)
let () =
  let resets label ?(first = true) ?(answer = "") meth =
    test label (fun client ->
        serve (fun s conn reqd ->
            if (H.Reqd.request reqd).target = "/1" then respond reqd `OK "first"
            else if conn = 1 then (
              if answer <> "" then Server.send s answer;
              Vrun.resets := [ s ])
            else respond reqd `OK (Printf.sprintf "sent again, conn %d" conn));
        let* () =
          if first then fetch client "http://example.test/1" else Vrun.return ()
        in
        let* r =
          Client.send client
            ~body:(if meth = `GET then Empty else String "{}")
            meth "http://example.test/2"
        in
        match r with
        | Error e ->
            print "%s, sent: %b" (C.error_to_string e) e.sent;
            Vrun.return ()
        | Ok resp ->
            let* body = Client.Body.to_string resp.body in
            print "%d %s" resp.status
              (match body with Ok s -> s | Error e -> C.error_to_string e);
            Vrun.return ())
  in
  resets "a reused connection reset before the response: a GET goes again" `GET;
  resets "a reused connection reset before the response: a POST does not" `POST;
  resets "a new connection reset before the response" ~first:false `GET;
  resets "a reused connection reset in the head of the response" `GET
    ~answer:"HTTP/1.1 200 O"

let () =
  test "a request body that fails" (fun client ->
      serve (fun _ _ _ -> ());
      let next () = Vrun.fail (Failure "the file went away") in
      let* r =
        Client.send client
          ~body:(Client.Stream { length = Some 10L; next; release = ignore })
          `PUT "http://example.test/"
      in
      (match r with
      | Error e -> print "%s" (C.error_to_string e)
      | Ok _ -> print "a response?");
      Vrun.return ())

(* A body of another length than announced: an error at once, as the
   server would wait for the rest, or take the extra bytes for the next
   request. *)
let () =
  List.iter
    (fun (name, chunks) ->
      test name (fun client ->
          serve (fun _ _ _ -> ());
          let chunks = ref chunks in
          let next () =
            match !chunks with
            | [] -> Vrun.return None
            | c :: rest ->
                chunks := rest;
                Vrun.return (Some c)
          in
          let* r =
            Client.send client
              ~body:
                (Client.Stream { length = Some 10L; next; release = ignore })
              `PUT "http://example.test/"
          in
          (match r with
          | Error e -> print "%s" (C.error_to_string e)
          | Ok _ -> print "a response?");
          Vrun.return ()))
    [
      ("a request body shorter than its length", [ "12345"; "678" ]);
      ("a request body longer than its length", [ "12345"; "678"; "9abc" ]);
    ]

(* An upload to a server that reads nothing: the writes wait. At the
   response's deadline the connection is aborted, and its socket closes,
   though a write is still in progress. *)
let () =
  test "an upload to a server that reads nothing"
    ~config:{ C.default_config with response_timeout = 1. } (fun client ->
      serve (fun _ _ _ -> ());
      Vrun.stall_writes := true;
      let* r =
        Client.send client
          ~body:(Client.String (String.make 100_000 'a'))
          `PUT "http://example.test/"
      in
      (match r with
      | Error e -> print "%s at %gs" (C.error_to_string e) (Vrun.now ())
      | Ok _ -> print "a response?");
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 5. k;
            ignore)
      in
      print "sockets closed: %b"
        (List.for_all (fun s -> s.Vrun.closed) !Vrun.sockets);
      Vrun.return ())

(* A POST waits for the only connection, busy with a request that lasts
   longer than [non_idempotent_reuse]: freed a moment ago, the connection
   is fresh enough, and the POST takes it. *)
let () =
  test "a POST queued behind a long request takes its connection"
    ~config:{ C.default_config with max_connections = 1 } (fun client ->
      serve (fun _ conn reqd ->
          let body = Printf.sprintf "conn %d" conn in
          if (H.Reqd.request reqd).meth = `GET then
            Vrun.after 6. (fun () -> respond reqd `OK body)
          else respond reqd `OK body);
      Vrun.spawn () (fun () ->
          fetch ~label:"GET: " client "http://example.test/");
      let* () = tick () in
      let* r =
        Client.send client ~body:(Client.String "data") `POST
          "http://example.test/"
      in
      match r with
      | Error e ->
          print "POST: %s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp ->
          let* b = Client.Body.to_string resp.body in
          print "POST: %d %s" resp.status
            (match b with Ok b -> b | Error e -> C.error_to_string e);
          Vrun.return ())

(* The request's body fails once the response's head has come: the
   response's body, still coming, ends with the request's error, at once
   rather than at its read timeout. *)
let () =
  test "a request body that fails after the response's head" (fun client ->
      serve (fun _ _ reqd ->
          let w =
            H.Reqd.respond_with_streaming reqd
              (H.Response.create
                 ~headers:
                   (H.Headers.of_list [ ("Transfer-Encoding", "chunked") ])
                 `OK)
          in
          H.Body.Writer.write_string w "first";
          H.Body.Writer.flush w ignore);
      let sent = ref false in
      let next () =
        if not !sent then (
          sent := true;
          Vrun.return (Some "start"))
        else
          let* () =
            Vrun.wait (fun k ->
                Vrun.after 1. k;
                ignore)
          in
          failwith "the source failed"
      in
      let* r =
        Client.send client
          ~body:(Client.Stream { length = None; next; release = ignore })
          `POST "http://example.test/"
      in
      match r with
      | Error e ->
          print "%s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp ->
          let rec read () =
            let* c = Client.Body.next resp.body in
            match c with
            | Ok (Some s) ->
                print "chunk %S at %gs" s (Vrun.now ());
                read ()
            | Ok None ->
                print "end at %gs" (Vrun.now ());
                Vrun.return ()
            | Error e ->
                print "error at %gs: %s" (Vrun.now ()) (C.error_to_string e);
                Vrun.return ()
          in
          read ())

let () =
  test "https without TLS configured" (fun client ->
      fetch client "https://example.test/")

let () =
  test "https with the runner's TLS" ~tls:C.Runner_tls (fun client ->
      serve (fun _ _ reqd -> respond reqd `OK "over the runner's TLS");
      fetch client "https://example.test/")

let server_tls =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:[ "http/1.1" ] ())

let authenticator =
  X509.Authenticator.chain_of_trust
    ~time:(fun () -> Some (Ptime_clock.now ()))
    [ Certs.ca ]

let () =
  test "https with ocaml-tls, twice on one connection"
    ~tls:(C.Ocaml_tls authenticator) (fun client ->
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               Server.create ~tls:server_tls (fun reqd ->
                   respond reqd `OK "over ocaml-tls")));
      let* () = fetch client "https://example.test/" in
      fetch client "https://example.test/")

(* Ocaml_tls_deferred: the authenticator is made at the first connection
   that needs TLS, and once; if it cannot be, the https requests fail, but
   not the http ones. Each response closes its connection. *)
let plain_and_tls () =
  Vrun.hosts :=
    fun (host, _) ->
      Vrun.Serve
        (fun () ->
          let close = [ ("Connection", "close") ] in
          if host = "plain.test" then
            Server.create (fun reqd ->
                respond ~headers:close reqd `OK "in clear")
          else
            Server.create ~tls:server_tls (fun reqd ->
                respond ~headers:close reqd `OK "over ocaml-tls"))

let () =
  let made = ref 0 in
  test "ocaml-tls deferred: made at the first https connection, once"
    ~tls:
      (C.Ocaml_tls_deferred
         (fun () ->
           incr made;
           Ok authenticator))
    (fun client ->
      plain_and_tls ();
      let* () = fetch client "http://plain.test/" in
      print "made: %d" !made;
      let* () = fetch client "https://example.test/" in
      let* () = fetch client "https://example.test/" in
      print "made: %d" !made;
      Vrun.return ())

let () =
  let made = ref 0 in
  test "ocaml-tls deferred: an error fails the https requests only"
    ~tls:
      (C.Ocaml_tls_deferred
         (fun () ->
           incr made;
           Error (`Msg "no CA certificates here")))
    (fun client ->
      plain_and_tls ();
      let* () = fetch client "http://plain.test/" in
      let* () = fetch client "https://example.test/" in
      let* () = fetch client "https://example.test/" in
      let* () = fetch client "http://plain.test/" in
      print "made: %d" !made;
      Vrun.return ())

(* Httpc.Ca: the certificates of the store and of SSL_CERT_DIR's
   directories, skipping what is not a certificate. *)
let ca_tls ~store =
  C.Ocaml_tls_deferred
    (Httpc.Ca.authenticator
       ~trust_anchors:(fun () -> store)
       ~now:(fun () -> Some (Ptime_clock.now ())))

let () =
  let dir = "ca-dir" and empty = "ca-empty" in
  List.iter
    (fun d -> if not (Sys.file_exists d) then Sys.mkdir d 0o755)
    [ dir; empty; Filename.concat dir "sub" ];
  let write name s =
    Out_channel.with_open_bin (Filename.concat dir name) (fun oc ->
        output_string oc s)
  in
  write "a-junk.pem"
    "-----BEGIN CERTIFICATE-----\nbm90IGEgY2VydA==\n-----END CERTIFICATE-----\n";
  write "b-ca.pem" (X509.Certificate.encode_pem Certs.ca);
  write "c-notes.txt" "not PEM at all";
  let no_store = Error (`Msg "no system store") in
  (* Separated as OpenSSL reads them: ; on Windows. *)
  let sep = if Sys.win32 then ";" else ":" in
  Unix.putenv "SSL_CERT_DIR" (empty ^ sep ^ dir);
  test "Httpc.Ca: SSL_CERT_DIR without a system store"
    ~tls:(ca_tls ~store:no_store) (fun client ->
      plain_and_tls ();
      fetch client "https://example.test/");
  test "Httpc.Ca: SSL_CERT_DIR and a store, other CAs"
    ~tls:
      (ca_tls
         ~store:
           (Ok (X509.Certificate.encode_pem (fst (Certs.make_ca "Other CA")))))
    (fun client ->
      plain_and_tls ();
      fetch client "https://example.test/");
  Unix.putenv "SSL_CERT_DIR" empty;
  test "Httpc.Ca: an empty SSL_CERT_DIR without a system store"
    ~tls:(ca_tls ~store:no_store) (fun client ->
      plain_and_tls ();
      fetch client "https://example.test/");
  Unix.putenv "SSL_CERT_DIR" "";
  test "Httpc.Ca: a store without the CA" ~tls:(ca_tls ~store:(Ok ""))
    (fun client ->
      plain_and_tls ();
      fetch client "https://example.test/");
  test "Httpc.Ca: the store's CA"
    ~tls:(ca_tls ~store:(Ok (X509.Certificate.encode_pem Certs.ca)))
    (fun client ->
      plain_and_tls ();
      fetch client "https://example.test/");
  test "Httpc.Ca: unclosed BEGIN marker does not skip following CA"
    ~tls:
      (ca_tls
         ~store:
           (Ok
              ("-----BEGIN CERTIFICATE-----\nmissing end\n"
              ^ X509.Certificate.encode_pem Certs.ca)))
    (fun client ->
      plain_and_tls ();
      fetch client "https://example.test/")

(* A server that gives TLS 1.3 tickets, and counts the connections that
   offer one it gave. *)
let tickets = Hashtbl.create 8
let resumed = ref 0

let server_tls_tickets =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:[ "http/1.1" ]
       ~ticket_cache:
         {
           lookup =
             (fun id ->
               let t = Hashtbl.find_opt tickets id in
               if t <> None then incr resumed;
               t);
           ticket_granted =
             (fun psk epoch ->
               Hashtbl.replace tickets psk.identifier (psk, epoch));
           lifetime = 300l;
           timestamp =
             (fun () -> Option.get (Ptime.of_float_s (1e9 +. Vrun.now ())));
         }
       ())

let () =
  test "https with ocaml-tls, sessions resumed" ~tls:(C.Ocaml_tls authenticator)
    (fun client ->
      (* Each connection closes after its request. *)
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               Server.create ~tls:server_tls_tickets (fun reqd ->
                   respond ~headers:[ ("Connection", "close") ] reqd `OK "ok")));
      let* () = fetch client "https://example.test/" in
      let* () = fetch client "https://example.test/" in
      let* () = fetch client "https://example.test/" in
      print "tickets given: %d, connections resumed: %d"
        (Hashtbl.length tickets) !resumed;
      Vrun.return ())

let () =
  test "https with ocaml-tls, a certificate for another name"
    ~tls:(C.Ocaml_tls authenticator) (fun client ->
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               Server.create ~tls:server_tls (fun reqd -> respond reqd `OK "")));
      let* r = get client "https://other.test/" in
      (match r with
      | Error e ->
          let m = C.error_to_string e in
          print "%s"
            (match String.index_opt m '\n' with
            | Some i -> String.sub m 0 i ^ " ..."
            | None -> m)
      | Ok _ -> print "a response?");
      Vrun.return ())

(* A server that accepts the connection, then closes it before it can
   carry a request: the request fails, rather than the pool open
   connection after connection. *)
let closing () =
  Vrun.hosts :=
    fun _ ->
      Vrun.Serve
        (fun () ->
          let s = Server.raw ignore in
          Server.close s;
          s)

let () =
  test "https with ocaml-tls, a server that closes during the handshake"
    ~tls:(C.Ocaml_tls authenticator) (fun client ->
      closing ();
      fetch client "https://example.test/")

(* TLS's closing message tells the end of a body that lasts until the
   connection's from a cut by someone on the path. *)
let () =
  let ends ~tls label close reply =
    test label
      ~tls:(if tls then C.Ocaml_tls authenticator else C.No_tls)
      (fun client ->
        (Vrun.hosts :=
           fun _ ->
             Vrun.Serve
               (fun () ->
                 let server = ref None in
                 let s =
                   Server.raw
                     ?tls:(if tls then Some server_tls else None)
                     (fun _ ->
                       let s = Option.get !server in
                       Server.send s reply;
                       close s)
                 in
                 server := Some s;
                 s));
        fetch client
          (if tls then "https://example.test/" else "http://example.test/"))
  in
  let until_close = "HTTP/1.1 200 OK\r\n\r\nsome" in
  let length = "HTTP/1.1 200 OK\r\nContent-Length: 4\r\n\r\nsome" in
  let chunks =
    "HTTP/1.1 200 OK\r\n\
     Transfer-Encoding: chunked\r\n\
     \r\n\
     4\r\n\
     some\r\n\
     0\r\n\
     \r\n"
  in
  ends ~tls:true "a body until the end, closed properly" Server.close_tls
    until_close;
  ends ~tls:true "a body until the end, cut" Server.close until_close;
  ends ~tls:false "a body until the end, in clear" Server.close until_close;
  ends ~tls:true "a body with a length, then a cut" Server.close length;
  ends ~tls:true "a chunked body, then a cut" Server.close chunks;
  ends ~tls:true "a cut before the response" Server.close ""

let () =
  test "bad URLs" (fun client ->
      let* () = fetch client "ftp://example.test/" in
      let* () = fetch client "example.test/?token=secret" in
      let* () = fetch client "http://example.test:99999/" in
      let* () = fetch client "http://a:b:80/" in
      let* () = fetch client "http://[::1/" in
      let* () = fetch client "http://[::1]x/" in
      let* () = fetch client "http://[]/" in
      fetch client "http://user:pw@example.test/")

(* HTTP/2 *)

let respond2 reqd status body =
  H2.Reqd.respond_with_string reqd
    (H2.Response.create
       ~headers:
         (H2.Headers.of_list
            [ ("content-length", string_of_int (String.length body)) ])
       status)
    body

(* Each connection gets an HTTP/2 server ([tls]: chosen by ALPN, with
   [h1] for HTTP/1.1); [handler] sees the connection's number. *)
let serve2 ?tls ?max_concurrent ?window ?(h1 = fun _ -> assert false) handler =
  let n = ref 0 in
  Vrun.hosts :=
    fun _ ->
      Vrun.Serve
        (fun () ->
          incr n;
          let conn = !n in
          let rec server =
            lazy
              (Server.create ?tls ?max_concurrent ?window
                 ~h2:(fun reqd -> handler (Lazy.force server) conn reqd)
                 h1)
          in
          Lazy.force server)

(* [n] requests at once, each fetched; returns once all are done. *)
let at_once ?timeout client urls =
  let done_ = ref 0 in
  List.iter
    (fun (label, url) ->
      Vrun.spawn () (fun () ->
          let* () = fetch ?timeout ~label client url in
          incr done_;
          Vrun.return ()))
    urls;
  Vrun.wait (fun k ->
      let rec check () =
        if !done_ = List.length urls then k () else Vrun.after 0.1 check
      in
      check ();
      ignore)

let numbered n =
  List.init n (fun i ->
      (Printf.sprintf "%d: " (i + 1), Printf.sprintf "https://example.test/%d" i))

let () =
  test "HTTP/2: eight at once on one connection" ~tls:C.Runner_tls
    (fun client ->
      serve2 (fun _ conn reqd ->
          Vrun.after 1. (fun () ->
              respond2 reqd `OK (Printf.sprintf "conn %d" conn)));
      at_once client (numbered 8))

let () =
  test "HTTP/2: the server takes two streams at once" ~tls:C.Runner_tls
    ~config:{ C.default_config with max_connections = 2 } (fun client ->
      serve2 ~max_concurrent:2 (fun _ conn reqd ->
          Vrun.after 1. (fun () ->
              respond2 reqd `OK (Printf.sprintf "conn %d" conn)));
      at_once client (numbered 6))

let server_tls2 =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:[ "h2"; "http/1.1" ] ())

let () =
  test "HTTP/2 through ALPN: one connection while the protocol is unknown"
    ~tls:(C.Ocaml_tls authenticator) (fun client ->
      serve2 ~tls:server_tls2 (fun _ conn reqd ->
          Vrun.after 1. (fun () ->
              respond2 reqd `OK (Printf.sprintf "HTTP/2, conn %d" conn)));
      at_once client (numbered 4))

let () =
  test "HTTP/1.1 through ALPN: then a connection for each request"
    ~tls:(C.Ocaml_tls authenticator) (fun client ->
      let n = ref 0 in
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               incr n;
               let conn = !n in
               Server.create ~tls:server_tls (fun reqd ->
                   Vrun.after 1. (fun () ->
                       respond reqd `OK
                         (Printf.sprintf "HTTP/1.1, conn %d" conn)))));
      at_once client (numbered 4))

let () =
  test "HTTP/2 not offered: HTTP/1.1" ~tls:C.Runner_tls
    ~config:{ C.default_config with protocols = [ `Http1 ] } (fun client ->
      serve2
        ~h1:(fun reqd -> respond reqd `OK "HTTP/1.1")
        (fun _ _ reqd -> respond2 reqd `OK "HTTP/2");
      fetch client "https://example.test/")

(* The protocols that the client speaks. *)
let h2_only = { C.default_config with protocols = [ `Http2 ] }

let fetch_sent client url =
  let* r = get client url in
  match r with
  | Error e ->
      print "%s%s" (C.error_to_string e)
        (if e.sent then "" else " [sent = false]");
      Vrun.return ()
  | Ok resp ->
      let* body = Client.Body.to_string resp.body in
      print "%d %s" resp.status
        (match body with Ok b -> b | Error e -> C.error_to_string e);
      Vrun.return ()

let show_alpn () =
  List.iter
    (fun (_, _, alpn) -> print "ALPN offered: %s" (String.concat ", " alpn))
    (List.rev !Vrun.tls_started)

let () =
  test "HTTP/2 only, the runner's TLS: a server that speaks it"
    ~tls:C.Runner_tls ~config:h2_only (fun client ->
      serve2
        ~h1:(fun reqd -> respond reqd `OK "HTTP/1.1")
        (fun _ conn reqd ->
          respond2 reqd `OK (Printf.sprintf "HTTP/2, conn %d" conn));
      let* () = fetch client "https://example.test/a" in
      let* () = fetch client "https://example.test/b" in
      show_alpn ();
      Vrun.return ())

let () =
  test "HTTP/2 only, the runner's TLS: a server that speaks HTTP/1.1 only"
    ~tls:C.Runner_tls ~config:h2_only (fun client ->
      serve (fun _ _ reqd -> respond reqd `OK "HTTP/1.1");
      fetch_sent client "https://example.test/")

let server_tls_h2 =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:[ "h2"; "http/1.1" ] ())

let server_tls_no_alpn =
  Result.get_ok
    (Tls.Config.server ~certificates:(`Single ([ Certs.cert ], Certs.key)) ())

let () =
  test "HTTP/2 only, ocaml-tls: a server that speaks it"
    ~tls:(C.Ocaml_tls authenticator) ~config:h2_only (fun client ->
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               Server.create ~tls:server_tls_h2
                 ~h2:(fun reqd -> respond2 reqd `OK "HTTP/2")
                 (fun reqd -> respond reqd `OK "HTTP/1.1")));
      fetch client "https://example.test/")

let () =
  test "HTTP/2 only, ocaml-tls: a server without ALPN"
    ~tls:(C.Ocaml_tls authenticator) ~config:h2_only (fun client ->
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               Server.create ~tls:server_tls_no_alpn (fun reqd ->
                   respond reqd `OK "HTTP/1.1")));
      fetch_sent client "https://example.test/")

let () =
  test "HTTP/2 in clear: from the first byte, one connection"
    ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
    (fun client ->
      serve2
        ~h1:(fun reqd -> respond reqd `OK "HTTP/1.1")
        (fun _ conn reqd ->
          respond2 reqd `OK (Printf.sprintf "HTTP/2, conn %d" conn));
      let* () = fetch client "http://example.test/a" in
      fetch client "http://example.test/b")

let () =
  test "gRPC's protocols: HTTP/2 over https and over http" ~tls:C.Runner_tls
    ~config:{ C.default_config with protocols = [ `Http2; `Http2_cleartext ] }
    (fun client ->
      serve2
        ~h1:(fun reqd -> respond reqd `OK "HTTP/1.1")
        (fun _ conn reqd ->
          respond2 reqd `OK (Printf.sprintf "HTTP/2, conn %d" conn));
      let* () = fetch client "https://example.test/" in
      fetch client "http://example.test/")

let () =
  test "schemes that none of the protocols carries" ~tls:C.Runner_tls
    ~config:h2_only (fun client ->
      let* () = fetch_sent client "http://example.test/" in
      let* r =
        Client.upgrade client ~protocol:"websocket" `GET "wss://example.test/"
      in
      (match r with
      | Error e -> print "upgrade: %s" (C.error_to_string e)
      | Ok _ -> print "upgrade: went");
      Vrun.return ())

let () =
  test "https, HTTP/2 in clear only" ~tls:C.Runner_tls
    ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
    (fun client -> fetch_sent client "https://example.test/")

let () =
  print "== no protocol at all";
  match
    Client.create ~tls:C.No_tls
      ~config:{ C.default_config with protocols = [] }
      ()
  with
  | _ -> print "made"
  | exception Invalid_argument m -> print "Invalid_argument: %s" m

let () =
  test "HTTP/2: a timeout resets its stream, not the connection"
    ~tls:C.Runner_tls (fun client ->
      (* The server answers the PING that follows the timeout. *)
      serve2 (fun _ conn reqd ->
          match (H2.Reqd.request reqd).target with
          | "/slow" -> ()
          | _ -> respond2 reqd `OK (Printf.sprintf "conn %d" conn));
      let* () = fetch ~timeout:1. client "https://example.test/slow" in
      fetch client "https://example.test/fast")

let () =
  test "HTTP/2: a timeout, then no answer to the PING: a new connection"
    ~tls:C.Runner_tls (fun client ->
      serve2 (fun server conn reqd ->
          match (H2.Reqd.request reqd).target with
          | "/hang" -> ()
          | "/slow" ->
              (* The server, or the network, is gone from now on. *)
              server.silent <- true
          | _ -> respond2 reqd `OK (Printf.sprintf "conn %d" conn));
      Vrun.spawn () (fun () ->
          fetch ~label:"in progress: " client "https://example.test/hang");
      let* () = tick () in
      let* () =
        fetch ~label:"timed out: " ~timeout:1. client
          "https://example.test/slow"
      in
      print "at %gs" (Vrun.now ());
      fetch ~label:"next: " client "https://example.test/next")

let () =
  test "HTTP/2: no answer to the PING, a whole response not read yet stands"
    ~tls:C.Runner_tls (fun client ->
      serve2 (fun server _conn reqd ->
          match (H2.Reqd.request reqd).target with
          | "/slow" ->
              (* The server, or the network, is gone from now on. *)
              server.silent <- true
          | _ -> respond2 reqd `OK "whole");
      let* r = get client "https://example.test/whole" in
      let* () =
        fetch ~label:"timed out: " ~timeout:1. client
          "https://example.test/slow"
      in
      let* () = sleep 10. in
      print "at %gs" (Vrun.now ());
      match r with
      | Error e ->
          print "whole: %s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp -> (
          let* body = Client.Body.to_string resp.body in
          match body with
          | Ok b ->
              print "whole, read now: %d %s" resp.status b;
              Vrun.return ()
          | Error e ->
              print "whole, read now: body: %s" (C.error_to_string e);
              Vrun.return ()))

let () =
  test "HTTP/2: a timeout, then GOAWAY instead of the PING's answer"
    ~tls:C.Runner_tls (fun client ->
      serve2 (fun server conn reqd ->
          match (H2.Reqd.request reqd).target with
          | "/first" ->
              Vrun.after 8. (fun () -> respond2 reqd `OK "the first, answered")
          | "/slow" ->
              (* Silent for a while, then going away. *)
              server.silent <- true;
              Vrun.after 2. (fun () ->
                  server.silent <- false;
                  Server.inject server (Server.goaway ~last:3 ~code:0))
          | _ -> respond2 reqd `OK (Printf.sprintf "conn %d" conn));
      Vrun.spawn () (fun () ->
          fetch ~label:"first: " client "https://example.test/first");
      let* () = tick () in
      let* () =
        fetch ~label:"timed out: " ~timeout:1. client
          "https://example.test/slow"
      in
      let* () = fetch ~label:"next: " client "https://example.test/next" in
      Vrun.wait (fun k ->
          Vrun.after 10. k;
          ignore))

let () =
  test "HTTP/2: idle for 25 s, a PING at 20 s, the connection reused"
    ~tls:C.Runner_tls (fun client ->
      serve2 (fun _ conn reqd ->
          respond2 reqd `OK (Printf.sprintf "conn %d" conn));
      let* () = fetch client "https://example.test/a" in
      let* () = sleep 25. in
      fetch client "https://example.test/b")

let () =
  test "HTTP/2: idle, PINGs at 20, 50 and 80 s, closed at 90 s"
    ~tls:C.Runner_tls (fun client ->
      serve2 (fun _ conn reqd ->
          respond2 reqd `OK (Printf.sprintf "conn %d" conn));
      let* () = fetch client "https://example.test/a" in
      let* () = sleep 89. in
      print "at %gs: %d open" (Vrun.now ()) (Client.connections client);
      let* () = sleep 2. in
      print "at %gs: %d open" (Vrun.now ()) (Client.connections client);
      Vrun.return ())

let () =
  test "HTTP/2: idle, the server gone: the PING finds it before a request"
    ~tls:C.Runner_tls (fun client ->
      serve2 (fun server conn reqd ->
          respond2 reqd `OK (Printf.sprintf "conn %d" conn);
          (* The server, or the network, is gone after this response. *)
          if conn = 1 then Vrun.after 1. (fun () -> server.silent <- true));
      let* () = fetch client "https://example.test/a" in
      let* () = sleep 30. in
      print "at %gs: %d open" (Vrun.now ()) (Client.connections client);
      fetch client "https://example.test/b")

let () =
  test "HTTP/2: a request cancelled, then no answer to the PING"
    ~tls:C.Runner_tls (fun client ->
      serve2 (fun server conn reqd ->
          match (H2.Reqd.request reqd).target with
          | "/slow" -> server.silent <- true
          | _ -> respond2 reqd `OK (Printf.sprintf "conn %d" conn));
      let p = get client "https://example.test/slow" in
      Vrun.after 1. (fun () ->
          print "cancelled";
          Vrun.cancel p);
      let* () =
        Vrun.catch
          (fun () ->
            let* _ = p in
            Vrun.return ())
          (fun e ->
            print "slow: %s" (show_exn e);
            Vrun.return ())
      in
      fetch ~label:"next: " client "https://example.test/next")

let () =
  test "HTTP/2: a body given up resets its stream, not the connection"
    ~tls:C.Runner_tls (fun client ->
      serve2 (fun _ conn reqd ->
          match (H2.Reqd.request reqd).target with
          | "/big" -> respond2 reqd `OK (String.make 100_000 'x')
          | _ -> respond2 reqd `OK (Printf.sprintf "conn %d" conn));
      let* r = get client "https://example.test/big" in
      (match r with
      | Ok resp ->
          print "big: %d, given up" resp.status;
          Client.Body.abort resp.body
      | Error e -> print "%s" (C.error_to_string e));
      fetch client "https://example.test/after")

let () =
  test "HTTP/2: after GOAWAY, a new connection" ~tls:C.Runner_tls (fun client ->
      serve2 (fun server conn reqd ->
          respond2 reqd `OK (Printf.sprintf "conn %d" conn);
          Server.inject server (Server.goaway ~last:1 ~code:0));
      let* () = fetch client "https://example.test/a" in
      let* () = tick () in
      fetch client "https://example.test/b")

let () =
  test "HTTP/2: a stream refused, sent again once" ~tls:C.Runner_tls
    (fun client ->
      (* The client's streams: 1, 3... *)
      let streams = ref 0 in
      serve2 (fun server _ reqd ->
          ignore reqd;
          incr streams;
          Server.inject server
            (Server.rst_stream ~stream:((2 * !streams) - 1) ~code:7));
      let* r = get client "https://example.test/" in
      (match r with
      | Error e ->
          print "%s (sent: %b), streams: %d" (C.error_to_string e) e.sent
            !streams
      | Ok _ -> print "a response?");
      Vrun.return ())

let () =
  test "HTTP/2: the server closes the connection" ~tls:C.Runner_tls
    (fun client ->
      serve2 (fun server conn reqd ->
          respond2 reqd `OK (Printf.sprintf "conn %d" conn);
          Vrun.after 1. (fun () -> Server.close server));
      let* () = fetch client "https://example.test/a" in
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 2. k;
            ignore)
      in
      fetch client "https://example.test/b")

let () =
  test "https to a host that hangs: three at once fail together"
    ~tls:C.Runner_tls ~config:{ C.default_config with connect_timeout = 5. }
    (fun client ->
      (Vrun.hosts := fun _ -> Vrun.Hang);
      let* () = at_once client (numbered 3) in
      print "all failed at %gs" (Vrun.now ());
      Vrun.return ())

let () =
  test "HTTP/1.1: an early answer to a streamed body, then a request"
    ~config:{ C.default_config with max_connections = 1 } (fun client ->
      serve (fun _ conn reqd ->
          respond reqd `Unauthorized (Printf.sprintf "no, conn %d" conn));
      let chunks = ref 10 in
      let next () =
        if !chunks = 0 then Vrun.return None
        else (
          decr chunks;
          let* () =
            Vrun.wait (fun k ->
                Vrun.after 0.5 k;
                ignore)
          in
          Vrun.return (Some (String.make 1000 'x')))
      in
      let* r =
        Client.send client
          ~body:
            (Client.Stream { length = Some 10_000L; next; release = ignore })
          `PUT "http://example.test/up"
      in
      let* () =
        match r with
        | Error e ->
            print "%s" (C.error_to_string e);
            Vrun.return ()
        | Ok resp ->
            let* body = Client.Body.to_string resp.body in
            print "%d %s" resp.status
              (match body with Ok s -> s | Error e -> C.error_to_string e);
            Vrun.return ()
      in
      fetch client "http://example.test/after")

let () =
  test "HTTP/2: GOAWAY refuses the streams after its last, sent again"
    ~tls:C.Runner_tls (fun client ->
      serve2 (fun server conn reqd ->
          match (H2.Reqd.request reqd).target with
          | "/0" ->
              Vrun.after 1. (fun () ->
                  Server.inject server (Server.goaway ~last:1 ~code:0);
                  respond2 reqd `OK "the first, answered")
          | _ ->
              (* Sent again, on a new connection. *)
              if conn > 1 then
                respond2 reqd `OK (Printf.sprintf "sent again, conn %d" conn));
      let* () =
        at_once client
          [
            ("1: ", "https://example.test/0"); ("2: ", "https://example.test/1");
          ]
      in
      Vrun.return ())

let () =
  test "HTTP/2: GOAWAY with an error, then the stream sent again"
    ~tls:C.Runner_tls (fun client ->
      serve2 (fun server conn reqd ->
          match (H2.Reqd.request reqd).target with
          | "/0" ->
              Vrun.after 1. (fun () ->
                  Server.inject server (Server.goaway ~last:1 ~code:2))
          | _ ->
              (* Sent again, on a new connection. *)
              if conn > 1 then
                respond2 reqd `OK (Printf.sprintf "sent again, conn %d" conn));
      at_once client
        [ ("1: ", "https://example.test/0"); ("2: ", "https://example.test/1") ])

(* The server sends no more than the window until the body is read; another
   request on the connection goes on meanwhile. *)
let () =
  let size = 6_000_000 in
  List.iter
    (fun window ->
      test
        (Printf.sprintf "HTTP/2: a body not read, with a window of %d" window)
        ~tls:C.Runner_tls
        ~config:{ C.default_config with http2_stream_window = window }
        (fun client ->
          let server = ref None in
          let sent () = (Option.get !server : Server.t).sent in
          serve2 (fun s _ reqd ->
              server := Some s;
              match (H2.Reqd.request reqd).target with
              | "/big" -> respond2 reqd `OK (String.make size 'x')
              | _ -> respond2 reqd `OK "small");
          let* r = get client "https://example.test/big" in
          match r with
          | Error e ->
              print "%s" (C.error_to_string e);
              Vrun.return ()
          | Ok resp ->
              let* () = tick () in
              let n = sent () in
              (* The frames' headers, 9 bytes for 16 KiB, come on top. *)
              print "the server sent the window, and little more: %b"
                (n >= window && n < window + (window / 1000) + 1000);
              let* () = fetch client "https://example.test/small" in
              let* b = Client.Body.to_string resp.body in
              (match b with
              | Ok b -> print "then all of it: %b" (String.length b = size)
              | Error e -> print "body: %s" (C.error_to_string e));
              Vrun.return ()))
    [ 65535; 1024 * 1024; C.default_config.http2_stream_window ]

let () =
  test "HTTP/2: the largest window" ~tls:C.Runner_tls
    ~config:
      { C.default_config with http2_stream_window = Int32.to_int Int32.max_int }
    (fun client ->
      serve2 (fun _ _ reqd -> respond2 reqd `OK "ok");
      fetch client "https://example.test/")

let () =
  test "HTTP/2: a streamed body larger than the stream's window"
    ~tls:C.Runner_tls (fun client ->
      serve2 (fun _ _ reqd ->
          let body = H2.Reqd.request_body reqd in
          let n = ref 0 in
          let rec go () =
            H2.Body.Reader.schedule_read body
              ~on_eof:(fun () ->
                respond2 reqd `OK (Printf.sprintf "got %d bytes" !n))
              ~on_read:(fun _ ~off:_ ~len ->
                n := !n + len;
                go ())
          in
          go ());
      let chunks = ref 20 in
      let next () =
        if !chunks = 0 then Vrun.return None
        else (
          decr chunks;
          Vrun.return (Some (String.make 10_000 'x')))
      in
      let* r =
        Client.send client
          ~body:(Client.Stream { length = None; next; release = ignore })
          `PUT "https://example.test/up"
      in
      match r with
      | Error e ->
          print "%s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp ->
          let* body = Client.Body.to_string resp.body in
          print "%d %s" resp.status
            (match body with Ok s -> s | Error e -> C.error_to_string e);
          Vrun.return ())

(* The default timeouts: [response_timeout] and [read_timeout], 60 s. *)

(* Sends a PUT whose body comes in [chunks] pieces of [size] bytes, one
   every [every] seconds; prints what happened. *)
let upload ?(label = "") client url ~chunks ~size ~every =
  let left = ref chunks in
  let next () =
    if !left = 0 then Vrun.return None
    else (
      decr left;
      let* () =
        Vrun.wait (fun k ->
            Vrun.after every k;
            ignore)
      in
      Vrun.return (Some (String.make size 'x')))
  in
  let* r =
    Client.send client
      ~body:
        (Client.Stream
           {
             length = Some (Int64.of_int (chunks * size));
             next;
             release = ignore;
           })
      `PUT url
  in
  match r with
  | Error e ->
      print "%s%s (at %gs)" label (C.error_to_string e) (Vrun.now ());
      Vrun.return ()
  | Ok resp ->
      let* body = Client.Body.to_string resp.body in
      print "%s%d %s (at %gs)" label resp.status
        (match body with Ok s -> s | Error e -> C.error_to_string e)
        (Vrun.now ());
      Vrun.return ()

(* Reads the request's body to its end, then answers with its length. *)
let respond_after_body reqd =
  let body = H.Reqd.request_body reqd in
  let n = ref 0 in
  let rec read () =
    H.Body.Reader.schedule_read body
      ~on_eof:(fun () -> respond reqd `OK (Printf.sprintf "%d bytes" !n))
      ~on_read:(fun _ ~off:_ ~len ->
        n := !n + len;
        read ())
  in
  read ()

let () =
  test "no answer: the request fails after 60 s" (fun client ->
      serve (fun _ _ _ -> ());
      let* () = fetch client "http://example.test/" in
      print "at %gs" (Vrun.now ());
      Vrun.return ())

let () =
  test "an upload of 3 minutes that goes on is not cut" (fun client ->
      serve (fun _ _ reqd -> respond_after_body reqd);
      upload client "http://example.test/up" ~chunks:6 ~size:1000 ~every:30.)

let () =
  test "HTTP/2: an upload that the server stops reading fails 60 s later"
    ~tls:C.Runner_tls (fun client ->
      (* The server does not read the body: no credit comes back past the
         first 65,535 bytes, which the third piece goes beyond. *)
      serve2 ~window:65535 (fun _ _ _ -> ());
      upload client "https://example.test/up" ~chunks:4 ~size:30_000 ~every:1.)

let () =
  test "a body that stops coming fails after 60 s" (fun client ->
      serve (fun _ _ reqd ->
          let body =
            H.Reqd.respond_with_streaming reqd
              (H.Response.create
                 ~headers:(H.Headers.of_list [ ("Content-Length", "10") ])
                 `OK)
          in
          H.Body.Writer.write_string body "first";
          H.Body.Writer.flush body ignore);
      let* () = fetch client "http://example.test/" in
      print "at %gs" (Vrun.now ());
      Vrun.return ())

(* Trailers, over HTTP/2 *)

let show_trailers l =
  if l = [] then "none"
  else String.concat ", " (List.map (fun (n, v) -> n ^ ": " ^ v) l)

(* A streamed response: each piece after its delay, then trailers if any,
   and the end. *)
let stream2 ?(trailers = []) ?(headers = []) reqd pieces =
  let w =
    H2.Reqd.respond_with_streaming reqd
      (H2.Response.create ~headers:(H2.Headers.of_list headers) `OK)
  in
  let rec go = function
    | [] ->
        if trailers <> [] then
          H2.Reqd.schedule_trailers reqd (H2.Headers.of_list trailers);
        H2.Body.Writer.close w
    | (d, s) :: rest ->
        Vrun.after d (fun () ->
            H2.Body.Writer.write_string w s;
            H2.Body.Writer.flush w ignore;
            go rest)
  in
  go pieces

(* Reads a body chunk by chunk, printing when each one comes, then its
   trailers. *)
let read_chunks label (resp : Client.response) =
  let rec go () =
    let* c = Client.Body.next resp.body in
    match c with
    | Ok (Some c) ->
        print "%s%S at %gs" label c (Vrun.now ());
        go ()
    | Ok None ->
        print "%send at %gs, trailers: %s" label (Vrun.now ())
          (show_trailers (Client.Body.trailers resp.body));
        Vrun.return ()
    | Error e ->
        print "%sbody: %s at %gs, trailers: %s" label (C.error_to_string e)
          (Vrun.now ())
          (show_trailers (Client.Body.trailers resp.body));
        Vrun.return ()
  in
  go ()

let send_te client url =
  Client.send client ~headers:[ ("TE", "trailers") ] `GET url

let () =
  test "HTTP/2: TE: trailers reaches the server, and the trailers come back"
    ~tls:C.Runner_tls (fun client ->
      serve2 (fun _ _ reqd ->
          let te =
            Option.value ~default:"none"
              (H2.Headers.get (H2.Reqd.request reqd).headers "te")
          in
          stream2 reqd
            ~trailers:[ ("grpc-status", "0"); ("x-te", te) ]
            [ (0., "a"); (1., "b") ]);
      let* r = send_te client "https://example.test/" in
      match r with
      | Error e ->
          print "%s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp ->
          print "trailers before the end: %s"
            (show_trailers (Client.Body.trailers resp.body));
          read_chunks "" resp)

let () =
  test "HTTP/2: trailers of a gzip body, once it is decompressed"
    ~tls:C.Runner_tls ~config:{ C.default_config with decompress = true }
    (fun client ->
      let gz =
        (* "hello", compressed with gzip. *)
        "\x1f\x8b\x08\x00\x00\x00\x00\x00\x02\xff\xcb\x48\xcd\xc9\xc9\x07\x00\x86\xa6\x10\x36\x05\x00\x00\x00"
      in
      serve2 (fun _ _ reqd ->
          stream2 reqd
            ~headers:[ ("content-encoding", "gzip") ]
            ~trailers:[ ("grpc-status", "0") ]
            [ (0., gz) ]);
      let* r = send_te client "https://example.test/" in
      match r with
      | Error e ->
          print "%s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp -> read_chunks "" resp)

let () =
  test "HTTP/2: a body aborted before its trailers, the connection reused"
    ~tls:C.Runner_tls (fun client ->
      serve2 (fun _ conn reqd ->
          match (H2.Reqd.request reqd).target with
          | "/stream" ->
              stream2 reqd
                ~trailers:[ ("grpc-status", "0") ]
                [ (0., "first"); (1., "second") ]
          | _ -> respond2 reqd `OK (Printf.sprintf "conn %d" conn));
      let* r = send_te client "https://example.test/stream" in
      let* () =
        match r with
        | Error e ->
            print "%s" (C.error_to_string e);
            Vrun.return ()
        | Ok resp ->
            let* c = Client.Body.next resp.body in
            (match c with
            | Ok (Some c) -> print "%S" c
            | _ -> print "no first chunk");
            Client.Body.abort resp.body;
            print "aborted, trailers: %s"
              (show_trailers (Client.Body.trailers resp.body));
            let* c = Client.Body.next resp.body in
            (match c with
            | Ok None -> print "then: the end"
            | Ok (Some c) -> print "then: %S" c
            | Error e -> print "then: %s" (C.error_to_string e));
            Vrun.return ()
      in
      let* () = sleep 2. in
      fetch client "https://example.test/next")

(* Trailers, over HTTP/1.1: httpun's server cannot send them, so the server
   sends its own bytes. Each request's head gets [respond conn], the
   response's pieces, each a millisecond after the one before. *)
let serve_raw respond =
  let conns = ref 0 in
  Vrun.hosts :=
    fun _ ->
      Vrun.Serve
        (fun () ->
          incr conns;
          let conn = !conns and input = ref "" in
          let rec server =
            lazy
              (Server.raw (fun s ->
                   input := !input ^ s;
                   let rec heads () =
                     match
                       Str.search_forward
                         (Str.regexp_string "\r\n\r\n")
                         !input 0
                     with
                     | exception Not_found -> ()
                     | j ->
                         input :=
                           String.sub !input (j + 4)
                             (String.length !input - j - 4);
                         let rec go = function
                           | [] -> ()
                           | p :: rest ->
                               Server.send (Lazy.force server) p;
                               Vrun.after 0.001 (fun () -> go rest)
                         in
                         go (respond conn);
                         heads ()
                   in
                   heads ()))
          in
          Lazy.force server)

let chunked_head ?(headers = []) () =
  "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n"
  ^ String.concat "" (List.map (fun (n, v) -> n ^ ": " ^ v ^ "\r\n") headers)
  ^ "\r\n"

let () =
  test "HTTP/1.1: trailers after a chunked body, the connection reused"
    (fun client ->
      serve_raw (fun conn ->
          [
            chunked_head ();
            "1\r\na\r\n";
            "1\r\nb\r\n";
            "0\r\n";
            "grpc-status: 0\r\n";
            Printf.sprintf "x-conn: %d\r\n\r\n" conn;
          ]);
      let* r = send_te client "http://example.test/" in
      let* () =
        match r with
        | Error e ->
            print "%s" (C.error_to_string e);
            Vrun.return ()
        | Ok resp ->
            print "trailers before the end: %s"
              (show_trailers (Client.Body.trailers resp.body));
            read_chunks "" resp
      in
      let* r = get client "http://example.test/next" in
      match r with
      | Error e ->
          print "next: %s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp -> read_chunks "next: " resp)

let () =
  test "HTTP/1.1: trailers of a gzip body, once it is decompressed"
    ~config:{ C.default_config with decompress = true } (fun client ->
      let gz =
        (* "hello", compressed with gzip. *)
        "\x1f\x8b\x08\x00\x00\x00\x00\x00\x02\xff\xcb\x48\xcd\xc9\xc9\x07\x00\x86\xa6\x10\x36\x05\x00\x00\x00"
      in
      serve_raw (fun _ ->
          [
            chunked_head ~headers:[ ("Content-Encoding", "gzip") ] ();
            Printf.sprintf "%x\r\n%s\r\n"
              (String.length gz - 4)
              (String.sub gz 0 (String.length gz - 4));
            (* The gzip trailer's last bytes, with the last chunk. *)
            Printf.sprintf "4\r\n%s\r\n0\r\n"
              (String.sub gz (String.length gz - 4) 4);
            "grpc-status: 0\r\n\r\n";
          ]);
      let* r = send_te client "http://example.test/" in
      match r with
      | Error e ->
          print "%s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp -> read_chunks "" resp)

let () =
  test "HTTP/1.1: a bad trailer fails the body, and the connection"
    (fun client ->
      serve_raw (fun conn ->
          if conn = 1 then
            [ chunked_head (); "2\r\nok\r\n0\r\nx-a: \x01\r\n\r\n" ]
          else
            [
              Printf.sprintf
                "HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\nconn %d" conn;
            ]);
      let* r = send_te client "http://example.test/" in
      let* () =
        match r with
        | Error e ->
            print "%s" (C.error_to_string e);
            Vrun.return ()
        | Ok resp -> read_chunks "" resp
      in
      fetch client "http://example.test/next")

let () =
  test "HTTP/1.1: a body aborted before its trailers" (fun client ->
      serve_raw (fun conn ->
          [
            chunked_head ();
            "5\r\nfirst\r\n";
            "6\r\nsecond\r\n0\r\n";
            "grpc-status: 0\r\n\r\n";
          ]
          |> fun l ->
          if conn = 1 then l
          else
            [
              Printf.sprintf
                "HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\nconn %d" conn;
            ]);
      let* r = send_te client "http://example.test/" in
      let* () =
        match r with
        | Error e ->
            print "%s" (C.error_to_string e);
            Vrun.return ()
        | Ok resp ->
            let* c = Client.Body.next resp.body in
            (match c with
            | Ok (Some c) -> print "%S" c
            | _ -> print "no first chunk");
            Client.Body.abort resp.body;
            print "aborted, trailers: %s"
              (show_trailers (Client.Body.trailers resp.body));
            Vrun.return ()
      in
      fetch client "http://example.test/next")

(* PINGs while busy (HTTP/2): a stream that the server feeds with pauses. *)

let busy =
  { C.default_config with http2_busy_ping = 20.; read_timeout = infinity }

let stream_get client label url =
  let* r = get client url in
  match r with
  | Error e ->
      print "%s%s" label (C.error_to_string e);
      Vrun.return ()
  | Ok resp -> read_chunks label resp

let () =
  test "HTTP/2, PINGs while busy: pauses of 15 s, no PING" ~tls:C.Runner_tls
    ~config:busy (fun client ->
      serve2 (fun _ _ reqd ->
          stream2 reqd (List.init 4 (fun i -> (15., string_of_int i))));
      stream_get client "" "https://example.test/")

let () =
  test "HTTP/2, PINGs while busy: a pause of 50 s, PINGs at 20 and 40 s"
    ~tls:C.Runner_tls ~config:busy (fun client ->
      serve2 (fun _ _ reqd -> stream2 reqd [ (0., "a"); (50., "b") ]);
      stream_get client "" "https://example.test/")

let () =
  test "HTTP/2, PINGs while busy: 1 s is taken as 10 s" ~tls:C.Runner_tls
    ~config:{ busy with http2_busy_ping = 1. } (fun client ->
      serve2 (fun _ _ reqd -> stream2 reqd [ (0., "a"); (25., "b") ]);
      stream_get client "" "https://example.test/")

let () =
  test "HTTP/2, PINGs while busy: the server gone, the connection fails"
    ~tls:C.Runner_tls ~config:busy (fun client ->
      serve2 (fun server conn reqd ->
          match (H2.Reqd.request reqd).target with
          | "/stream" ->
              stream2 reqd [ (0., "a"); (1., "b"); (100., "c") ];
              (* The server, or the network, is gone after "b". *)
              Vrun.after 2. (fun () -> server.silent <- true)
          | _ -> respond2 reqd `OK (Printf.sprintf "conn %d" conn));
      let* () = stream_get client "" "https://example.test/stream" in
      fetch ~label:"next: " client "https://example.test/next")

let () =
  test "HTTP/2, PINGs while busy: one at a time, with a long ping_timeout"
    ~tls:C.Runner_tls ~config:{ busy with ping_timeout = 30. } (fun client ->
      serve2 (fun server _ reqd ->
          stream2 reqd [ (0., "a"); (100., "b") ];
          Vrun.after 1. (fun () -> server.silent <- true));
      stream_get client "" "https://example.test/")

let () =
  test "HTTP/2, PINGs while busy: a stream, then idle PINGs as before"
    ~tls:C.Runner_tls ~config:busy (fun client ->
      serve2 (fun _ _ reqd -> stream2 reqd [ (0., "a"); (30., "b") ]);
      let* () = stream_get client "" "https://example.test/" in
      let* () = sleep 55. in
      print "at %gs: %d open" (Vrun.now ()) (Client.connections client);
      Vrun.return ())

let () =
  test "HTTP/2, PINGs while busy: a connection past its lifetime too"
    ~tls:C.Runner_tls ~config:{ busy with max_lifetime = 10. } (fun client ->
      serve2 (fun server _ reqd ->
          stream2 reqd [ (0., "a"); (100., "b") ];
          Vrun.after 30. (fun () -> server.silent <- true));
      stream_get client "" "https://example.test/")

let () =
  test "HTTP/2, PINGs while busy: after GOAWAY, the stream's server gone"
    ~tls:C.Runner_tls ~config:busy (fun client ->
      serve2 (fun server _ reqd ->
          stream2 reqd [ (0., "a"); (100., "b") ];
          Vrun.after 1. (fun () ->
              Server.inject server (Server.goaway ~last:1 ~code:0));
          Vrun.after 30. (fun () -> server.silent <- true));
      stream_get client "" "https://example.test/")

(* In cleartext, only to local addresses by default. [Vrun.remote] gives
   far.test an address of TEST-NET-1. *)
let far host =
  if host = "far.test" then [ Ipaddr.of_string_exn "192.0.2.1" ] else []

let () =
  test "cleartext, local only by default: a host that is not local fails"
    (fun client ->
      Vrun.remote := far;
      serve (fun _ conn reqd ->
          respond reqd `OK (Printf.sprintf "conn %d" conn));
      let* () = fetch client "http://far.test/" in
      fetch client "http://example.test/")

let () =
  test "cleartext anywhere: a host that is not local is reached"
    ~config:{ C.default_config with cleartext = Cleartext_anywhere }
    (fun client ->
      Vrun.remote := far;
      serve (fun _ conn reqd ->
          respond reqd `OK (Printf.sprintf "conn %d" conn));
      fetch client "http://far.test/")

(* [with_response]: a body that [f] leaves is aborted, so that the
   connection does not wait; an empty body, or one read to its end, keeps
   it. *)
let () =
  test "with_response: what happens to the connection" (fun client ->
      serve (fun _ conn reqd ->
          let req = H.Reqd.request reqd in
          match req.target with
          | _ when req.meth = `HEAD ->
              (* A length, and no body. *)
              H.Reqd.respond_with_string reqd
                (H.Response.create
                   ~headers:(H.Headers.of_list [ ("Content-Length", "6") ])
                   `OK)
                ""
          | "/204" -> respond reqd `No_content ""
          | "/empty" -> respond reqd `OK ""
          | "/stream" ->
              let w =
                H.Reqd.respond_with_streaming reqd
                  (H.Response.create
                     ~headers:
                       (H.Headers.of_list [ ("Transfer-Encoding", "chunked") ])
                     `OK)
              in
              H.Body.Writer.write_string w "never all of it";
              H.Body.Writer.flush w ignore
          | _ -> respond reqd `OK (Printf.sprintf "conn %d" conn));
      let one ?(meth = `GET) label path f =
        let* r =
          Client.with_response client meth ("http://example.test" ^ path)
            (fun r -> ok (f r))
        in
        (match r with
        | Ok s -> print "%s: %s, open: %d" label s (Client.connections client)
        | Error e -> print "%s: %s" label (C.error_to_string e));
        tick ()
      in
      let status (resp : Client.response) =
        Vrun.return (string_of_int resp.status)
      in
      let read (resp : Client.response) =
        let* b = Client.Body.to_string resp.body in
        Vrun.return (match b with Ok b -> b | Error e -> C.error_to_string e)
      in
      let* () = one "read" "/" read in
      let* () = one "204, body left" "/204" status in
      let* () = one "Content-Length: 0, body left" "/empty" status in
      let* () = one ~meth:`HEAD "HEAD, read" "/" read in
      let* () = one ~meth:`HEAD "HEAD, body left" "/" status in
      let* () = one "read again" "/" read in
      let* () = one "a body left unread" "/" status in
      let* () = one "a stream left" "/stream" status in
      let* () =
        Vrun.catch
          (fun () -> one "f raises" "/stream" (fun _ -> failwith "oops"))
          (fun e ->
            print "raised: %s, open: %d" (show_exn e)
              (Client.connections client);
            Vrun.return ())
      in
      let p =
        one "cancelled" "/stream" (fun resp ->
            let* _ = Client.Body.next resp.body in
            let* _ = Client.Body.next resp.body in
            Vrun.return "the end?")
        |> fun p -> Vrun.bind p (fun () -> Vrun.return ())
      in
      Vrun.after 1. (fun () -> Vrun.cancel p);
      Vrun.catch
        (fun () -> p)
        (fun e ->
          print "cancelled: %s, open: %d" (show_exn e)
            (Client.connections client);
          Vrun.return ()))

(* Over HTTP/2, a body left by [with_response]'s function resets its
   stream only. *)
let () =
  test "with_response over HTTP/2" ~tls:C.Runner_tls (fun client ->
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               Server.create
                 ~h2:(fun reqd ->
                   let req = H2.Reqd.request reqd in
                   let headers = H2.Headers.of_list in
                   match req.target with
                   | "/204" ->
                       H2.Reqd.respond_with_string reqd
                         (H2.Response.create `No_content)
                         ""
                   | "/stream" ->
                       let w =
                         H2.Reqd.respond_with_streaming reqd
                           (H2.Response.create `OK)
                       in
                       H2.Body.Writer.write_string w "never all of it";
                       H2.Body.Writer.flush w ignore
                   | _ ->
                       H2.Reqd.respond_with_string reqd
                         (H2.Response.create
                            ~headers:(headers [ ("content-length", "5") ])
                            `OK)
                         "hello")
                 (fun _ -> assert false)));
      let one label path f =
        let* r =
          Client.with_response client `GET ("https://example.test" ^ path)
            (fun r -> ok (f r))
        in
        (match r with
        | Ok s -> print "%s: %s, open: %d" label s (Client.connections client)
        | Error e -> print "%s: %s" label (C.error_to_string e));
        tick ()
      in
      let status (resp : Client.response) =
        Vrun.return (string_of_int resp.status)
      in
      let* () = one "204, body left" "/204" status in
      let* () = one "a body left unread" "/" status in
      let* () = one "a stream left" "/stream" status in
      one "after" "/" (fun resp ->
          let* b = Client.Body.to_string resp.body in
          Vrun.return
            (match b with Ok b -> b | Error e -> C.error_to_string e)))

let () =
  print "== invalid config rejected";
  List.iter
    (fun (label, cfg) ->
      match Client.create ~tls:C.No_tls ~config:cfg () with
      | _ -> print "%s: accepted?" label
      | exception Invalid_argument m -> print "%s: %s" label m)
    [
      ("max_connections = 0", { C.default_config with max_connections = 0 });
      ( "http2_idle_ping_interval = 0",
        { C.default_config with http2_idle_ping_interval = 0. } );
      ( "http2_stream_window = 65534",
        { C.default_config with http2_stream_window = 65534 } );
    ]

let () =
  test "non_idempotent_reuse = 0 does not loop on a new connection"
    ~config:{ C.default_config with non_idempotent_reuse = 0. } (fun client ->
      serve (fun _ conn reqd ->
          respond reqd `OK (Printf.sprintf "conn %d" conn));
      let post () =
        let* r =
          Client.with_response client `POST "http://example.test/" (fun resp ->
              ok (Client.Body.to_string resp.body))
        in
        (match r with
        | Ok (Ok b) -> print "%s" b
        | Ok (Error e) | Error e -> print "%s" (C.error_to_string e));
        Vrun.return ()
      in
      let* () = post () in
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 0.001 k;
            ignore)
      in
      post ())

let () =
  test "non-finite per-request timeout and negative stream length"
    (fun client ->
      serve (fun _ _ reqd -> respond reqd `OK "ok");
      let req ~timeout =
        let* r =
          Client.with_response client ~attempt_timeout:timeout `GET
            "http://example.test/" (fun resp ->
              ok (Client.Body.to_string resp.body))
        in
        print "timeout %g: %s" timeout
          (match r with
          | Ok (Ok b) -> b
          | Ok (Error e) | Error e -> C.error_to_string e);
        Vrun.return ()
      in
      let* () = req ~timeout:infinity in
      let* () = req ~timeout:nan in
      let* r =
        Client.send client
          ~body:
            (Client.Stream
               {
                 length = Some (-1L);
                 next = (fun () -> Vrun.return None);
                 release = ignore;
               })
          `POST "http://example.test/"
      in
      print "negative stream: %s"
        (match r with Ok _ -> "ok?" | Error e -> C.error_to_string e);
      Vrun.return ())

let () =
  test "with_response cancelled outside httpc wait releases connection"
    ~config:{ C.default_config with max_connections = 1 } (fun client ->
      serve (fun _ _ reqd -> respond reqd `OK "hello");
      let p =
        Client.with_response client `GET "http://example.test/" (fun _resp ->
            ok
              (Vrun.wait (fun k ->
                   let cancel = Vrun.timer () 10. k in
                   cancel)))
      in
      let* () = tick () in
      let* () = tick () in
      Vrun.cancel p;
      let* () = tick () in
      fetch client "http://example.test/after")

let () =
  test "close during in-flight connect completes waiting request" (fun client ->
      (Vrun.hosts :=
         fun _ ->
           Vrun.Slow
             (1., fun () -> Server.create (fun reqd -> respond reqd `OK "done")));
      let p = fetch client "http://example.test/" in
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 0.2 k;
            ignore)
      in
      Client.close client;
      let* () = p in
      tick ())

let () =
  test "HTTP/2: immediate GOAWAY on fresh connection fails without looping"
    ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
    (fun client ->
      let conns = ref 0 in
      let settings = "\x00\x00\x00\x04\x00\x00\x00\x00\x00" in
      let goaway = Server.goaway ~last:0 ~code:0 in
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               incr conns;
               let s = Server.raw ignore in
               Server.inject s settings;
               Server.inject s goaway;
               s));
      let* r = get client "http://example.test/" in
      (match r with
      | Ok _ -> print "unexpected ok"
      | Error e ->
          print "error: %s (sent=%b reused=%b conns=%d)" (C.error_to_string e)
            e.sent e.reused !conns);
      Vrun.return ())

let () =
  let big = String.init 50_000 (fun i -> Char.chr (97 + (i mod 26))) in
  test "Body.iter_slices over HTTP/1.1 and callback exception" (fun client ->
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () -> Server.create (fun reqd -> respond reqd `OK big)));
      let* r = get client "http://example.test/iter" in
      let* () =
        match r with
        | Error e ->
            print "error: %s" (C.error_to_string e);
            Vrun.return ()
        | Ok resp -> (
            let buf = Buffer.create 50_000 in
            let* res =
              Client.Body.iter_slices resp.body (fun { buf = b; off; len } ->
                  Buffer.add_string buf (Bigstringaf.substring b ~off ~len))
            in
            match res with
            | Ok () ->
                print "h1 iter_slices: match=%b len=%d"
                  (Buffer.contents buf = big)
                  (Buffer.length buf);
                Vrun.return ()
            | Error e ->
                print "h1 iter_slices error: %s" (C.error_to_string e);
                Vrun.return ())
      in
      let* r2 = get client "http://example.test/iter-exn" in
      match r2 with
      | Error e ->
          print "error2: %s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp ->
          Vrun.catch
            (fun () ->
              let* _ =
                Client.Body.iter_slices resp.body (fun _ -> failwith "stop")
              in
              print "unexpected ok";
              Vrun.return ())
            (fun e ->
              print "h1 iter_slices raised: %s" (Printexc.to_string e);
              Vrun.return ()));
  test "Body.iter_slices over HTTP/2"
    ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
    (fun client ->
      serve2 (fun _ _ reqd -> respond2 reqd `OK big);
      let* r = get client "http://example.test/iter-h2" in
      match r with
      | Error e ->
          print "error: %s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp -> (
          let buf = Buffer.create 50_000 in
          let* res =
            Client.Body.iter_slices resp.body (fun { buf = b; off; len } ->
                Buffer.add_string buf (Bigstringaf.substring b ~off ~len))
          in
          match res with
          | Ok () ->
              print "h2 iter_slices: match=%b len=%d"
                (Buffer.contents buf = big)
                (Buffer.length buf);
              Vrun.return ()
          | Error e ->
              print "h2 iter_slices error: %s" (C.error_to_string e);
              Vrun.return ()))

let gzip_compress s =
  let i = De.bigstring_create De.io_buffer_size
  and o = De.bigstring_create De.io_buffer_size in
  let w = De.Lz77.make_window ~bits:15 and q = De.Queue.create 4096 in
  let pos = ref 0 and out = Buffer.create 256 in
  let refill buf =
    let n = min (String.length s - !pos) (Bigstringaf.length buf) in
    Bigstringaf.blit_from_string s ~src_off:!pos buf ~dst_off:0 ~len:n;
    pos := !pos + n;
    n
  in
  let flush buf n =
    Buffer.add_string out (Bigstringaf.substring buf ~off:0 ~len:n)
  in
  let cfg = Gz.Higher.configuration Gz.Unix (fun () -> 0l) in
  Gz.Higher.compress ~level:6 ~w ~q ~refill ~flush () cfg i o;
  Buffer.contents out

let () =
  test "Body.iter_slices: empty, mixed reads, gzip, trailers, timeout, cancel"
    ~config:{ C.default_config with decompress = true; max_decompressed = 4096 }
    (fun client ->
      let plain = String.init 2000 (fun i -> Char.chr (65 + (i mod 26))) in
      let gz_ok = gzip_compress plain in
      let gz_big =
        gzip_compress (String.init 8000 (fun i -> Char.chr (97 + (i mod 26))))
      in
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               Server.create (fun reqd ->
                   match (H.Reqd.request reqd).target with
                   | "/empty" -> respond reqd `No_content ""
                   | "/zero" -> respond reqd `OK ""
                   | "/mixed" ->
                       let body =
                         H.Reqd.respond_with_streaming reqd
                           (H.Response.create
                              ~headers:
                                (H.Headers.of_list [ ("Content-Length", "10") ])
                              `OK)
                       in
                       H.Body.Writer.write_string body "hello";
                       H.Body.Writer.flush body (fun _ ->
                           Vrun.after 0.01 (fun () ->
                               H.Body.Writer.write_string body "world";
                               H.Body.Writer.close body))
                   | "/gz" ->
                       respond
                         ~headers:[ ("Content-Encoding", "gzip") ]
                         reqd `OK gz_ok
                   | "/gz-big" ->
                       respond
                         ~headers:[ ("Content-Encoding", "gzip") ]
                         reqd `OK gz_big
                   | "/stall" ->
                       let body =
                         H.Reqd.respond_with_streaming reqd
                           (H.Response.create
                              ~headers:
                                (H.Headers.of_list [ ("Content-Length", "10") ])
                              `OK)
                       in
                       H.Body.Writer.write_string body "ab";
                       H.Body.Writer.flush body ignore
                   | _ -> respond reqd `OK "ok")));
      let run_iter ?read_timeout path =
        let* r =
          Client.send client ?read_timeout `GET ("http://example.test" ^ path)
        in
        match r with
        | Error e ->
            print "%s: send error %s" path (C.error_to_string e);
            Vrun.return ()
        | Ok resp ->
            let slices = ref 0 and buf = Buffer.create 64 in
            let* res =
              Client.Body.iter_slices resp.body (fun { buf = b; off; len } ->
                  incr slices;
                  Buffer.add_string buf (Bigstringaf.substring b ~off ~len))
            in
            (match res with
            | Ok () ->
                print "%s: ok len=%d match=%b" path (Buffer.length buf)
                  (if path = "/gz" then Buffer.contents buf = plain else true)
            | Error e -> print "%s: error %s" path (C.error_to_string e));
            Vrun.return ()
      in
      let* () = run_iter "/empty" in
      let* () = run_iter "/zero" in
      let* () =
        let* r = get client "http://example.test/mixed" in
        match r with
        | Error e ->
            print "/mixed: %s" (C.error_to_string e);
            Vrun.return ()
        | Ok resp -> (
            let* first = Client.Body.next resp.body in
            let buf = Buffer.create 16 in
            (match first with
            | Ok (Some s) -> Buffer.add_string buf s
            | _ -> ());
            let* rest =
              Client.Body.iter_slices resp.body (fun { buf = b; off; len } ->
                  Buffer.add_string buf (Bigstringaf.substring b ~off ~len))
            in
            match rest with
            | Ok () ->
                print "/mixed: %S" (Buffer.contents buf);
                Vrun.return ()
            | Error e ->
                print "/mixed error: %s" (C.error_to_string e);
                Vrun.return ())
      in
      let* () = run_iter "/gz" in
      let* () = run_iter "/gz-big" in
      let* () = run_iter ~read_timeout:0.2 "/stall" in
      (* Cancellation mid-iter_slices. *)
      let* r = get client "http://example.test/stall" in
      match r with
      | Error e ->
          print "/stall cancel: %s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp ->
          let p = Client.Body.iter_slices resp.body (fun _ -> ()) in
          Vrun.after 0.05 (fun () -> Vrun.cancel p);
          let* () =
            Vrun.catch
              (fun () ->
                let* _ = p in
                print "unexpected ok";
                Vrun.return ())
              (function
                | Vrun.Cancelled ->
                    print "/stall: cancelled";
                    Vrun.return ()
                | e -> Vrun.fail e)
          in
          Vrun.return ());

  test "Body.iter_slices: HTTP/2 trailers and HEAD empty body"
    ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
    (fun client ->
      serve2 (fun _ _ reqd ->
          let req = H2.Reqd.request reqd in
          if req.meth = `HEAD then
            H2.Reqd.respond_with_string reqd
              (H2.Response.create
                 ~headers:(H2.Headers.of_list [ ("content-length", "100") ])
                 `OK)
              ""
          else
            let body =
              H2.Reqd.respond_with_streaming reqd (H2.Response.create `OK)
            in
            H2.Body.Writer.write_string body "payload";
            H2.Reqd.schedule_trailers reqd
              (H2.Headers.of_list [ ("grpc-status", "0") ]);
            H2.Body.Writer.close body);
      let* r =
        Client.send client
          ~headers:[ ("te", "trailers") ]
          `GET "http://example.test/tr"
      in
      let* () =
        match r with
        | Error e ->
            print "tr error: %s" (C.error_to_string e);
            Vrun.return ()
        | Ok resp ->
            let buf = Buffer.create 16 in
            let* res =
              Client.Body.iter_slices resp.body (fun { buf = b; off; len } ->
                  Buffer.add_string buf (Bigstringaf.substring b ~off ~len))
            in
            let tr = Client.Body.trailers resp.body in
            print "tr: ok=%b body=%S trailers=%s" (Result.is_ok res)
              (Buffer.contents buf)
              (String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) tr));
            Vrun.return ()
      in
      let* r2 = Client.send client `HEAD "http://example.test/head" in
      match r2 with
      | Error e ->
          print "head error: %s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp ->
          let slices = ref 0 in
          let* res = Client.Body.iter_slices resp.body (fun _ -> incr slices) in
          print "head: ok=%b slices=%d" (Result.is_ok res) !slices;
          Vrun.return ());

  test "Body.to_string ~max exact boundaries (HTTP/1.1)"
    ~config:{ C.default_config with protocols = [ `Http1 ] } (fun client ->
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               Server.create (fun reqd ->
                   match (H.Reqd.request reqd).target with
                   | "/0" -> respond reqd `OK ""
                   | "/1" -> respond reqd `OK "x"
                   | _ -> respond reqd `OK "12345")));
      let check path max =
        let* r = get client ("http://example.test" ^ path) in
        match r with
        | Error e ->
            print "%s max=%d: send %s" path max (C.error_to_string e);
            Vrun.return ()
        | Ok resp ->
            let* b = Client.Body.to_string ~max resp.body in
            (match b with
            | Ok s -> print "%s max=%d: ok %S" path max s
            | Error e -> print "%s max=%d: %s" path max (C.error_to_string e));
            Vrun.return ()
      in
      let* () = check "/0" 0 in
      let* () = check "/1" 0 in
      let* () = check "/5" 5 in
      check "/5" 4);

  test "Body.to_string ~max exact boundaries (HTTP/2)"
    ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
    (fun client ->
      serve2 (fun _ _ reqd ->
          match (H2.Reqd.request reqd).target with
          | "/0" -> respond2 reqd `OK ""
          | "/1" -> respond2 reqd `OK "x"
          | _ -> respond2 reqd `OK "12345");
      let check path max =
        let* r = get client ("http://example.test" ^ path) in
        match r with
        | Error e ->
            print "%s max=%d: send %s" path max (C.error_to_string e);
            Vrun.return ()
        | Ok resp ->
            let* b = Client.Body.to_string ~max resp.body in
            (match b with
            | Ok s -> print "%s max=%d: ok %S" path max s
            | Error e -> print "%s max=%d: %s" path max (C.error_to_string e));
            Vrun.return ()
      in
      let* () = check "/0" 0 in
      let* () = check "/1" 0 in
      let* () = check "/5" 5 in
      check "/5" 4);

  test
    "HTTP/2: 200 KiB request_with_string upload and 4x128 KiB concurrent \
     responses"
    ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
    (fun client ->
      let upload_payload =
        String.init 200_000 (fun i -> Char.chr (33 + (i mod 90)))
      in
      let down_payload k =
        String.init 131_072 (fun i -> Char.chr (65 + ((i + k) mod 26)))
      in
      let upload_ok = ref false in
      serve2 (fun _ _ reqd ->
          let req = H2.Reqd.request reqd in
          if req.target = "/upload" then
            let rb = H2.Reqd.request_body reqd in
            let buf = Buffer.create 200_000 in
            let rec drain () =
              H2.Body.Reader.schedule_read_in_place rb
                ~on_eof:(fun () ->
                  upload_ok := Buffer.contents buf = upload_payload;
                  respond2 reqd `OK (string_of_int (Buffer.length buf)))
                ~on_read:(fun bs ~off ~len ->
                  Buffer.add_string buf (Bigstringaf.substring bs ~off ~len);
                  drain ())
            in
            drain ()
          else
            let k =
              int_of_string
                (String.sub req.target 1 (String.length req.target - 1))
            in
            respond2 reqd `OK (down_payload k));
      let* r_up =
        Client.with_response client ~body:(String upload_payload) `POST
          "http://example.test/upload" (fun resp ->
            ok (Client.Body.to_string resp.body))
      in
      (match r_up with
      | Ok (Ok s) -> print "upload: %s match=%b" s !upload_ok
      | Ok (Error e) | Error e -> print "upload error: %s" (C.error_to_string e));
      let results = Array.make 4 "" in
      let ps =
        List.init 4 (fun k ->
            let* r =
              Client.with_response client `GET
                (Printf.sprintf "http://example.test/%d" k) (fun resp ->
                  ok
                    (let buf = Buffer.create 131_072 in
                     let* res =
                       Client.Body.iter_slices resp.body
                         (fun { buf = b; off; len } ->
                           Buffer.add_string buf
                             (Bigstringaf.substring b ~off ~len))
                     in
                     Vrun.return
                       (match res with
                       | Ok () ->
                           Printf.sprintf "stream %d: match=%b len=%d" k
                             (Buffer.contents buf = down_payload k)
                             (Buffer.length buf)
                       | Error e ->
                           Printf.sprintf "stream %d: %s" k
                             (C.error_to_string e))))
            in
            results.(k) <-
              (match r with Ok s -> s | Error e -> C.error_to_string e);
            Vrun.return ())
      in
      let* () =
        List.fold_left
          (fun acc p ->
            let* () = acc in
            p)
          (Vrun.return ()) ps
      in
      Array.iter (print "%s") results;
      print "opened=%d" (Client.stats client).Httpc.Client.opened;
      Vrun.return ());

  test "lazy deadline timer reuse: shared and distinct timeouts, out-of-order"
    ~config:
      {
        C.default_config with
        protocols = [ `Http2_cleartext ];
        response_timeout = 1.0;
      } (fun client ->
      serve2 (fun _ _ reqd ->
          match (H2.Reqd.request reqd).target with
          | "/fast" -> Vrun.after 0.1 (fun () -> respond2 reqd `OK "fast")
          | "/mid" -> Vrun.after 0.3 (fun () -> respond2 reqd `OK "mid")
          | _ -> () (* stall until timeout *));
      let run_req ?response_timeout label path =
        let* r =
          Client.with_response client ?response_timeout `GET
            ("http://example.test" ^ path) (fun resp ->
              ok (Client.Body.to_string resp.body))
        in
        let msg =
          match r with
          | Ok (Ok s) ->
              Printf.sprintf "%s: ok %s (t=%.1f)" label s (Vrun.now ())
          | Ok (Error e) | Error e ->
              Printf.sprintf "%s: %s (t=%.1f)" label (C.error_to_string e)
                (Vrun.now ())
        in
        print "%s" msg;
        Vrun.return ()
      in
      let p1 = run_req "r1(stall,1.0s)" "/stall1" in
      let p2 = run_req ~response_timeout:0.2 "r2(stall,0.2s)" "/stall2" in
      let p3 = run_req "r3(mid,1.0s)" "/mid" in
      let p4 = run_req "r4(fast,1.0s)" "/fast" in
      let* () = p4 in
      let* () = p2 in
      let* () = p3 in
      let* () = p1 in
      Vrun.return ());

  test "deadlines of their own leave no timer behind"
    ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
    (fun client ->
      serve2 (fun _ _ reqd -> respond2 reqd `OK "ok");
      let rec go i =
        if i > 12 then Vrun.return ()
        else
          let* _ =
            Client.with_response client
              ~total_timeout:(100. +. float_of_int i)
              `GET "http://example.test/"
              (fun resp -> ok (Client.Body.to_string resp.body))
          in
          go (i + 1)
      in
      let* () = go 1 in
      print "timers pending after 12 requests, each with its deadline: %d"
        (List.length (List.filter (fun (at, _, _) -> at > 50.) !Vrun.timers));
      Vrun.return ());

  test "Client.stats counters across connect_failures, failures, and retired"
    ~config:
      {
        C.default_config with
        protocols = [ `Http1 ];
        max_lifetime = 1.0;
        fail_fast = 0.;
      } (fun client ->
      let mode = ref `Refuse in
      (Vrun.hosts :=
         fun _ ->
           match !mode with
           | `Refuse -> Vrun.Refuse
           | `Break_second ->
               Vrun.Serve
                 (fun () ->
                   let n = ref 0 in
                   let rec s =
                     lazy
                       (Server.raw (fun _ ->
                            incr n;
                            if !n = 1 then
                              Server.send (Lazy.force s)
                                "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok"
                            else (
                              Server.send (Lazy.force s) "NOT HTTP\r\n\r\n";
                              Server.close (Lazy.force s))))
                   in
                   Lazy.force s)
           | `Ok ->
               Vrun.Serve
                 (fun () -> Server.create (fun reqd -> respond reqd `OK "ok")));
      let* _ = get client "http://example.test/1" in
      mode := `Break_second;
      let* r = get client "http://example.test/2" in
      let* () =
        match r with
        | Ok resp ->
            let* _ = Client.Body.to_string resp.body in
            Vrun.return ()
        | Error _ -> Vrun.return ()
      in
      let* _ = get client "http://example.test/3" in
      mode := `Ok;
      let* r2 = get client "http://example.test/4" in
      let* () =
        match r2 with
        | Ok resp ->
            let* _ = Client.Body.to_string resp.body in
            Vrun.return ()
        | Error _ -> Vrun.return ()
      in
      (* Advance past max_lifetime (1.0s +/- 10% -> 1.2s) so next request retires it. *)
      let* () = Vrun.wait (fun k -> Vrun.timer () 1.5 (fun () -> k ())) in
      let* r3 = get client "http://example.test/5" in
      let* () =
        match r3 with
        | Ok resp ->
            let* _ = Client.Body.to_string resp.body in
            Vrun.return ()
        | Error _ -> Vrun.return ()
      in
      let st = Client.stats client in
      print "stats: opened=%d connect_failures=%d failures=%d retired=%d"
        st.opened st.connect_failures st.failures st.retired;
      Vrun.return ())

(* The faults of the socket's writes. *)

let the_socket () = List.hd !Vrun.sockets

let wait_for d =
  Vrun.wait (fun k ->
      Vrun.after d k;
      ignore)

(* A request, for the functions that send one in several ways. *)
module Req = struct
  type t = {
    meth : C.meth;
    url : string;
    headers : (string * string) list;
    body : Client.body;
  }

  let send client ?attempt_timeout ?read_timeout r =
    Client.send client ?attempt_timeout ?read_timeout ~headers:r.headers
      ~body:r.body r.meth r.url
end

let post_ url body =
  { Req.meth = `POST; url = "http://example.test" ^ url; headers = []; body }

(* Sends [req], reads its body, prints what happened, and what the error
   says of the request. *)
let report ?timeout ?read_timeout label client req =
  let* r = Req.send client ?attempt_timeout:timeout ?read_timeout req in
  match r with
  | Error e ->
      print "%s at %gs: %s, sent: %b, may go again: %b" label (Vrun.now ())
        (C.error_to_string e) e.sent (C.is_retryable_unsent e);
      Vrun.return ()
  | Ok resp ->
      let* body = Client.Body.to_string resp.body in
      print "%s at %gs: %d %s" label (Vrun.now ()) resp.status
        (match body with Ok b -> b | Error e -> C.error_to_string e);
      Vrun.return ()

let h2_only = { C.default_config with protocols = [ `Http2_cleartext ] }

(* An HTTP/2 server in clear that says which requests came whole. *)
let serve_h2 ?max_concurrent () =
  let n = ref 0 in
  Vrun.hosts :=
    fun _ ->
      Vrun.Serve
        (fun () ->
          incr n;
          let conn = !n in
          print "connection %d opens at %gs" conn (Vrun.now ());
          Server.create ?max_concurrent
            ~h2:(fun reqd ->
              let body = H2.Reqd.request_body reqd in
              let rec read () =
                H2.Body.Reader.schedule_read body
                  ~on_read:(fun _ ~off:_ ~len:_ -> read ())
                  ~on_eof:(fun () ->
                    print "the server processes %s, on connection %d"
                      (H2.Reqd.request reqd).target conn;
                    H2.Reqd.respond_with_string reqd
                      (H2.Response.create
                         ~headers:
                           (H2.Headers.of_list [ ("content-length", "2") ])
                         `OK)
                      "ok")
              in
              read ())
            (fun _ -> assert false))

let () =
  let lost label ~config f =
    test label ~config (fun client ->
        if config == h2_only then serve_h2 ()
        else serve (fun _ conn reqd -> respond reqd `OK (string_of_int conn));
        let* () = fetch client "http://example.test/warm" in
        f (the_socket ());
        fetch client "http://example.test/again")
  in
  lost "a reused connection whose writes fail: a GET goes again"
    ~config:C.default_config (fun s ->
      Vrun.break s;
      Vrun.after 1. (fun () -> Vrun.resets := [ s.server ]));
  lost "HTTP/2: a reused connection whose writes fail: a GET goes again"
    ~config:h2_only (fun s ->
      Vrun.break s;
      Vrun.after 1. (fun () -> Vrun.resets := [ s.server ]))

let () =
  test
    "HTTP/2: a POST that times out behind a write that waits is sent: the \
     server gets it later"
    ~config:h2_only (fun client ->
      serve_h2 ();
      let* () = fetch client "http://example.test/warm" in
      let s = the_socket () in
      Vrun.stall s;
      Vrun.spawn () (fun () -> report "/a" client (post_ "/a" (String "first")));
      let* () = wait_for 0.1 in
      let* () = report ~timeout:1. "/b" client (post_ "/b" (String "2nd")) in
      Vrun.resume s;
      wait_for 1.)

let () =
  test
    "HTTP/2: a POST behind a write that waits, on a connection that fails, is \
     not sent"
    ~config:h2_only (fun client ->
      serve_h2 ();
      let* () = fetch client "http://example.test/warm" in
      let s = the_socket () in
      Vrun.stall s;
      Vrun.spawn () (fun () -> report "/a" client (post_ "/a" (String "first")));
      let* () = wait_for 0.1 in
      Vrun.spawn () (fun () -> report "/b" client (post_ "/b" (String "2nd")));
      let* () = wait_for 0.1 in
      Vrun.break s;
      Server.close s.server;
      wait_for 1.)

let () =
  test
    "HTTP/1.1: a POST that times out behind the write of an answered one is \
     not sent, and never goes"
    ~config:{ C.default_config with max_connections = 1 } (fun client ->
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               Server.raw (fun s ->
                   print "the server gets %s"
                     (List.hd (String.split_on_char '\r' s)))));
      Vrun.stall_writes := true;
      Vrun.spawn () (fun () -> report "/a" client (post_ "/a" (String "first")));
      let* () = wait_for 0.1 in
      let s = the_socket () in
      Server.send s.server "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nearly";
      let* () = wait_for 0.1 in
      let* () = report ~timeout:1. "/b" client (post_ "/b" (String "2nd")) in
      let* () = wait_for 0.5 in
      Vrun.stall_writes := false;
      Vrun.resume s;
      wait_for 5.)

let () =
  test
    "a stream is not pulled once the socket's writes fail, and the answer that \
     comes is still read" (fun client ->
      (Vrun.hosts := fun _ -> Vrun.Serve (fun () -> Server.raw ignore));
      let calls = ref 0 in
      let next () =
        incr calls;
        if !calls = 3 then Vrun.break (the_socket ());
        Vrun.return (if !calls > 1000 then None else Some "piece")
      in
      Vrun.after 1. (fun () ->
          let s = (the_socket ()).server in
          Server.send s
            "HTTP/1.1 413 Content Too Large\r\nContent-Length: 4\r\n\r\nmuch";
          Server.close s);
      let* () =
        report "/upload" client
          (post_ "/upload" (Stream { length = None; next; release = ignore }))
      in
      print "pieces pulled: %d" !calls;
      Vrun.return ())

let () =
  test
    "a request's stream that ends with the runner's cancellation fails the \
     request" (fun client ->
      (Vrun.hosts := fun _ -> Vrun.Serve (fun () -> Server.raw ignore));
      report "/upload" client
        (post_ "/upload"
           (Stream
              {
                length = None;
                next = (fun () -> Vrun.fail Vrun.Cancelled);
                release = ignore;
              })))

(* On an HTTP/2 connection that takes one stream, to a server that goes
   silent, a POST waits behind a GET that ends in [how]: it waits for the
   PING's answer too, and goes on a new connection. *)
let () =
  List.iter
    (fun (how, first) ->
      test
        ("HTTP/2: a POST that waits for the place of a request that " ^ how
       ^ " does not get it before the PING's answer")
        ~config:{ h2_only with max_connections = 1 }
        (fun client ->
          serve_h2 ~max_concurrent:1 ();
          let* () = fetch client "http://example.test/warm" in
          (the_socket ()).server.silent <- true;
          Vrun.spawn () (fun () -> first client);
          let* () = wait_for 0.1 in
          report "/b" client (post_ "/b" (String "2nd"))))
    [
      ( "times out",
        fun client ->
          report ~timeout:1. "/a" client
            { (post_ "/a" Empty) with Req.meth = `GET } );
      ( "is cancelled",
        fun client ->
          let p = get client "http://example.test/a" in
          Vrun.after 1. (fun () -> Vrun.cancel p);
          Vrun.catch
            (fun () -> Vrun.bind p (fun _ -> Vrun.return ()))
            (fun e ->
              print "/a at %gs: %s" (Vrun.now ()) (show_exn e);
              Vrun.return ()) );
    ]

(* The first response's body never ends, and its slice is held while a timer
   ends it, then while the connection reads another response. *)
let () =
  List.iter
    (fun (what, deadline, idle) ->
      test
        ("HTTP/2: a slice held past the body's " ^ what ^ " does not change")
        ~config:h2_only
        (fun client ->
          (Vrun.hosts :=
             fun _ ->
               Vrun.Serve
                 (fun () ->
                   let s = Server.raw ignore in
                   Server.send s (Server.frame ~typ:4 ~flags:0 ~stream:0 "");
                   s));
          Vrun.spawn () (fun () ->
              let* () = wait_for 0.1 in
              let s = (the_socket ()).server in
              Server.send s (Server.frame ~typ:1 ~flags:4 ~stream:1 "\x88");
              let* () = wait_for 0.1 in
              Server.send s
                (Server.frame ~typ:0 ~flags:0 ~stream:1 (String.make 16000 'a'));
              let* () = wait_for 2. in
              Server.send s (Server.frame ~typ:1 ~flags:4 ~stream:3 "\x88");
              for _ = 1 to 8 do
                Server.send s
                  (Server.frame ~typ:0 ~flags:0 ~stream:3
                     (String.make 16000 'b'))
              done;
              Server.send s (Server.frame ~typ:0 ~flags:1 ~stream:3 "");
              Vrun.return ());
          let* r =
            Client.send client ?total_timeout:deadline `GET
              "http://example.test/a"
          in
          match r with
          | Error e ->
              print "/a: %s" (C.error_to_string e);
              Vrun.return ()
          | Ok resp -> (
              Option.iter (Client.Body.set_idle_timeout resp.body) idle;
              let* slice = Client.Body.next_slice resp.body in
              match slice with
              | Ok (Some { buf; off; len }) ->
                  let same () =
                    Bigstringaf.substring buf ~off ~len = String.make len 'a'
                  in
                  print "a slice of %d bytes at %gs, as sent: %b" len
                    (Vrun.now ()) (same ());
                  let* () = wait_for 1.5 in
                  let* r = get client "http://example.test/b" in
                  let* () =
                    match r with
                    | Error e ->
                        print "/b: %s" (C.error_to_string e);
                        Vrun.return ()
                    | Ok r ->
                        let* b = Client.Body.to_string r.body in
                        print "/b: %s"
                          (match b with
                          | Ok b -> Printf.sprintf "%d bytes" (String.length b)
                          | Error e -> C.error_to_string e);
                        Vrun.return ()
                  in
                  print "the slice at %gs, as sent: %b" (Vrun.now ()) (same ());
                  let* next = Client.Body.next_slice resp.body in
                  print "then: %s"
                    (match next with
                    | Ok _ -> "more"
                    | Error e -> C.error_to_string e);
                  Vrun.return ()
              | _ ->
                  print "no slice";
                  Vrun.return ())))
    [ ("deadline", Some 1., None); ("idle timeout", None, Some 1.) ]

let () =
  test "Keep-Alive: timeout=5 on the second response: closed 4 s after it"
    (fun client ->
      let n = ref 0 in
      serve (fun _ _ reqd ->
          incr n;
          respond reqd `OK "ok"
            ~headers:(if !n = 1 then [] else [ ("Keep-Alive", "timeout=5") ]));
      let* () = fetch client "http://example.test/1" in
      let* () = wait_for 1. in
      let* () = fetch client "http://example.test/2" in
      let* () = wait_for 3.9 in
      print "at %gs, open: %d" (Vrun.now ()) (Client.connections client);
      let* () = wait_for 0.2 in
      print "at %gs, open: %d" (Vrun.now ()) (Client.connections client);
      Vrun.return ())

(* Connections whose writing is over, while the server keeps its side open:
   they leave the pool at once, and close once their requests are done. *)

let () =
  test
    "HTTP/1.1: an answer to a stream that goes on ends the connection, though \
     the server keeps it open"
    ~config:{ C.default_config with max_connections = 1 } (fun client ->
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               let answered = ref false in
               let rec s =
                 lazy
                   (Server.raw (fun _ ->
                        if not !answered then (
                          answered := true;
                          Server.send (Lazy.force s)
                            "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok")))
               in
               Lazy.force s));
      let next () =
        let* () = wait_for 1. in
        Vrun.return (Some "piece")
      in
      let* () =
        report "/upload" client
          (post_ "/upload" (Stream { length = None; next; release = ignore }))
      in
      let* () = wait_for 0.1 in
      print "open: %d, its socket closed: %b"
        (Client.connections client)
        (the_socket ()).closed;
      report ~timeout:1. "/next" client (post_ "/next" (String "2nd")))

let () =
  test
    "HTTP/2: a connection whose writes fail leaves the pool, and its answered \
     request goes on" ~config:{ h2_only with max_connections = 1 }
    (fun client ->
      let n = ref 0 in
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               incr n;
               let conn = !n in
               Server.create
                 ~h2:(fun reqd ->
                   if conn = 1 then (
                     let w =
                       H2.Reqd.respond_with_streaming reqd
                         (H2.Response.create `OK)
                     in
                     H2.Body.Writer.write_string w "the beginning, ";
                     Vrun.after 2. (fun () ->
                         H2.Body.Writer.write_string w "the end";
                         H2.Body.Writer.close w))
                   else
                     H2.Reqd.respond_with_string reqd (H2.Response.create `OK)
                       "ok")
                 (fun _ -> assert false)));
      Vrun.spawn () (fun () ->
          report "/long" client { (post_ "/long" Empty) with Req.meth = `GET });
      let* () = wait_for 0.5 in
      let first = the_socket () in
      Vrun.break first;
      let* () = report "/a" client (post_ "/a" (String "a")) in
      let* () = report "/b" client (post_ "/b" (String "b")) in
      let* () = wait_for 3. in
      print "open: %d, the first's socket closed: %b"
        (Client.connections client)
        first.closed;
      Vrun.return ())

(* [queue_timeout] counts the wait for a busy connection, not the time to open
   one. A connection takes 1 s to open here, and an answer 2 s. *)
let () =
  print "== queue_timeout, and connections that open slowly";
  let run label ?(max_connections = 8) ?(requests = 1) ?timeout ?cancel_first
      queue_timeout =
    Vrun.reset ();
    print " %s:" label;
    (Vrun.hosts :=
       fun _ ->
         Vrun.Slow
           ( 1.,
             fun () ->
               Server.create (fun reqd ->
                   Vrun.after 2. (fun () -> respond reqd `OK "ok")) ));
    Vrun.run (fun () ->
        let client =
          Client.create ~tls:C.No_tls
            ~config:
              {
                C.default_config with
                queue_timeout;
                max_connections;
                protocols = [ `Http1 ];
                cleartext = C.Cleartext_anywhere;
                proxy = C.No_proxy;
              }
            ()
        in
        let one i =
          let t0 = Vrun.now () in
          let* r = get ?timeout client "http://example.test/" in
          match r with
          | Error e ->
              print "  %d: %s, after %gs" i (C.error_to_string e)
                (Vrun.now () -. t0);
              Vrun.return ()
          | Ok resp ->
              let* _ = Client.Body.to_string resp.body in
              print "  %d: %d, after %gs" i resp.status (Vrun.now () -. t0);
              Vrun.return ()
        in
        let all = List.init requests (fun i -> one (i + 1)) in
        let* () =
          match (cancel_first, all) with
          | Some d, first :: _ ->
              Vrun.after d (fun () -> first.Vrun.cancel ());
              Vrun.catch
                (fun () -> first)
                (fun e ->
                  print "  1: %s" (show_exn e);
                  Vrun.return ())
          | _ -> Vrun.return ()
        in
        let* () =
          List.fold_left
            (fun acc p ->
              let* () = acc in
              Vrun.catch (fun () -> p) (fun _ -> Vrun.return ()))
            (Vrun.return ()) all
        in
        print "  opened: %d" (Client.stats client).Httpc.Client.opened;
        Client.close client;
        Vrun.return ());
    Vrun.settle ~d:10. ();
    print "  timers left: %d" (List.length !Vrun.timers)
  in
  run "0.5 s, one request" 0.5;
  run "0 s, one request" 0.;
  run "0.5 s, one connection, two requests" 0.5 ~max_connections:1 ~requests:2;
  run "0 s, one connection, two requests" 0. ~max_connections:1 ~requests:2;
  (* The second one waits 3 s: the first one's connection, then its answer. *)
  run "2.5 s, one connection, two requests" 2.5 ~max_connections:1 ~requests:2;
  run "3.5 s, one connection, two requests" 3.5 ~max_connections:1 ~requests:2;
  (* The connection opens for the second one once the first one leaves. *)
  run "0.7 s, one connection, the first of two cancelled at 0.5 s" 0.7
    ~max_connections:1 ~requests:2 ~cancel_first:0.5;
  run "10 s, and a timeout of 0.3 s" 10. ~timeout:0.3;
  List.iter
    (fun queue_timeout ->
      match
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with queue_timeout }
          ()
      with
      | _ -> print " %g: accepted" queue_timeout
      | exception Invalid_argument m -> print " %g: %s" queue_timeout m)
    [ -1.; Float.nan ]

(* All requests wait for ALPN. Once HTTP/1.1 is chosen only one has a
   connection. Expiring the rest must not build the whole list again for
   each timeout. Measure only dispatch, with ample margin for both runtimes. *)
let () =
  print "== queue_timeout, a batch after ALPN";
  Vrun.reset ();
  (Vrun.hosts :=
     fun _ ->
       Vrun.Slow
         (1., fun () -> Server.create (fun reqd -> respond reqd `OK "ok")));
  Vrun.run (fun () ->
      let client =
        Client.create ~tls:C.Runner_tls
          ~config:
            {
              C.default_config with
              max_connections = 1;
              queue_timeout = 0.;
              proxy = C.No_proxy;
            }
          ()
      in
      let calls =
        List.init 2000 (fun _ -> get client "https://example.test/")
      in
      let before = Gc.allocated_bytes () in
      let* first = List.hd calls in
      let allocated = Gc.allocated_bytes () -. before in
      if allocated > 16_000_000. then
        failwith (Printf.sprintf "dispatch allocated %.0f bytes" allocated);
      let* body = Client.Body.to_string (Result.get_ok first).body in
      let rec count n = function
        | [] -> Vrun.return n
        | call :: rest -> (
            let* r = call in
            match r with
            | Error { C.reason = `Timeout _; sent = false; _ } ->
                count (n + 1) rest
            | _ -> failwith "expected an unsent timeout")
      in
      let* expired = count 0 (List.tl calls) in
      print "first: %s, unsent timeouts: %d" (Result.get_ok body) expired;
      Client.close client;
      Vrun.return ());
  Vrun.settle ()

(* A head deadline runs across the client's own retry. The reused socket
   fails at 1s, and its replacement would answer another second later. *)
let () =
  test "headers_timeout across attempts" (fun client ->
      let url = "http://example.test/" in
      List.iter
        (fun headers_timeout ->
          match Client.send client ~headers_timeout `GET url with
          | exception Invalid_argument _ -> ()
          | _ -> failwith "invalid headers_timeout accepted")
        [ -1.; Float.nan; 1.8e9 ];
      serve (fun _ conn reqd ->
          if conn = 1 then respond reqd `OK "warm"
          else Vrun.after 1. (fun () -> respond reqd `OK "again"));
      let* () = fetch client url in
      let s = the_socket () in
      Vrun.break s;
      Vrun.after 1. (fun () -> Vrun.resets := [ s.server ]);
      let* r =
        Client.send client ~headers_timeout:1.5 ~total_timeout:3. `GET url
      in
      print "after %gs: %s" (Vrun.now ())
        (match r with Ok _ -> "answered" | Error e -> C.error_to_string e);
      Client.close client;
      Vrun.return ())

(* The waiters share one timer, and each still ends in its own time. *)
let () =
  print "== queue_timeout, one timer for all";
  Vrun.reset ();
  (Vrun.hosts :=
     fun _ ->
       Vrun.Serve
         (fun () ->
           Server.create (fun reqd ->
               Vrun.after 5. (fun () -> respond reqd `OK "ok"))));
  Vrun.run (fun () ->
      let client =
        Client.create ~tls:C.No_tls
          ~config:
            {
              C.default_config with
              max_connections = 1;
              queue_timeout = 0.5;
              response_timeout = infinity;
              protocols = [ `Http1 ];
              cleartext = C.Cleartext_anywhere;
              proxy = C.No_proxy;
            }
          ()
      in
      let url = "http://example.test/" in
      let sleep d = Client.Io.sleep client d in
      let first = get client url in
      let* () = sleep 0.1 in
      let timers () = List.length !Vrun.timers in
      let before = timers () in
      let ended = ref [] in
      let batch label n =
        List.init n (fun _ ->
            Vrun.spawn () (fun () ->
                Vrun.catch
                  (fun () ->
                    let* r = get client url in
                    (match r with
                    | Error { reason = `Timeout _; sent = false; _ } -> (
                        let at =
                          Printf.sprintf "%s at %gs" label (Vrun.now ())
                        in
                        ended :=
                          match !ended with
                          | (at', n) :: l when at' = at -> (at, n + 1) :: l
                          | l -> (at, 1) :: l)
                    | _ -> print "expected an unsent timeout");
                    Vrun.return ())
                  (fun _ -> Vrun.return ())))
        |> ignore
      in
      batch "a" 1000;
      let* () = sleep 0.2 in
      batch "b" 1000;
      let* () = sleep 0.1 in
      batch "c" 1000;
      print "3000 wait: timers added: %d" (timers () - before);
      let* () = sleep 1. in
      List.iter (fun (at, n) -> print "%s: %d" at n) (List.rev !ended);
      print "none waits: timers added: %d" (timers () - before);
      (* One that leaves takes the timer with it. *)
      let alone = get client url in
      let* () = sleep 0.1 in
      let waiting = timers () - before in
      alone.Vrun.cancel ();
      let* () = sleep 0.1 in
      print "one waits: %d, cancelled: %d" waiting (timers () - before);
      let* r = first in
      print "first: %s"
        (match r with Ok _ -> "answered" | Error e -> C.error_to_string e);
      Client.close client;
      Vrun.return ());
  Vrun.settle ()

let () =
  test "request: the whole response, and a limit on its body" (fun client ->
      serve (fun _ _ reqd ->
          match (H.Reqd.request reqd).target with
          | "/missing" -> respond reqd `Not_found "nothing here"
          | _ -> respond ~headers:[ ("X-Kind", "test") ] reqd `OK "hello");
      let show ?max ?body meth path =
        let* r =
          Client.request client ?max ?body meth ("http://example.test" ^ path)
        in
        (match r with
        | Ok { status; headers; body } ->
            print "%d, X-Kind: %s, %S" status
              (Option.value (List.assoc_opt "X-Kind" headers) ~default:"none")
              body
        | Error e -> print "%s" (C.error_to_string e));
        Vrun.return ()
      in
      let* () = show `GET "/" in
      let* () = show `POST ~body:(String "x") "/" in
      let* () = show `GET "/missing" in
      show `GET ~max:4 "/")

(* Each way a stream can end: [release] is called once, and by the time that
   the request is over. A stream that [stuck] waits until its release. *)
let () =
  print "== the release of a request's stream";
  let config = { C.default_config with max_connections = 1 } in
  let run label ?(stuck = false) ?(fails = false) ?headers_timeout ?cancel_after
      ?(url = "http://example.test/") ?(before = fun _ -> ()) host =
    Vrun.reset ();
    Vrun.hosts := host;
    let errors = ref 0 in
    let on_error _ =
      incr errors;
      failwith "ignored"
    in
    let client = Client.create ~tls:C.No_tls ~config ~on_error () in
    let released = ref 0 and left = ref 2 and wake = ref ignore in
    let next () =
      if !left > 0 then (
        decr left;
        Vrun.return (Some "piece"))
      else if stuck then
        Vrun.wait (fun k ->
            (wake := fun () -> k None);
            ignore)
      else if fails then Vrun.fail (Failure "no more")
      else Vrun.return None
    in
    let release () =
      incr released;
      !wake ();
      failwith "reported"
    in
    Vrun.run (fun () ->
        before client;
        let p =
          Client.request client ?headers_timeout
            ~body:(Client.stream ~release next)
            `POST url
        in
        Option.iter
          (fun d -> Vrun.after d (fun () -> Vrun.cancel p))
          cancel_after;
        let* r =
          Vrun.catch
            (fun () ->
              let* r = p in
              Vrun.return
                (match r with
                | Ok r -> string_of_int r.status
                | Error e -> C.error_to_string e))
            (fun e -> Vrun.return (Printexc.to_string e))
        in
        print "%s: %s; released: %d" label r !released;
        Client.close client;
        Vrun.return ());
    Vrun.settle ~d:60. ();
    if !released <> 1 then print "  released %d times in the end" !released;
    if !errors <> 1 then print "  %d errors reported" !errors
  in
  let answers ?(after = 0.) () _ =
    Vrun.Serve
      (fun () ->
        Server.create (fun reqd ->
            Vrun.after after (fun () -> respond reqd `OK "ok")))
  in
  run "sent" (answers ~after:1. ());
  run "next fails" ~fails:true (answers ~after:1. ());
  run "answered before its end" ~stuck:true (answers ());
  run "no answer" ~stuck:true ~headers_timeout:1. (answers ~after:9. ());
  run "cancelled" ~stuck:true ~cancel_after:1. (answers ~after:9. ());
  run "no connection" (fun _ -> Vrun.Refuse);
  run "connecting" ~headers_timeout:1. (fun _ -> Vrun.Hang);
  run "not a URL" ~url:"nowhere" (answers ());
  run "client closed" ~before:Client.close (answers ());
  let busy client =
    ignore (get client "http://example.test/first" : _ Vrun.io)
  in
  run "in the queue" ~before:busy ~headers_timeout:1. (answers ~after:9. ());
  run "cancelled in the queue" ~before:busy ~cancel_after:1.
    (answers ~after:9. ())

(* [start_timeout]: the waits for a connection, and nothing else. *)
let () =
  let url = "http://example.test/" in
  let config = { C.default_config with max_connections = 1 } in
  let show client ?headers_timeout ?body start_timeout label =
    let from = Vrun.now () in
    let* r =
      Client.request client ~start_timeout ?headers_timeout ?body
        ~idempotent:true `POST url
    in
    print "%s: %s, after %gs" label
      (match r with
      | Ok r -> string_of_int r.status
      | Error e -> Printf.sprintf "%s [sent = %b]" (C.error_to_string e) e.sent)
      (Float.round ((Vrun.now () -. from) *. 1000.) /. 1000.);
    Vrun.return ()
  in
  List.iter
    (fun (name, config) ->
      test (name ^ ": start_timeout") ~config (fun client ->
          (Vrun.hosts := fun _ -> Vrun.Hang);
          let* () = show client 1. "a host that does not answer" in
          let* () =
            show client 2. ~headers_timeout:1. "headers_timeout first"
          in
          let* () = show client 0. "no wait, no connection" in
          Client.close client;
          Vrun.return ()))
    [ ("HTTP/1.1", config); ("HTTP/2", h2_only) ];
  test "start_timeout: a long upload, a busy connection" ~config (fun client ->
      let delay = ref 0. in
      (* The answer comes once the whole body is there. *)
      serve (fun _ _ reqd ->
          let body = H.Reqd.request_body reqd in
          let rec read () =
            H.Body.Reader.schedule_read body
              ~on_eof:(fun () ->
                Vrun.after !delay (fun () -> respond reqd `OK "ok"))
              ~on_read:(fun _ ~off:_ ~len:_ -> read ())
          in
          read ());
      let left = ref 3 in
      let next () =
        if !left = 0 then Vrun.return None
        else (
          decr left;
          let* () = wait_for 2. in
          Vrun.return (Some "piece"))
      in
      let* () = show client 1. ~body:(Client.stream next) "an upload of 6s" in
      let* () = show client 0. "no wait, a connection ready" in
      delay := 9.;
      Vrun.spawn () (fun () -> fetch client url);
      let* () = wait_for 0.1 in
      let* () = show client 1. "a busy connection" in
      let* () = show client 0. "no wait, a busy connection" in
      wait_for 10.);
  test "start_timeout: the waits of both attempts count, not the first's answer"
    ~config (fun client ->
      let requests = ref 0 in
      serve (fun _ _ reqd ->
          incr requests;
          if !requests = 1 then Vrun.after 0.6 (fun () -> respond reqd `OK "ok"));
      Vrun.spawn () (fun () -> fetch client url);
      let* () = wait_for 0. in
      (* It waits 0.6 s for the connection, which fails 1 s later. Then
         0.4 s are left for the next one, which never opens. *)
      Vrun.after 0.7 (fun () -> Vrun.hosts := fun _ -> Vrun.Hang);
      Vrun.after 1.6 (fun () ->
          let s = the_socket () in
          Vrun.break s;
          Vrun.resets := [ s.server ]);
      show client 1. "two attempts");
  List.iter
    (fun (label, d) ->
      test ("start_timeout: " ^ label) (fun client ->
          (match Client.request client ~start_timeout:d `GET url with
          | exception Invalid_argument m -> print "Invalid_argument: %s" m
          | _ -> print "accepted");
          Vrun.return ()))
    [ ("negative", -1.); ("nan", Float.nan); ("a date", 1.8e9) ]

let () =
  test "close lets the requests that wait for a connection finish"
    ~config:{ C.default_config with max_connections = 1 } (fun client ->
      serve (fun _ conn reqd ->
          Vrun.after 1. (fun () ->
              respond reqd `OK (Printf.sprintf "conn %d" conn)));
      let one label = fetch ~label client "http://example.test/" in
      let first = one "first: " in
      let second = one "second: " in
      Client.close client;
      let* r = get client "http://example.test/" in
      (match r with
      | Error ({ reason = `Client_closed; sent; _ } as e) ->
          print "third: closed, sent: %b, may go again: %b" sent
            (C.is_retryable_unsent e)
      | _ -> print "third: expected Client_closed");
      let* () = first in
      second)

let () =
  test "Body.fold and Body.iter" (fun client ->
      serve (fun _ _ reqd ->
          let w =
            H.Reqd.respond_with_streaming ~flush_headers_immediately:true reqd
              (H.Response.create
                 ~headers:
                   (H.Headers.of_list [ ("transfer-encoding", "chunked") ])
                 `OK)
          in
          List.iteri
            (fun i s ->
              Vrun.after
                (float (i + 1))
                (fun () -> H.Body.Writer.write_string w s))
            [ "one"; "two"; "three" ];
          Vrun.after 4. (fun () -> H.Body.Writer.close w));
      let pause d =
        Vrun.wait (fun k ->
            Vrun.after d k;
            ignore)
      in
      let read ?read_timeout label f =
        let* r =
          Vrun.catch
            (fun () ->
              let* r =
                Client.with_response client ?read_timeout `GET
                  "http://example.test/" (fun resp ->
                    ok
                      (Vrun.catch
                         (fun () -> f resp.body)
                         (fun e ->
                           let* next = Client.Body.next resp.body in
                           print "%s: then: %s" label
                             (match next with
                             | Ok _ -> "a piece or the end"
                             | Error e -> C.error_to_string e);
                           Vrun.fail e)))
              in
              Vrun.return
                (match Result.join r with
                | Ok s -> s
                | Error e -> C.error_to_string e))
            (fun e -> Vrun.return (Printexc.to_string e))
        in
        print "%s: %s (at %gs)" label r (Vrun.now ());
        Vrun.return ()
      in
      let* () =
        read "fold" (fun b ->
            Client.Body.fold b ~init:"" (fun acc s ->
                let* () = pause 2. in
                Vrun.return (acc ^ "[" ^ s ^ "]")))
      in
      let* () =
        read "iter" (fun b ->
            let* r =
              Client.Body.iter b (fun s ->
                  print "  %s" s;
                  Vrun.return ())
            in
            Vrun.return (Result.map (fun () -> "done") r))
      in
      let* () =
        read "a timeout" ~read_timeout:0.5 (fun b ->
            Client.Body.fold b ~init:"" (fun acc s -> Vrun.return (acc ^ s)))
      in
      read "f fails" (fun b ->
          Client.Body.fold b ~init:"" (fun _ _ -> Vrun.fail (Failure "no"))))

(* [with_response] returns the function's result. *)
let () =
  test "with_response: the function's result" (fun client ->
      serve (fun _ _ reqd -> respond reqd `OK "0123456789");
      let one label f =
        let* r = Client.with_response client `GET "http://example.test/" f in
        print "%s: %s" label
          (match r with Ok s -> s | Error e -> C.error_to_string e);
        Vrun.return ()
      in
      let* () = one "all" (fun r -> Client.Body.to_string r.body) in
      let* () = one "too long" (fun r -> Client.Body.to_string ~max:4 r.body) in
      let* () =
        one "its size" (fun r ->
            let* n =
              Client.Body.fold r.body ~init:0 (fun n s ->
                  Vrun.return (n + String.length s))
            in
            Vrun.return (Result.map string_of_int n))
      in
      (Vrun.hosts := fun _ -> Vrun.Refuse);
      Client.with_response client `GET "http://other.test/" (fun _ ->
          print "not called";
          Vrun.return (Ok ()))
      |> fun r ->
      let* r = r in
      print "no response: %b" (Result.is_error r);
      Vrun.return ())

(* A body that its reader gave up says so: it does not look like an empty
   one. *)
let () =
  List.iter
    (fun (name, config) ->
      test (name ^ ": a body read too late") ?config (fun client ->
          (if config = None then
             serve (fun _ _ reqd ->
                 respond reqd `OK
                   (if (H.Reqd.request reqd).meth = `HEAD then ""
                    else "0123456789"))
           else
             Vrun.hosts :=
               fun _ ->
                 Vrun.Serve
                   (fun () ->
                     Server.create
                       ~h2:(fun reqd ->
                         respond2 reqd `OK
                           (if (H2.Reqd.request reqd).meth = `HEAD then ""
                            else "0123456789"))
                       (fun _ -> assert false)));
          let late label ?(meth = `GET) f =
            let* r =
              Client.with_response client meth "http://example.test/"
                (fun resp ->
                  ok
                    ((* Its body has come. *)
                     let* () = wait_for 0.5 in
                     let* () = f resp.body in
                     Vrun.return resp.body))
            in
            match r with
            | Error e ->
                print "%s: %s" label (C.error_to_string e);
                Vrun.return ()
            | Ok body ->
                let show r =
                  match r with Ok s -> s | Error e -> C.error_to_string e
                in
                let* s = Client.Body.to_string body in
                let* n = Client.Body.next body in
                let* i = Client.Body.iter_slices body ignore in
                let* p = Client.Body.to_string_prefix ~max:4 body in
                print "%s: %s; %s; %s; %s" label
                  (show (Result.map (Printf.sprintf "%S") s))
                  (show
                     (Result.map (function None -> "the end" | Some s -> s) n))
                  (show (Result.map (fun () -> "the end") i))
                  (show (Result.map (fun (s, _) -> Printf.sprintf "%S" s) p));
                Vrun.return ()
          in
          let nothing _ = Vrun.return () in
          let* () = late "unread" nothing in
          let* () = late "HEAD" ~meth:`HEAD nothing in
          let* () =
            late "a piece read" (fun b ->
                let* _ = Client.Body.next b in
                Vrun.return ())
          in
          let* () =
            late "all read" (fun b ->
                let* _ = Client.Body.to_string b in
                Vrun.return ())
          in
          late "aborted" (fun b ->
              Client.Body.abort b;
              Vrun.return ())))
    [ ("HTTP/1.1", None); ("HTTP/2", Some h2_only) ]

(* What came before an error of an HTTP/2 stream goes to the caller first,
   however late it reads. The first stream of the connection is 1. *)

let h2_frame ~typ ?(flags = 0) payload =
  let b = Bytes.make 9 '\000' in
  Bytes.set_uint16_be b 1 (String.length payload);
  Bytes.set_uint8 b 3 typ;
  Bytes.set_uint8 b 4 flags;
  Bytes.set_uint8 b 8 1;
  Bytes.to_string b ^ payload

(* [:status: 200], then [content-encoding: gzip] as a literal. *)
let head_frame ?(gzip = false) () =
  h2_frame ~typ:1 ~flags:4
    (if gzip then "\x88\x00\x10content-encoding\x04gzip" else "\x88")

let data_frame = h2_frame ~typ:0
let reset_frame code = Server.rst_stream ~stream:1 ~code

(* The server sends [sends], each at its time. *)
let sending sends =
  serve2 (fun server conn reqd ->
      match (H2.Reqd.request reqd).target with
      | "/" ->
          List.iter
            (fun (at, s) ->
              if at = 0. then Server.inject server s
              else Vrun.after at (fun () -> Server.inject server s))
            sends
      | _ -> respond2 reqd `OK (Printf.sprintf "conn %d" conn))

let () =
  let case label ?(wait = 0.) sends =
    test ("HTTP/2: a stream reset after data: " ^ label) ~tls:C.Runner_tls
      (fun client ->
        sending sends;
        let* r = get client "https://example.test/" in
        match r with
        | Error e ->
            print "%s" (C.error_to_string e);
            Vrun.return ()
        | Ok resp ->
            let* () = if wait > 0. then sleep wait else Vrun.return () in
            let* () = read_chunks "" resp in
            (* The error stays, and the connection goes on. *)
            let* () = read_chunks "again: " resp in
            fetch client "https://example.test/next")
  in
  let two = data_frame "one" ^ data_frame "two" in
  List.iter
    (fun code ->
      case
        (Printf.sprintf "in one read, code %d" code)
        [ (0., head_frame () ^ two ^ reset_frame code) ])
    [ 0; 2; 7 ];
  case "while a read waits" [ (0., head_frame ()); (1., two ^ reset_frame 2) ];
  case "a late reader" ~wait:5.
    [ (0., head_frame ()); (1., two); (2., reset_frame 2) ];
  case "no data" ~wait:5. [ (0., head_frame ()); (1., reset_frame 2) ]

let () =
  test "HTTP/2: a stream reset after data: iter_slices, to_string, abort"
    ~tls:C.Runner_tls (fun client ->
      let read label f =
        sending [ (0., head_frame () ^ data_frame "one" ^ reset_frame 2) ];
        (* A connection of its own: the stream is 1. *)
        let client = Client.create ~tls:C.Runner_tls () in
        let* r = get client "https://example.test/" in
        match r with
        | Error e ->
            print "%s: %s" label (C.error_to_string e);
            Vrun.return ()
        | Ok resp ->
            let* s = f resp.body in
            print "%s: %s" label s;
            let* () = fetch client "https://example.test/next" in
            Client.close client;
            Vrun.return ()
      in
      ignore client;
      let show = function Ok s -> s | Error e -> C.error_to_string e in
      let* () =
        read "iter_slices" (fun b ->
            let got = Buffer.create 16 in
            let* r =
              Client.Body.iter_slices b (fun { buf; off; len } ->
                  Buffer.add_string got (Bigstringaf.substring buf ~off ~len))
            in
            Vrun.return
              (Printf.sprintf "%S, %s" (Buffer.contents got)
                 (show (Result.map (fun () -> "the end") r))))
      in
      let* () =
        read "to_string" (fun b ->
            let* r = Client.Body.to_string b in
            Vrun.return (show r))
      in
      read "abort" (fun b ->
          Client.Body.abort b;
          let* r = Client.Body.to_string b in
          Vrun.return (show r)))

let () =
  test "HTTP/2: a stream reset after data: gzip" ~tls:C.Runner_tls
    ~config:{ C.default_config with decompress = true } (fun client ->
      let z = gzip_compress (String.make 100_000 'x') in
      (* All of the compressed bytes but the last four: all of the data,
         in slices that the decoder gives one at a time. *)
      sending
        [
          ( 0.,
            head_frame ~gzip:true ()
            ^ data_frame (String.sub z 0 (String.length z - 4)) );
          (2., reset_frame 2);
        ];
      let* r = get client "https://example.test/" in
      match r with
      | Error e ->
          print "%s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp ->
          let rec go n =
            let* c = Client.Body.next resp.body in
            match c with
            | Ok (Some s) ->
                (* The reset comes after the first slice. *)
                let* () = if n = 0 then sleep 5. else Vrun.return () in
                go (n + String.length s)
            | Ok None ->
                print "%d bytes, the end" n;
                Vrun.return ()
            | Error e ->
                print "%d bytes, %s" n (C.error_to_string e);
                Vrun.return ()
          in
          go 0)

let () =
  test "HTTP/2: the connection lost after data, a late reader" ~tls:C.Runner_tls
    (fun client ->
      serve2 (fun server _ _ ->
          Server.inject server (head_frame () ^ data_frame "one");
          Vrun.after 1. (fun () -> Server.close server));
      let* r = get client "https://example.test/" in
      match r with
      | Error e ->
          print "%s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp ->
          let* () = sleep 5. in
          read_chunks "" resp)

let () =
  test "HTTP/2: a stream reset after data ends the upload at once"
    ~tls:C.Runner_tls (fun client ->
      sending [ (0., head_frame () ^ data_frame "one"); (3., reset_frame 2) ];
      let next () =
        let* () = sleep 1. in
        Vrun.return (Some "piece")
      in
      let release () = print "released at %gs" (Vrun.now ()) in
      let* r =
        Client.send client `POST "https://example.test/"
          ~body:(Client.Stream { next; length = None; release })
      in
      match r with
      | Error e ->
          print "%s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp ->
          let* () = sleep 10. in
          read_chunks "" resp)

let () =
  test "HTTP/2, PINGs while busy: none for a slow reader" ~tls:C.Runner_tls
    ~config:busy (fun client ->
      (* More than the stream's window: the server waits for the reader. *)
      serve2 (fun _ _ reqd -> respond2 reqd `OK (String.make 6_000_000 'x'));
      let* r = get client "https://example.test/" in
      match r with
      | Error e ->
          print "%s" (C.error_to_string e);
          Vrun.return ()
      | Ok resp ->
          let rec go n =
            let* c = Client.Body.next resp.body in
            match c with
            | Ok (Some s) ->
                let before = n / 1_000_000 and n = n + String.length s in
                let* () =
                  if n / 1_000_000 > before then sleep 90. else Vrun.return ()
                in
                go n
            | Ok None ->
                print "%d bytes at %gs, busy pings: %d" n (Vrun.now ())
                  (Client.stats client).busy_pings;
                Vrun.return ()
            | Error e ->
                print "%d bytes, %s" n (C.error_to_string e);
                Vrun.return ()
          in
          go 0)

(* The code of a reset, apart from the connection's own errors. *)
let () =
  let goaway = Server.goaway ~last:1 ~code:2 in
  let bad_ping = h2_frame ~typ:6 (String.make 8 '\000') in
  let part = head_frame () ^ data_frame "one" in
  List.iter
    (fun (label, sent, close) ->
      test ("HTTP/2: the reason, " ^ label) ~tls:C.Runner_tls (fun client ->
          serve2 (fun server _ _ ->
              Server.inject server sent;
              if close then Vrun.after 1. (fun () -> Server.close server));
          let* r = get client "https://example.test/" in
          let* r =
            match r with
            | Error _ as e -> Vrun.return e
            | Ok resp -> Client.Body.to_string resp.body
          in
          (match r with
          | Ok s -> print "%S" s
          | Error e ->
              print "%s, sent: %b, may go again: %b"
                (match e.reason with
                | `Reset code -> Printf.sprintf "`Reset %d" code
                | `Failed m -> Printf.sprintf "`Failed %S" m
                | `Refused -> "`Refused"
                | _ -> "another")
                e.sent (C.is_retryable_unsent e);
              print "%s" (C.error_to_string e));
          Vrun.return ()))
    [
      ("reset with CANCEL before the response", reset_frame 8, false);
      ("reset with INTERNAL_ERROR in the body", part ^ reset_frame 2, false);
      ("reset with NO_ERROR before the response", reset_frame 0, false);
      ("reset with REFUSED_STREAM in the body", part ^ reset_frame 7, false);
      ("reset with an unknown code", h2_frame ~typ:3 "\xff\xff\xff\xf0", false);
      ("GOAWAY with INTERNAL_ERROR", part ^ goaway, false);
      ("a frame that breaks HTTP/2", part ^ bad_ping, false);
      ("the connection closes in the body", part, true);
    ]

(* The connections' events, and the list of the connections. *)
let events name ?(tls = C.Runner_tls) ?(config = C.default_config) f =
  print "== events: %s" name;
  Vrun.reset ();
  let on_event (e : C.event) =
    print "  at %gs, %d (%s:%d): %s" (Vrun.now ()) e.connection e.host e.port
      (match e.what with
      | `Connected `Http1 -> "connected, HTTP/1.1"
      | `Connected `Http2 -> "connected, HTTP/2"
      | `Connect_failed m -> "failed to connect: " ^ m
      | `Connect_timeout { after; phase } ->
          Printf.sprintf "no connection in %gs, phase: %s" after
            (match phase with
            | `Tcp -> "TCP"
            | `Proxy -> "proxy"
            | `Tls -> "TLS"
            | `Http2 -> "HTTP/2")
      | `Goaway { last_stream; code; debug } ->
          Printf.sprintf "GOAWAY, last stream %d, code %d, %d bytes: %S"
            last_stream code (String.length debug)
            (String.sub debug 0 (min 8 (String.length debug)))
      | `Ping_sent `Busy -> "PING, busy"
      | `Ping_sent `Idle -> "PING, idle"
      | `Ping_sent `Check -> "PING, check"
      | `Ping_acked d -> Printf.sprintf "answered in %gs" d
      | `Closed None -> "closed"
      | `Closed (Some m) -> "closed: " ^ m)
  in
  let client = Client.create ~tls ~config ~on_event () in
  Vrun.run (fun () -> f client);
  Vrun.settle ~d:200. ();
  print "  listed at the end: %d" (List.length (Client.connection_list client))

let list client =
  List.iter
    (fun (c : C.connection_info) ->
      print "  listed: %d (%s:%d), %s, requests: %d, age: %gs%s" c.connection
        c.host c.port
        (match c.protocol with
        | None -> "opening"
        | Some `Http1 -> "HTTP/1.1"
        | Some `Http2 -> "HTTP/2")
        c.requests c.age
        (if c.leaving then ", leaving" else ""))
    (Client.connection_list client)

let () =
  events "HTTP/1.1, closed once idle, and by the server" ~tls:C.No_tls
    (fun client ->
      serve (fun _ conn reqd ->
          respond reqd `OK
            ~headers:(if conn = 2 then [ ("Connection", "close") ] else [])
            (Printf.sprintf "conn %d" conn));
      let* () = fetch client "http://example.test/" in
      list client;
      let* () = sleep 100. in
      fetch client "http://example.test/")

let () =
  events "HTTP/2, GOAWAY with a stream in progress" (fun client ->
      serve2 (fun server conn reqd ->
          if conn = 1 then (
            stream2 reqd [ (0., "a"); (5., "b") ];
            Vrun.after 1. (fun () ->
                Server.inject server
                  (Server.frame ~typ:7 ~flags:0 ~stream:0
                     ("\000\000\000\001\000\000\000\000" ^ String.make 2000 'd'))))
          else respond2 reqd `OK "next");
      Vrun.spawn () (fun () ->
          stream_get client "  " "https://example.test/stream");
      let* () = sleep 2. in
      list client;
      let* () = fetch ~label:"  " client "https://example.test/next" in
      list client;
      sleep 10.)

let () =
  events "a server that breaks HTTP/2" (fun client ->
      serve2 (fun server _ _ ->
          Server.inject server
            (Server.frame ~typ:6 ~flags:0 ~stream:1 (String.make 8 '\000')));
      fetch ~label:"  " client "https://example.test/")

let () =
  events "PINGs, then a server that is gone" ~config:busy (fun client ->
      serve2 (fun server _ reqd ->
          stream2 reqd [ (0., "a"); (100., "b") ];
          Vrun.after 30. (fun () -> server.silent <- true));
      stream_get client "  " "https://example.test/")

let () =
  events "a PING after a timeout, and after a cancel" (fun client ->
      serve2 (fun _ _ reqd ->
          match (H2.Reqd.request reqd).target with
          | "/slow" -> ()
          | _ -> respond2 reqd `OK "ok");
      let* () =
        fetch ~timeout:1. ~label:"  " client "https://example.test/slow"
      in
      let* () = sleep 1. in
      let p = Client.request client `GET "https://example.test/slow" in
      let* () = sleep 1. in
      Vrun.cancel p;
      let* () = sleep 1. in
      fetch ~label:"  " client "https://example.test/")

(* After a cancel: see [check_alive]. *)
let after_cancel name ?config f =
  events ("after a cancel, " ^ name) ?config (fun client ->
      Vrun.latency := 0.05;
      serve2 (fun server conn reqd ->
          match (H2.Reqd.request reqd).target with
          | "/slow" -> ()
          | "/dead" -> server.silent <- true
          | "/deaf" ->
              (* It loses the PING, then sends something. *)
              server.silent <- true;
              Vrun.after 1.5 (fun () ->
                  server.silent <- false;
                  Server.inject server
                    (Server.frame ~typ:8 ~flags:0 ~stream:0 "\000\000\000\001"))
          | "/stream" -> stream2 reqd (List.init 6 (fun _ -> (0.5, "x")))
          | "/quiet" -> stream2 reqd [ (0., "a"); (30., "b") ]
          | _ -> respond2 reqd `OK (Printf.sprintf "conn %d" conn));
      let call label =
        let start = Vrun.now () in
        let* () = fetch ~label:("  " ^ label ^ ": ") client "https://e.test/" in
        print "    in %.0f ms" ((Vrun.now () -. start) *. 1000.);
        Vrun.return ()
      in
      let cancelled ?(after = 0.02) path =
        let p = Client.request client `GET ("https://e.test" ^ path) in
        let* () = sleep after in
        Vrun.cancel p;
        Vrun.return ()
      in
      let* () = call "first" in
      let* () = sleep 1. in
      f client ~call ~cancelled)

let () =
  after_cancel "the next request does not wait" (fun _ ~call ~cancelled ->
      let* () = cancelled "/slow" in
      call "next")

let () =
  after_cancel "after a second of silence, it waits" (fun _ ~call ~cancelled ->
      let* () = cancelled ~after:1.5 "/slow" in
      call "next")

let () =
  after_cancel "a server that is gone" (fun _ ~call ~cancelled ->
      let* () = cancelled "/dead" in
      Vrun.spawn () (fun () -> call "at once");
      let* () = sleep 1.5 in
      call "later")

let () =
  after_cancel "a byte ends the wait, not the PING's answer"
    (fun _ ~call ~cancelled ->
      let* () = cancelled "/deaf" in
      let* () = sleep 1.1 in
      let* () = call "next" in
      sleep 10.)

let () =
  after_cancel "no PING if the server has sent something since"
    (fun client ~call ~cancelled ->
      Vrun.spawn () (fun () -> stream_get client "  " "https://e.test/stream");
      let* () = sleep 0.6 in
      let* () = cancelled ~after:2. "/slow" in
      let* () = call "next" in
      sleep 10.)

let () =
  after_cancel "three PINGs at most without a response"
    (fun client ~call ~cancelled ->
      Vrun.spawn () (fun () -> stream_get client "  " "https://e.test/quiet");
      let* () = sleep 1. in
      let rec go n =
        if n = 0 then Vrun.return ()
        else
          let* () = cancelled "/slow" in
          let* () = sleep 1. in
          go (n - 1)
      in
      let* () = go 5 in
      print "  a response";
      let* () = call "next" in
      let* () = go 4 in
      print "  a second of silence";
      let* () = cancelled ~after:1.5 "/slow" in
      let* () = call "next" in
      list client;
      sleep 40.)

let () =
  after_cancel "the idle PINGs count too" (fun _ ~call:_ ~cancelled ->
      cancelled "/slow");
  after_cancel "unless the configuration asks for more"
    ~config:{ C.default_config with http2_idle_timeout = 170. }
    (fun _ ~call:_ ~cancelled -> cancelled "/slow")

let () =
  events "no connection" ~tls:C.No_tls (fun client ->
      (Vrun.hosts :=
         fun (host, _) -> if host = "slow.test" then Hang else Refuse);
      let* () = fetch ~label:"  " client "http://example.test/" in
      fetch ~label:"  " client "http://slow.test/")

(* What a connection was doing when [connect_timeout] passed. *)
let () =
  let ocaml_tls = C.Ocaml_tls (fun ?ip:_ ~host:_ _ -> Ok None) in
  let timeout name ?tls ?(config = C.default_config) hosts url =
    events ("connect_timeout, " ^ name) ?tls
      ~config:{ config with connect_timeout = 5. } (fun client ->
        hosts ();
        fetch ~label:"  " client url)
  in
  let hang () = Vrun.hosts := fun _ -> Hang in
  let silent () = Vrun.hosts := fun _ -> Serve (fun () -> Server.raw ignore) in
  let proxy =
    {
      C.default_config with
      proxy = Proxy { url = "http://proxy.test:3128"; no_proxy = "" };
    }
  in
  timeout "a host that does not answer" ~tls:C.No_tls hang
    "http://example.test/";
  timeout "ocaml-tls's handshake" ~tls:ocaml_tls silent "https://example.test/";
  timeout "no HTTP/2 settings" ~tls:C.No_tls
    ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
    silent "http://example.test/";
  timeout "no HTTP/2 settings after the driver's TLS" ~tls:C.Runner_tls
    (fun () ->
      Vrun.hosts :=
        fun _ ->
          Serve
            (fun () ->
              let server =
                Server.create ~h2:(fun _ -> ()) (fun _ -> assert false)
              in
              server.silent <- true;
              server))
    "https://example.test/";
  timeout "a proxy that does not answer" ~tls:ocaml_tls ~config:proxy hang
    "https://example.test/";
  timeout "a proxy that opens no tunnel" ~tls:ocaml_tls ~config:proxy silent
    "https://example.test/";
  timeout "a tunnel, then no TLS" ~tls:ocaml_tls ~config:proxy
    (fun () -> serve_raw (fun _ -> [ "HTTP/1.1 200 OK\r\n\r\n" ]))
    "https://example.test/"

let () =
  events "the client closed while a connection opens" ~tls:C.No_tls
    (fun client ->
      (Vrun.hosts := fun _ -> Hang);
      Vrun.spawn () (fun () ->
          fetch ~timeout:2. ~label:"  " client "http://example.test/");
      let* () = sleep 1. in
      list client;
      Client.close client;
      sleep 50.)

let () =
  print "== events: a function that raises";
  Vrun.reset ();
  let client =
    Client.create ~tls:C.No_tls
      ~on_event:(fun _ -> failwith "on_event")
      ~on_error:(fun e -> print "  on_error: %s" (Printexc.to_string e))
      ()
  in
  Vrun.run (fun () ->
      serve (fun _ _ reqd -> respond reqd `OK "ok");
      fetch ~label:"  " client "http://example.test/");
  Client.close client;
  Vrun.settle ()

(* start_timeout = 0. is reported as Start_timeout even when queue_timeout = 0. *)
let () =
  print "== start_timeout 0 with queue_timeout 0";
  Vrun.reset ();
  let client =
    Client.create ~tls:C.No_tls
      ~config:
        {
          C.default_config with
          max_connections = 1;
          queue_timeout = 0.;
          protocols = [ `Http1 ];
          cleartext = C.Cleartext_anywhere;
          proxy = C.No_proxy;
        }
      ()
  in
  Vrun.run (fun () ->
      serve (fun _ _ reqd -> Vrun.after 5. (fun () -> respond reqd `OK "ok"));
      let first = get client "http://example.test/" in
      let* () = sleep 0.1 in
      let* r =
        Client.send client ~start_timeout:0. `GET "http://example.test/"
      in
      print "  second: %s"
        (match r with
        | Ok _ -> "ok"
        | Error { reason = `Timeout { phase = _; limit = `Start_timeout }; _ }
          ->
            "Start_timeout"
        | Error { reason = `Timeout { phase = _; limit = `Queue_timeout }; _ }
          ->
            "Queue_timeout"
        | Error e -> C.error_to_string e);
      Client.close client;
      let* _ = first in
      Vrun.return ());
  Vrun.settle ()

(* Requests made before [close] go on, even if they need another connection. *)
let () =
  let test name script =
    print "== close, then %s" name;
    List.iter
      (fun closes ->
        Vrun.reset ();
        let client =
          Client.create ~tls:C.No_tls
            ~config:
              {
                C.default_config with
                max_connections = 1;
                protocols = [ `Http1 ];
                cleartext = C.Cleartext_anywhere;
                proxy = C.No_proxy;
              }
            ()
        in
        let get label = fetch ~label client "http://example.test/" in
        Vrun.run (fun () ->
            script get (fun () -> if closes then Client.close client));
        Client.close client;
        Vrun.settle ();
        print "  connections: %d, timers: %d"
          (Client.connections client)
          (List.length !Vrun.timers))
      [ false; true ]
  in
  (* The server answers each request after 0.2 s, and closes. *)
  test "a request that waits" (fun get close ->
      serve (fun server _ reqd ->
          Vrun.after 0.2 (fun () ->
              if not server.Server.out_closed then (
                respond reqd `OK "ok";
                Vrun.after 0.01 (fun () -> Server.close server))));
      Vrun.after 0.1 close;
      let first = get "  first: " in
      let* () = get "  second: " in
      first);
  (* It closes the first connection instead of answering its second request. *)
  test "a request sent again" (fun get close ->
      let n = ref 0 in
      serve (fun server _ reqd ->
          incr n;
          if !n = 2 then Vrun.after 0.2 (fun () -> Server.close server)
          else respond reqd `OK "ok");
      let* () = get "  first: " in
      Vrun.after 0.1 close;
      get "  second: ")
