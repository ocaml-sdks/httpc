open Httpc_test_support
(* Httpc.Client on the virtual runner (Vrun): the pool, its queue and its
   limits, timeouts, cancellation, request bodies, errors, and both kinds
   of TLS. *)

module C = Httpc.Client
module Client = C.Make (Vrun)
module H = Httpun

let print fmt = Printf.printf (fmt ^^ "\n%!")
let ( let* ) = Vrun.bind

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
  Client.send client ?timeout
    { meth = "GET"; url; headers = []; body = Client.Empty }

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

let test name ?(config = C.default_config) f =
  print "== %s" name;
  Vrun.reset ();
  let client = Client.create ~config () in
  Vrun.run (fun () -> f client);
  Vrun.settle ();
  print "connections opened: %d, open: %d" (Client.opened client)
    (Client.connections client)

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
  test "an idle connection closes after idle_timeout" (fun client ->
      serve (fun _ _ reqd -> respond reqd `OK "ok");
      let* () = fetch client "http://example.test/" in
      print "open after the request: %d" (Client.connections client);
      Vrun.wait (fun k ->
          Vrun.after 31. k;
          ignore))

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
  test "a streamed request body, chunked" (fun client ->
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
      let chunks = ref [ "one, "; "two, "; "three" ] in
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
          {
            meth = "POST";
            url = "http://example.test/";
            headers = [];
            body = Client.Stream { length = None; next };
          }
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
  test "a reused connection closed before the response" (fun client ->
      serve (fun s _ reqd ->
          if (H.Reqd.request reqd).target = "/1" then respond reqd `OK "first"
          else Server.close s);
      let* () = fetch client "http://example.test/1" in
      fetch client "http://example.test/2")

let () =
  test "a request body that fails" (fun client ->
      serve (fun _ _ _ -> ());
      let next () = Vrun.fail (Failure "the file went away") in
      let* r =
        Client.send client
          {
            meth = "PUT";
            url = "http://example.test/";
            headers = [];
            body = Client.Stream { length = Some 10L; next };
          }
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
              {
                meth = "PUT";
                url = "http://example.test/";
                headers = [];
                body = Client.Stream { length = Some 10L; next };
              }
          in
          (match r with
          | Error e -> print "%s" (C.error_to_string e)
          | Ok _ -> print "a response?");
          Vrun.return ()))
    [
      ("a request body shorter than its length", [ "12345"; "678" ]);
      ("a request body longer than its length", [ "12345"; "678"; "9abc" ]);
    ]

let () =
  test "https without TLS configured" (fun client ->
      fetch client "https://example.test/")

let () =
  test "https with the runner's TLS"
    ~config:{ C.default_config with tls = Runner_tls } (fun client ->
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
    ~config:{ C.default_config with tls = Ocaml_tls authenticator }
    (fun client ->
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               Server.create ~tls:server_tls (fun reqd ->
                   respond reqd `OK "over ocaml-tls")));
      let* () = fetch client "https://example.test/" in
      fetch client "https://example.test/")

let () =
  test "https with ocaml-tls, a certificate for another name"
    ~config:{ C.default_config with tls = Ocaml_tls authenticator }
    (fun client ->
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

let () =
  test "bad URLs" (fun client ->
      let* () = fetch client "ftp://example.test/" in
      let* () = fetch client "http://example.test:99999/" in
      fetch client "http://user:pw@example.test/")
