open Httpc_test_support
(* httpd against httpc, on the virtual runner (Vrun): each connection is a
   pair of sockets in memory, whose buffers hold [Vrun.pipe_capacity] bytes
   each way. Over HTTP/1.1 and HTTP/2, in clear and over TLS: requests and
   their bodies, responses and theirs, trailers, failures of the handler,
   and clients that leave. *)

module C = Httpc.Client
module Client = C.Make (Vrun)
module S = Httpd.Server.Make (Vrun)

let print fmt = Printf.printf (fmt ^^ "\n%!")
let ( let* ) = Vrun.bind
let return = Vrun.return

(* Lets the tasks ready now run, then the timers due now. *)
let tick () =
  Vrun.wait (fun k ->
      Vrun.after 0. k;
      ignore)

let rec ticks n =
  if n = 0 then return () else Vrun.bind (tick ()) (fun () -> ticks (n - 1))

let server_tls alpn =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:alpn ())

let authenticator =
  X509.Authenticator.chain_of_trust
    ~time:(fun () -> Some (Ptime_clock.now ()))
    [ Certs.ca ]

(* Every connection to any host goes to [server]. *)
let serve server =
  Vrun.hosts :=
    fun _ ->
      Vrun.Pipe (fun socket -> Vrun.spawn () (fun () -> S.serve server socket))

let protocol = function `Http1 -> "HTTP/1.1" | `Http2 -> "HTTP/2"

let test name ?(tls = C.No_tls) ?(protocols = C.default_config.protocols)
    ?server_tls ?(config = Httpd.Server.default_config) handler f =
  print "== %s" name;
  Vrun.reset ();
  let client =
    Client.create ~tls ~config:{ C.default_config with protocols } ()
  in
  let server = S.create ?tls:server_tls ~config () handler in
  serve server;
  (match Vrun.run (fun () -> f client server) with
  | () -> ()
  | exception e -> print "test failed: %s" (Printexc.to_string e));
  Vrun.settle ();
  print "client connections: %d, server connections: %d"
    (Client.connections client)
    (S.connections server)

(* What kind of error, without the libraries' own words. *)
let kind (e : C.error) =
  match e.reason with
  | `Invalid_request _ -> "invalid request"
  | `Url _ -> "url"
  | `Connect _ -> "connect"
  | `Timeout -> "timeout"
  | `Closed_before_response -> "closed before the response"
  | `Malformed_response _ -> "malformed response"
  | `Failed _ -> "failed"
  | `Refused -> "refused"
  | `Body _ -> "the request's body failed"
  | `Decompression _ -> "decompression"
  | `Too_large _ -> "too large"

let request ?(meth = `GET) ?(headers = []) ?(body = Client.Empty) url =
  { Client.meth; url; headers; body }

(* Sends [r], prints the response, its body and its trailers. *)
let fetch ?(label = "") client r =
  let* res = Client.send client r in
  match res with
  | Error e ->
      print "%s%s" label (kind e);
      return ()
  | Ok resp -> (
      let* body = Client.Body.to_string resp.body in
      let shown s =
        if String.length s > 60 then Printf.sprintf "%d bytes" (String.length s)
        else s
      in
      match body with
      | Ok body ->
          let trailers = Client.Body.trailers resp.body in
          print "%s%d %s%s%s" label resp.status (shown body)
            (match List.assoc_opt "x-protocol" resp.headers with
            | Some p -> " over " ^ p
            | None -> "")
            (if trailers = [] then ""
             else
               " trailers: "
               ^ String.concat ", "
                   (List.map (fun (n, v) -> n ^ "=" ^ v) trailers));
          return ()
      | Error e ->
          print "%sbody: %s" label (kind e);
          return ())

(* A handler that says which protocol, method and target, and the length
   of the request's body. *)
let echo (r : S.request) =
  let* body = S.Body.to_string r.body in
  let body =
    match body with
    | Ok s -> s
    | Error e -> "error: " ^ Httpd.Server.error_to_string e
  in
  return
    (S.response
       ~headers:[ ("x-protocol", protocol r.protocol) ]
       200
       (String
          (Printf.sprintf "%s %s %s, %d bytes%s"
             (Navette_kit.Method.to_string r.meth)
             r.target
             (match List.assoc_opt "host" r.headers with
             | Some h -> "to " ^ h
             | None -> "no host")
             (String.length body)
             (if r.https then ", https" else ""))))

let () =
  test "HTTP/1.1 in clear" echo (fun client _ ->
      let* () = fetch client (request "http://example.test/a?b=c") in
      fetch client
        (request ~meth:`POST ~body:(Client.String "hello")
           "http://example.test/post"));
  test "HTTP/2 in clear, by prior knowledge" ~protocols:[ `Http2_cleartext ]
    echo (fun client _ ->
      let* () = fetch client (request "http://example.test/a?b=c") in
      fetch client
        (request ~meth:`POST ~body:(Client.String "hello")
           "http://example.test/post"));
  test "TLS, where ALPN chooses HTTP/2" ~tls:(C.Ocaml_tls authenticator)
    ~server_tls:(server_tls [ "h2"; "http/1.1" ])
    echo
    (fun client _ -> fetch client (request "https://example.test/"));
  test "TLS, where ALPN chooses HTTP/1.1" ~tls:(C.Ocaml_tls authenticator)
    ~server_tls:(server_tls [ "http/1.1" ]) echo (fun client _ ->
      fetch client (request "https://example.test/"));
  test "TLS, without ALPN" ~tls:(C.Ocaml_tls authenticator)
    ~protocols:[ `Http1_1 ] ~server_tls:(server_tls []) echo (fun client _ ->
      fetch client (request "https://example.test/"))

(* Large bodies both ways, through buffers of 64 KiB. *)
let big = String.init 1_000_000 (fun i -> Char.chr (97 + (i mod 26)))

let () =
  let mirror (r : S.request) =
    (* The request's body, back as it comes, piece by piece. *)
    let next () =
      let* piece = S.Body.next r.body in
      match piece with
      | Ok p -> return p
      | Error e -> failwith (Httpd.Server.error_to_string e)
    in
    return (S.response 200 (Stream { length = None; next }))
  in
  let send client =
    let* res =
      Client.send client
        (request ~meth:`PUT
           ~body:
             (Client.Stream
                {
                  length = None;
                  next =
                    (let sent = ref 0 in
                     fun () ->
                       if !sent >= String.length big then return None
                       else
                         let n = min 10_000 (String.length big - !sent) in
                         let s = String.sub big !sent n in
                         sent := !sent + n;
                         return (Some s));
                })
           "http://example.test/mirror")
    in
    match res with
    | Error e ->
        print "%s" (kind e);
        return ()
    | Ok resp ->
        let* body = Client.Body.to_string resp.body in
        (match body with
        | Ok b -> print "%d, the same body: %b" resp.status (b = big)
        | Error e -> print "body: %s" (kind e));
        return ()
  in
  test "a megabyte back, as it comes, over HTTP/1.1" mirror (fun client _ ->
      send client);
  test "a megabyte back, as it comes, over HTTP/2"
    ~protocols:[ `Http2_cleartext ] mirror (fun client _ -> send client)

let () =
  let streamed (_ : S.request) =
    let n = ref 0 in
    let next () =
      incr n;
      return (if !n <= 3 then Some (Printf.sprintf "piece %d;" !n) else None)
    in
    return
      (S.response
         ~trailers:(fun () -> return [ ("grpc-status", "0") ])
         200
         (Stream { length = None; next }))
  in
  test "a stream with trailers, over HTTP/1.1, which drops them" streamed
    (fun client _ -> fetch client (request "http://example.test/"));
  test "a stream with trailers, over HTTP/2" ~protocols:[ `Http2_cleartext ]
    streamed (fun client _ -> fetch client (request "http://example.test/"));
  let sized (_ : S.request) =
    let sent = ref false in
    return
      (S.response 200
         (Stream
            {
              length = Some 5L;
              next =
                (fun () ->
                  if !sent then return None
                  else (
                    sent := true;
                    return (Some "fixed")));
            }))
  in
  test "a stream of a known length" sized (fun client _ ->
      let* () = fetch client (request "http://example.test/") in
      fetch client (request ~meth:`HEAD "http://example.test/"))

let () =
  let failing (r : S.request) =
    if r.target = "/raise" then failwith "the handler failed"
    else
      let n = ref 0 in
      return
        (S.response 200
           (Stream
              {
                length = None;
                next =
                  (fun () ->
                    incr n;
                    if !n > 2 then failwith "the body failed"
                    else return (Some "some "));
              }))
  in
  let both client =
    let* () =
      fetch ~label:"raise: " client (request "http://example.test/raise")
    in
    let* () =
      fetch ~label:"body: " client (request "http://example.test/body")
    in
    fetch ~label:"after: " client (request "http://example.test/raise")
  in
  test "a handler that fails, over HTTP/1.1" failing (fun client _ ->
      both client);
  test "a handler that fails, over HTTP/2" ~protocols:[ `Http2_cleartext ]
    failing (fun client _ -> both client)

(* A handler that answers without reading the request's body. *)
let () =
  let hasty (_ : S.request) = return (S.response 200 (String "no need")) in
  let twice client =
    let* () =
      fetch ~label:"first: " client
        (request ~meth:`POST ~body:(Client.String big) "http://example.test/")
    in
    fetch ~label:"second: " client
      (request ~meth:`POST ~body:(Client.String "small") "http://example.test/")
  in
  test "an unread request body, over HTTP/1.1" hasty (fun client _ ->
      twice client);
  test "an unread request body, over HTTP/2" ~protocols:[ `Http2_cleartext ]
    hasty (fun client _ -> twice client)

(* The client leaves in the middle of a response that does not end. *)
let () =
  let asked = ref 0 in
  let endless (r : S.request) =
    if r.target = "/short" then return (S.response 200 (String "short"))
    else
      return
        (S.response 200
           (Stream
              {
                length = None;
                next =
                  (fun () ->
                    incr asked;
                    let* () = tick () in
                    return (Some (String.make 1000 'x')));
              }))
  in
  let leave client =
    asked := 0;
    let* res = Client.send client (request "http://example.test/") in
    match res with
    | Error e ->
        print "%s" (kind e);
        return ()
    | Ok resp ->
        let* _ = Client.Body.next resp.body in
        Client.Body.abort resp.body;
        let* () = ticks 50 in
        let before = !asked in
        let* () = ticks 50 in
        print "the server stopped asking for the body: %b" (!asked = before);
        fetch ~label:"next: " client (request "http://example.test/short")
  in
  test "a client that leaves, over HTTP/1.1" endless (fun client _ ->
      leave client);
  test "a client that leaves, over HTTP/2" ~protocols:[ `Http2_cleartext ]
    endless (fun client _ -> leave client)

(* An unread body, small enough to be sent in full: the next request on
   the connection comes after it. *)
let () =
  let hasty (r : S.request) =
    return (S.response 200 (String ("no need for " ^ r.target)))
  in
  test "an unread small body, then another request on the connection" hasty
    (fun client _ ->
      let* () =
        fetch client
          (request ~meth:`POST ~body:(Client.String "unread")
             "http://example.test/1")
      in
      fetch client (request "http://example.test/2"))

(* A handler that does not read the request's body yet: how much of a body
   of 10 MB the client could send meanwhile. *)
let () =
  let pulled = ref 0 in
  let total = 10_000_000 in
  let body () =
    pulled := 0;
    Client.Stream
      {
        length = None;
        next =
          (fun () ->
            if !pulled >= total then return None
            else (
              pulled := !pulled + 10_000;
              return (Some (String.make 10_000 'b'))));
      }
  in
  let slow (r : S.request) =
    let* () = ticks 2000 in
    print "before the handler reads, the client gave %d KB" (!pulled / 1000);
    let* b = S.Body.to_string r.body in
    return
      (S.response 200
         (String
            (match b with
            | Ok s -> Printf.sprintf "%d bytes" (String.length s)
            | Error e -> Httpd.Server.error_to_string e)))
  in
  test "a slow reader of the request's body, over HTTP/1.1" slow
    (fun client _ ->
      fetch client (request ~meth:`POST ~body:(body ()) "http://example.test/"));
  test "a slow reader of the request's body, over HTTP/2"
    ~protocols:[ `Http2_cleartext ] slow (fun client _ ->
      fetch client (request ~meth:`POST ~body:(body ()) "http://example.test/"))

(* A client that does not read the response yet: how much of an endless
   body the server produced meanwhile. *)
let () =
  let produced = ref 0 in
  let endless (_ : S.request) =
    produced := 0;
    return
      (S.response 200
         (Stream
            {
              length = None;
              next =
                (fun () ->
                  produced := !produced + 10_000;
                  return (Some (String.make 10_000 'r')));
            }))
  in
  let slow client =
    let* res = Client.send client (request "http://example.test/") in
    match res with
    | Error e ->
        print "%s" (kind e);
        return ()
    | Ok resp ->
        let* () = ticks 2000 in
        print "before the client reads, the server made %d KB" (!produced / 1000);
        Client.Body.abort resp.body;
        return ()
  in
  test "a slow reader of the response, over HTTP/1.1" endless (fun client _ ->
      slow client);
  test "a slow reader of the response, over HTTP/2"
    ~protocols:[ `Http2_cleartext ] endless (fun client _ -> slow client)

(* The client leaves while the handler reads the request's body. *)
let () =
  let result = ref "" in
  let reader (r : S.request) =
    let* b = S.Body.to_string r.body in
    (result :=
       match b with
       | Ok s -> Printf.sprintf "%d bytes" (String.length s)
       | Error e -> "error: " ^ Httpd.Server.error_to_string e);
    return (S.response 200 (String "read"))
  in
  let leave client =
    let p =
      Client.send client
        (request ~meth:`POST
           ~body:
             (Client.Stream
                {
                  length = None;
                  next =
                    (fun () ->
                      let* () = tick () in
                      return (Some "more"));
                })
           "http://example.test/")
    in
    let* () = ticks 20 in
    Vrun.cancel p;
    let* () = ticks 20 in
    print "the handler's read: %s" !result;
    return ()
  in
  test "a client that leaves while its body is read, over HTTP/1.1" reader
    (fun client _ -> leave client);
  test "a client that leaves while its body is read, over HTTP/2"
    ~protocols:[ `Http2_cleartext ] reader (fun client _ -> leave client)

(* Requests at once, over one HTTP/2 connection. *)
let () =
  let order = Buffer.create 100 in
  let handler (r : S.request) =
    let delay =
      int_of_string (String.sub r.target 1 (String.length r.target - 1))
    in
    let* () = ticks delay in
    Buffer.add_string order (r.target ^ " ");
    return (S.response 200 (String r.target))
  in
  test "requests at once, over one HTTP/2 connection"
    ~protocols:[ `Http2_cleartext ] handler (fun client _ ->
      let rec all = function
        | [] -> return ()
        | p :: l -> Vrun.bind p (fun () -> all l)
      in
      let* () =
        all
          (List.map
             (fun d ->
               fetch client
                 (request (Printf.sprintf "http://example.test/%d" d)))
             [ 30; 10; 20 ])
      in
      print "handled in the order: %s" (Buffer.contents order);
      print "connections opened: %d" (Client.opened client);
      return ())

(* The server closes with a request in progress. *)
let () =
  let handler (_ : S.request) =
    let* () = ticks 100 in
    return (S.response 200 (String "late"))
  in
  let close client server =
    let p = fetch client (request "http://example.test/") in
    let* () = ticks 10 in
    S.close server;
    let* () = p in
    print "server connections after: %d" (S.connections server);
    return ()
  in
  test "the server closes, over HTTP/1.1" handler close;
  test "the server closes, over HTTP/2" ~protocols:[ `Http2_cleartext ] handler
    close
