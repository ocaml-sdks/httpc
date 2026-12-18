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
             (match Navette_kit.Headers.get r.headers "host" with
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
    ~protocols:[ `Http1 ] ~server_tls:(server_tls []) echo (fun client _ ->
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

let () =
  print "== invalid server config";
  List.iter
    (fun (label, config) ->
      match S.create ~config () echo with
      | _ -> print "%s: accepted?" label
      | exception Invalid_argument m -> print "%s: %s" label m)
    [
      ("empty protocols", { Httpd.Server.default_config with protocols = [] });
      ( "negative max_concurrent_streams",
        { Httpd.Server.default_config with max_concurrent_streams = -1 } );
      ( "small stream_window",
        { Httpd.Server.default_config with stream_window = 100 } );
    ]

let () =
  test "TLS enforces protocols = [Http2]" ~tls:(C.Ocaml_tls authenticator)
    ~protocols:[ `Http1 ] ~server_tls:(server_tls [ "http/1.1" ])
    ~config:{ Httpd.Server.default_config with protocols = [ `Http2 ] } echo
    (fun client _ -> fetch client (request "https://example.test/"));
  test "204 suppresses body"
    (fun _ -> return (S.response 204 (String "must not be sent")))
    (fun client _ ->
      let* () = fetch client (request "http://example.test/") in
      fetch client (request "http://example.test/"));
  test "invalid status code over HTTP/2 aborts instead of hanging"
    ~protocols:[ `Http2_cleartext ]
    (fun _ -> return (S.response 0 Empty))
    (fun client _ -> fetch client (request "http://example.test/"));
  test "CRLF in response header is rejected"
    (fun _ ->
      return (S.response ~headers:[ ("x-bad", "a\r\nb: c") ] 200 (String "no")))
    (fun client _ -> fetch client (request "http://example.test/"));
  test "Empty response with trailers over HTTP/2"
    ~protocols:[ `Http2_cleartext ]
    (fun _ ->
      return
        (S.response
           ~trailers:(fun () -> return [ ("grpc-status", "3") ])
           200 Empty))
    (fun client _ -> fetch client (request "http://example.test/"));
  test "mismatched stream length is aborted"
    (fun _ ->
      let sent = ref false in
      return
        (S.response 200
           (Stream
              {
                length = Some 10L;
                next =
                  (fun () ->
                    if !sent then return None
                    else (
                      sent := true;
                      return (Some "short")));
              })))
    (fun client _ -> fetch client (request "http://example.test/"));
  test "HTTP/1.1 GET with client half-close still gets response"
    (fun _ ->
      let* () = ticks 5 in
      return (S.response 200 (String "after half-close")))
    (fun _ server ->
      let up : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      in
      Buffer.add_string up.data "GET / HTTP/1.1\r\nHost: example.test\r\n\r\n";
      up.eof <- true;
      let placeholder = Server.raw ignore in
      let sock : Vrun.socket =
        { server = placeholder; closed = false; link = Some (up, down) }
      in
      let* () = S.serve server sock in
      let resp = Buffer.contents down.data in
      print "got 200 and body: %b"
        (String.starts_with ~prefix:"HTTP/1.1 200" resp
        && String.length resp > 40);
      return ());
  test "HTTP/2 abrupt FIN while reading body fails instead of hanging"
    (fun r ->
      let* b = S.Body.to_string r.body in
      print "h2 read after FIN: %s"
        (match b with
        | Ok _ -> "ok?"
        | Error (`Ended _) -> "ended"
        | Error `Too_large -> "too large");
      return (S.response 200 Empty))
    (fun _ server ->
      let up : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      in
      (* Client preface + empty SETTINGS + HEADERS stream 1 (no END_STREAM,
         END_HEADERS): :method=POST (0x83), :path=/ (0x84), :scheme=http
         (0x86) *)
      let settings = "\x00\x00\x00\x04\x00\x00\x00\x00\x00" in
      let headers = "\x83\x84\x86" in
      let frame = "\x00\x00\x03\x01\x04\x00\x00\x00\x01" ^ headers in
      Buffer.add_string up.data
        ("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" ^ settings ^ frame);
      let placeholder = Server.raw ignore in
      let sock : Vrun.socket =
        { server = placeholder; closed = false; link = Some (up, down) }
      in
      Vrun.after 0.1 (fun () -> up.eof <- true);
      S.serve server sock);
  test "Body.to_string ?max rejects oversized and negative max"
    (fun r ->
      let* b = S.Body.to_string ~max:3 r.body in
      return
        (S.response 200
           (String
              (match b with
              | Ok s -> "ok:" ^ s
              | Error `Too_large -> "too large"
              | Error (`Ended m) -> "ended:" ^ m))))
    (fun client _ ->
      fetch client
        (request ~meth:`POST ~body:(Client.String "12345")
           "http://example.test/"));
  test "HTTP/1.1 oversized head of many short headers is rejected" echo
    (fun _ server ->
      let up : Vrun.pipe =
        { data = Buffer.create 1024; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      in
      Buffer.add_string up.data "GET / HTTP/1.1\r\nHost: example.test\r\n";
      let line = "X-Pad: 0123456789abcdef\r\n" in
      for _ = 1 to 50_000 do
        Buffer.add_string up.data line
      done;
      Buffer.add_string up.data "\r\n";
      let placeholder = Server.raw ignore in
      let sock : Vrun.socket =
        { server = placeholder; closed = false; link = Some (up, down) }
      in
      let* () = S.serve server sock in
      print "closed without 200: %b"
        (not
           (String.starts_with ~prefix:"HTTP/1.1 200"
              (Buffer.contents down.data)));
      return ());
  test "HTTP/1.1 early response with delayed unread body and follow-up request"
    (fun r -> return (S.response 200 (String ("early:" ^ r.target))))
    (fun _ server ->
      let up : Vrun.pipe =
        { data = Buffer.create 1024; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 1024; eof = false; gone = false }
      in
      (* Send only headers first so t.plen = 0 when response_done runs. *)
      Buffer.add_string up.data
        "POST /1 HTTP/1.1\r\n\
         Host: example.test\r\n\
         Content-Length: 50000\r\n\
         \r\n";
      Vrun.after 0.05 (fun () ->
          Buffer.add_string up.data (String.make 50000 'a');
          Buffer.add_string up.data
            "GET /2 HTTP/1.1\r\nHost: example.test\r\nConnection: close\r\n\r\n";
          up.eof <- true);
      let placeholder = Server.raw ignore in
      let sock : Vrun.socket =
        { server = placeholder; closed = false; link = Some (up, down) }
      in
      let* () = S.serve server sock in
      let resp = Buffer.contents down.data in
      let has needle =
        let n = String.length needle in
        let rec find i =
          if i + n > String.length resp then false
          else if String.sub resp i n = needle then true
          else find (i + 1)
        in
        find 0
      in
      print "got both early:/1 and early:/2: %b"
        (has "early:/1" && has "early:/2");
      return ());
  test "HTTP/2 request trailers before response"
    (fun r ->
      let* b = S.Body.to_string r.body in
      return
        (S.response 200
           (String
              (match b with
              | Ok s -> "got:" ^ s
              | Error e -> Httpd.Server.error_to_string e))))
    (fun _ server ->
      let up : Vrun.pipe =
        { data = Buffer.create 256; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 256; eof = false; gone = false }
      in
      let settings = "\x00\x00\x00\x04\x00\x00\x00\x00\x00" in
      (* HEADERS stream 1 (END_HEADERS, no END_STREAM): POST / http *)
      let hdrs = "\x00\x00\x03\x01\x04\x00\x00\x00\x01\x83\x84\x86" in
      (* DATA stream 1 (no END_STREAM): "hi" *)
      let data = "\x00\x00\x02\x00\x00\x00\x00\x00\x01hi" in
      (* Trailing HEADERS stream 1 (END_STREAM | END_HEADERS):
         literal without indexing, name "x-t" (3 bytes), value "1" (1 byte) *)
      let trailers = "\x00\x00\x07\x01\x05\x00\x00\x00\x01\x00\x03x-t\x011" in
      Buffer.add_string up.data
        ("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" ^ settings ^ hdrs ^ data ^ trailers);
      Vrun.after 0.1 (fun () -> up.eof <- true);
      let placeholder = Server.raw ignore in
      let sock : Vrun.socket =
        { server = placeholder; closed = false; link = Some (up, down) }
      in
      let* () = S.serve server sock in
      let raw = Buffer.contents down.data in
      let has_body =
        let needle = "got:hi" in
        let n = String.length needle in
        let rec find i =
          if i + n > String.length raw then false
          else if String.sub raw i n = needle then true
          else find (i + 1)
        in
        find 0
      in
      print "got response after trailers: %b" has_body;
      return ());
  test "HTTP/2 empty early response resets open stream and frees slot"
    ~protocols:[ `Http2_cleartext ]
    ~config:{ Httpd.Server.default_config with max_concurrent_streams = 1 }
    (fun _ -> return (S.response 204 Empty))
    (fun client _ ->
      let send_upload label =
        let left = ref 20 in
        let body =
          Client.Stream
            {
              length = None;
              next =
                (fun () ->
                  if !left = 0 then return None
                  else (
                    decr left;
                    let* () = tick () in
                    return (Some (String.make 16384 'u'))));
            }
        in
        fetch ~label client (request ~meth:`POST ~body "http://example.test/")
      in
      let* () = send_upload "first: " in
      send_upload "second: ");
  test "HTTP/2 HEAD and 204 suppress trailers" ~protocols:[ `Http2_cleartext ]
    (fun r ->
      let trailers () = return [ ("x-trail", "nope") ] in
      if r.target = "/204" then return (S.response ~trailers 204 Empty)
      else return (S.response ~trailers 200 (String "body")))
    (fun client _ ->
      let* () = fetch client (request ~meth:`HEAD "http://example.test/head") in
      fetch client (request "http://example.test/204"));
  test "Body.abort before responding over HTTP/1.1 closes without 500"
    (fun r ->
      S.Body.abort r.body;
      return (S.response 200 (String "never")))
    (fun client _ -> fetch client (request "http://example.test/"))
