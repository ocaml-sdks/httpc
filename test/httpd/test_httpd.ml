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

(* What [with_response]'s function returned, whatever it is. *)
let ok p =
  let* v = p in
  Vrun.return (Ok v)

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
  (* What handlers raise on purpose. *)
  let on_error _ _ _ = () in
  let server = S.create ?tls:server_tls ~config ~on_error () handler in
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
  | `Client_closed -> "client closed"
  | `Aborted -> "aborted"
  | `Timeout _ -> "timeout"
  | `Closed_before_response -> "closed before the response"
  | `Malformed_response _ -> "malformed response"
  | `Failed _ -> "failed"
  | `Reset _ -> "reset"
  | `Refused -> "refused"
  | `Body _ -> "the request's body failed"
  | `Decompression _ -> "decompression"
  | `Too_large _ -> "too large"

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

let request ?(meth = `GET) ?(headers = []) ?(body = Client.Empty) url =
  { Req.meth; url; headers; body }

(* Sends [r], prints the response, its body and its trailers. *)
let fetch ?(label = "") client r =
  let* res = Req.send client r in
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
  test "TLS, where ALPN has a protocol that the server does not speak"
    ~tls:(C.Ocaml_tls authenticator)
    ~server_tls:(server_tls [ "h2"; "http/1.1" ])
    ~config:{ Httpd.Server.default_config with protocols = [ `Http1 ] }
    echo
    (fun client _ -> fetch client (request "https://example.test/"));
  test "TLS, without ALPN" ~tls:(C.Ocaml_tls authenticator)
    ~protocols:[ `Http1 ] ~server_tls:(server_tls []) echo (fun client _ ->
      fetch client (request "https://example.test/"));
  test "TLS, where the server's configuration has no ALPN protocols"
    ~tls:(C.Ocaml_tls authenticator) ~server_tls:(server_tls [])
    (fun r ->
      return
        (S.response 200
           (String (if r.protocol = `Http2 then "HTTP/2" else "HTTP/1.1"))))
    (fun client _ -> fetch client (request "https://example.test/"));
  test "the same, limited to HTTP/1.1" ~tls:(C.Ocaml_tls authenticator)
    ~server_tls:(server_tls [])
    ~config:{ Httpd.Server.default_config with protocols = [ `Http1 ] }
    (fun r ->
      return
        (S.response 200
           (String (if r.protocol = `Http2 then "HTTP/2" else "HTTP/1.1"))))
    (fun client _ -> fetch client (request "https://example.test/"))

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
    return (S.response 200 (S.stream next))
  in
  let send client =
    let* res =
      Req.send client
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
                  release = ignore;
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
         200 (S.stream next))
  in
  test "a stream with trailers, over HTTP/1.1" streamed (fun client _ ->
      fetch client (request "http://example.test/"));
  test "a stream with trailers, over HTTP/2" ~protocols:[ `Http2_cleartext ]
    streamed (fun client _ -> fetch client (request "http://example.test/"));
  let sized (_ : S.request) =
    let sent = ref false in
    return
      (S.response 200
         (S.stream ~length:5L (fun () ->
              if !sent then return None
              else (
                sent := true;
                return (Some "fixed")))))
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
           (S.stream (fun () ->
                incr n;
                if !n > 2 then failwith "the body failed"
                else return (Some "some "))))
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
           (S.stream (fun () ->
                incr asked;
                let* () = tick () in
                return (Some (String.make 1000 'x')))))
  in
  let leave client =
    asked := 0;
    let* res = Req.send client (request "http://example.test/") in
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

(* HTTP/2: the connection's window, [connection_window], bounds what a
   client may send of all its bodies before the handlers read them. Bodies
   far larger than it go through as the handlers read; bodies that nobody
   reads hold their part of it, and end only when they hold most of it and
   a read waits. *)
let () =
  let small =
    {
      Httpd.Server.default_config with
      stream_window = 65535;
      connection_window = 2 * 65535;
      read_timeout = 5.;
    }
  in
  let upload ?(size = 1024 * 1024) ~label client path =
    fetch ~label client
      (request ~meth:`POST
         ~body:(Client.String (String.make size 'u'))
         ("http://example.test" ^ path))
  in
  let rec uploads n client =
    if n = 0 then return ()
    else
      let* () = upload ~label:(Printf.sprintf "upload %d: " n) client "/up" in
      uploads (n - 1) client
  in
  test "uploads far larger than the connection's window, one after the other"
    ~protocols:[ `Http2_cleartext ] ~config:small echo (fun client _ ->
      uploads 4 client);
  test "uploads of 10 MB, with the default windows"
    ~protocols:[ `Http2_cleartext ] echo (fun client _ ->
      let* () = upload ~size:10_000_000 ~label:"first: " client "/up" in
      upload ~size:10_000_000 ~label:"second: " client "/up");
  (* The handler of /unread answers after a while, without reading. *)
  let unread (r : S.request) =
    if r.target = "/unread" then
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 20. k;
            ignore)
      in
      return (S.response 200 (String "answered without reading"))
    else echo r
  in
  let elapsed name start = print "%s at %.0f s" name (Vrun.now () -. start) in
  test "a small body that nobody reads, beside uploads"
    ~protocols:[ `Http2_cleartext ] ~config:small unread (fun client _ ->
      let start = Vrun.now () in
      let p = upload ~size:1000 ~label:"unread: " client "/unread" in
      let* () = uploads 4 client in
      elapsed "uploads done" start;
      let* () = p in
      elapsed "unread done" start;
      return ());
  test "bodies that nobody reads and that hold the window, beside an upload"
    ~protocols:[ `Http2_cleartext ] ~config:small unread (fun client _ ->
      let start = Vrun.now () in
      let p1 = upload ~size:65535 ~label:"unread 1: " client "/unread" in
      let p2 = upload ~size:65535 ~label:"unread 2: " client "/unread" in
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 1. k;
            ignore)
      in
      let* () = uploads 1 client in
      elapsed "upload done" start;
      let* () = p1 in
      let* () = p2 in
      elapsed "unread done" start;
      return ())

(* Small streams' windows under the default connection's window: the
   bodies that nobody reads leave less than h2's threshold for giving the
   window back, 1 MiB. *)
let () =
  let config =
    {
      Httpd.Server.default_config with
      stream_window = 65535;
      read_timeout = 5.;
    }
  in
  let unread (r : S.request) =
    if r.target = "/unread" then
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 30. k;
            ignore)
      in
      return (S.response 200 (String "answered without reading"))
    else echo r
  in
  test "50 bodies of 64 KiB that nobody reads, beside an upload of 2 MiB"
    ~protocols:[ `Http2_cleartext ] ~config unread (fun client _ ->
      let start = Vrun.now () in
      let answers = ref [] in
      let ps =
        List.init 50 (fun _ ->
            let* res =
              Req.send client
                (request ~meth:`POST
                   ~body:(Client.String (String.make 65535 'n'))
                   "http://example.test/unread")
            in
            (match res with
            | Ok resp ->
                answers := string_of_int resp.status :: !answers;
                Client.Body.abort resp.body
            | Error e -> answers := kind e :: !answers);
            return ())
      in
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 1. k;
            ignore)
      in
      let* () =
        fetch ~label:"upload: " client
          (request ~meth:`POST
             ~body:(Client.String (String.make (2 * 1024 * 1024) 'u'))
             "http://example.test/up")
      in
      print "upload done at %.0f s" (Vrun.now () -. start);
      let* () =
        List.fold_left (fun acc p -> Vrun.bind acc (fun () -> p)) (return ()) ps
      in
      let counts = Hashtbl.create 4 in
      List.iter
        (fun a ->
          Hashtbl.replace counts a
            (1 + Option.value ~default:0 (Hashtbl.find_opt counts a)))
        !answers;
      List.iter
        (fun a -> print "unread: %s x %d" a (Hashtbl.find counts a))
        (List.sort_uniq compare !answers);
      return ())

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
        release = ignore;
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
         (S.stream (fun () ->
              produced := !produced + 10_000;
              return (Some (String.make 10_000 'r')))))
  in
  let slow client =
    let* res = Req.send client (request "http://example.test/") in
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
      Req.send client
        (request ~meth:`POST
           ~body:
             (Client.Stream
                {
                  length = None;
                  next =
                    (fun () ->
                      let* () = tick () in
                      return (Some "more"));
                  release = ignore;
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
      print "connections opened: %d" (Client.stats client).Httpc.Client.opened;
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
      ( "small connection_window",
        { Httpd.Server.default_config with connection_window = 100 } );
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
           (S.stream ~length:10L (fun () ->
                if !sent then return None
                else (
                  sent := true;
                  return (Some "short"))))))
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
        | Error (`Timeout | `Closed _) -> "ended"
        | Error (`Too_large _) -> "too large");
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
              | Error (`Too_large _) -> "too large"
              | Error ((`Timeout | `Closed _) as e) ->
                  "ended:" ^ Httpd.Server.error_to_string e))))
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
              release = ignore;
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
    (fun client _ -> fetch client (request "http://example.test/"));
  (* --- Expect: 100-continue and 417 Expectation Failed --- *)
  test "Expect: 100-continue accepted over HTTP/1.1" ~protocols:[ `Http1 ] echo
    (fun client _ ->
      let pulled_at = ref None in
      let sent = ref false in
      let body =
        Client.Stream
          {
            length = Some 5L;
            next =
              (fun () ->
                if !sent then return None
                else (
                  sent := true;
                  pulled_at := Some (Vrun.now ());
                  return (Some "hello")));
            release = ignore;
          }
      in
      let* () =
        fetch ~label:"first: " client
          (request ~meth:`POST
             ~headers:[ ("Expect", "100-continue") ]
             ~body "http://example.test/upload")
      in
      print "body pulled immediately: %b"
        (match !pulled_at with Some t -> t < 0.5 | None -> false);
      fetch ~label:"second: " client (request "http://example.test/after"));
  test "Expect: 100-continue early rejection over HTTP/1.1 skips body"
    ~protocols:[ `Http1 ]
    (fun r ->
      if r.target = "/stream" then
        let sent = ref false in
        return
          (S.response 413
             (S.stream ~length:9L (fun () ->
                  if !sent then return None
                  else (
                    sent := true;
                    return (Some "too large")))))
      else return (S.response 413 (String "too large")))
    (fun client _ ->
      let check label path =
        let pulled = ref false in
        let body =
          Client.Stream
            {
              length = Some 100L;
              next =
                (fun () ->
                  pulled := true;
                  return (Some (String.make 100 'x')));
              release = ignore;
            }
        in
        let* () =
          fetch ~label client
            (request ~meth:`POST
               ~headers:[ ("Expect", "100-continue") ]
               ~body
               ("http://example.test" ^ path))
        in
        print "%sbody pulled: %b" label !pulled;
        return ()
      in
      let* () = check "fixed: " "/reject" in
      check "stream: " "/stream");
  test "Expect: 100-continue accepted and rejected over HTTP/2"
    ~protocols:[ `Http2_cleartext ]
    (fun r ->
      if r.target = "/reject" then return (S.response 413 (String "too large"))
      else echo r)
    (fun client _ ->
      let* () =
        fetch ~label:"accepted: " client
          (request ~meth:`POST
             ~headers:[ ("expect", "100-continue") ]
             ~body:(Client.String "hello") "http://example.test/ok")
      in
      let* () =
        fetch ~label:"rejected: " client
          (request ~meth:`POST
             ~headers:[ ("expect", "100-continue") ]
             ~body:(Client.String "giant") "http://example.test/reject")
      in
      fetch ~label:"after: " client (request "http://example.test/after"));
  test "Expect: 100-continue emits 100 HEADERS without END_STREAM over HTTP/2"
    ~protocols:[ `Http2_cleartext ]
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
      let hpack_block headers =
        let enc = Navette_wire.Hpack.Encoder.create 4096 in
        let f = Faraday.create 256 in
        List.iter
          (fun (name, value) ->
            Navette_wire.Hpack.Encoder.encode_header enc f
              { Navette_wire.Hpack.name; value; sensitive = false })
          headers;
        Faraday.serialize_to_string f
      in
      let frame ~typ ~flags ~stream payload =
        let len = String.length payload in
        let b = Bytes.create (9 + len) in
        Bytes.set_uint8 b 0 ((len lsr 16) land 0xff);
        Bytes.set_uint16_be b 1 (len land 0xffff);
        Bytes.set_uint8 b 3 typ;
        Bytes.set_uint8 b 4 flags;
        Bytes.set_int32_be b 5 (Int32.of_int stream);
        Bytes.blit_string payload 0 b 9 len;
        Bytes.unsafe_to_string b
      in
      let settings = frame ~typ:4 ~flags:0 ~stream:0 "" in
      let req_hdrs =
        frame ~typ:1 ~flags:4 ~stream:1
          (hpack_block
             [
               (":method", "POST");
               (":scheme", "http");
               (":path", "/c");
               ("expect", "100-continue");
               ("content-length", "5");
             ])
      in
      Buffer.add_string up.data
        ("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" ^ settings ^ req_hdrs);
      Vrun.after 0.1 (fun () ->
          let data = frame ~typ:0 ~flags:1 ~stream:1 "hello" in
          Buffer.add_string up.data data);
      Vrun.after 0.2 (fun () -> up.eof <- true);
      let placeholder = Server.raw ignore in
      let sock : Vrun.socket =
        { server = placeholder; closed = false; link = Some (up, down) }
      in
      let* () = S.serve server sock in
      let raw = Buffer.contents down.data in
      let dec = Navette_wire.Hpack.Decoder.create 4096 in
      let statuses = ref [] in
      let data_buf = Buffer.create 16 in
      let rec parse off =
        if off + 9 <= String.length raw then (
          let len =
            (Char.code raw.[off] lsl 16)
            lor (Char.code raw.[off + 1] lsl 8)
            lor Char.code raw.[off + 2]
          in
          let typ = Char.code raw.[off + 3] in
          let flags = Char.code raw.[off + 4] in
          let stream =
            Int32.to_int
              (Int32.logand (String.get_int32_be raw (off + 5)) 0x7FFF_FFFFl)
          in
          let payload = String.sub raw (off + 9) len in
          if stream = 1 && typ = 1 then
            let hs =
              match
                Angstrom.parse_string ~consume:All
                  (Navette_wire.Hpack.Decoder.decode_headers dec)
                  payload
              with
              | Ok (Ok l) -> l
              | Ok (Error _) | Error _ -> []
            in
            let st =
              List.find_map
                (fun (h : Navette_wire.Hpack.header) ->
                  if h.name = ":status" then Some h.value else None)
                hs
            in
            Option.iter
              (fun s ->
                statuses :=
                  Printf.sprintf "%s(es=%b)" s (flags land 1 <> 0) :: !statuses)
              st
          else if stream = 1 && typ = 0 then Buffer.add_string data_buf payload;
          parse (off + 9 + len))
      in
      parse 0;
      print "h2 statuses: %s, body: %s"
        (String.concat " -> " (List.rev !statuses))
        (Buffer.contents data_buf);
      return ());
  test "Expect: unsupported returns 417 without calling handler"
    (fun r ->
      print "handler unexpectedly called for %s" r.target;
      return (S.response 200 (String "nope")))
    (fun _ server ->
      let run_raw wire =
        let up : Vrun.pipe =
          { data = Buffer.create 256; eof = false; gone = false }
        and down : Vrun.pipe =
          { data = Buffer.create 256; eof = false; gone = false }
        in
        Buffer.add_string up.data wire;
        Vrun.after 0.1 (fun () -> up.eof <- true);
        let sock : Vrun.socket =
          { server = Server.raw ignore; closed = false; link = Some (up, down) }
        in
        let* () = S.serve server sock in
        return (Buffer.contents down.data)
      in
      let* h1 =
        run_raw
          "POST /bad HTTP/1.1\r\n\
           Host: example.test\r\n\
           Expect: bogus\r\n\
           Content-Length: 5\r\n\
           \r\n"
      in
      let first_line =
        match String.index_opt h1 '\r' with
        | Some i -> String.sub h1 0 i
        | None -> h1
      in
      let has_close =
        let lower = String.lowercase_ascii h1 in
        let needle = "connection: close" in
        let n = String.length needle in
        let rec find i =
          if i + n > String.length lower then false
          else if String.sub lower i n = needle then true
          else find (i + 1)
        in
        find 0
      in
      print "h1 417: %s (close=%b)" first_line has_close;
      return ());
  test "Expect: unsupported over HTTP/2 returns 417 and keeps connection open"
    ~protocols:[ `Http2_cleartext ]
    (fun r ->
      if r.target = "/bad" then (
        print "handler unexpectedly called for /bad";
        return (S.response 200 (String "nope")))
      else return (S.response 200 (String "ok")))
    (fun client _ ->
      let* () =
        fetch ~label:"bad: " client
          (request ~meth:`POST
             ~headers:[ ("expect", "bogus") ]
             ~body:(Client.String "x") "http://example.test/bad")
      in
      fetch ~label:"good: " client (request "http://example.test/good"));
  test "Expect: 100-continue over HTTP/1.0 does not send 100 Continue" echo
    (fun _ server ->
      let up : Vrun.pipe =
        { data = Buffer.create 256; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 256; eof = false; gone = false }
      in
      Buffer.add_string up.data
        "POST /v10 HTTP/1.0\r\n\
         Expect: 100-continue\r\n\
         Content-Length: 5\r\n\
         \r\n\
         hello";
      up.eof <- true;
      let sock : Vrun.socket =
        { server = Server.raw ignore; closed = false; link = Some (up, down) }
      in
      let* () = S.serve server sock in
      let raw = Buffer.contents down.data in
      let first_line =
        match String.index_opt raw '\r' with
        | Some i -> String.sub raw 0 i
        | None -> raw
      in
      print "http/1.0 first line: %s" first_line;
      return ());
  (* --- Timeouts and connection limits --- *)
  test "header_timeout closes silent and slowloris connections"
    ~config:
      {
        Httpd.Server.default_config with
        header_timeout = 1.;
        idle_timeout = 5.;
      }
    (fun _ -> return (S.response 200 (String "ok")))
    (fun _ server ->
      let open_raw () =
        let up : Vrun.pipe =
          { data = Buffer.create 64; eof = false; gone = false }
        and down : Vrun.pipe =
          { data = Buffer.create 64; eof = false; gone = false }
        in
        let sock : Vrun.socket =
          { server = Server.raw ignore; closed = false; link = Some (up, down) }
        in
        Vrun.spawn () (fun () -> S.serve server sock);
        (up, down)
      in
      let sleep d =
        Vrun.wait (fun k ->
            Vrun.after d k;
            ignore)
      in
      (* 1. Silent connection *)
      let _up1, _down1 = open_raw () in
      let* () = sleep 0.5 in
      print "silent at 0.5s: %d" (S.connections server);
      let* () = sleep 0.6 in
      print "silent at 1.1s: %d" (S.connections server);
      (* 2. Slowloris trickling 1 byte every 0.4s *)
      let up2, _down2 = open_raw () in
      Buffer.add_string up2.data "GET ";
      let* () = sleep 0.4 in
      Buffer.add_string up2.data "/ ";
      let* () = sleep 0.4 in
      Buffer.add_string up2.data "HTTP/1.1";
      print "slowloris at 0.8s: %d" (S.connections server);
      let* () = sleep 0.3 in
      print "slowloris at 1.1s: %d" (S.connections server);
      (* 3. Slowloris on second request of a keep-alive connection *)
      let up3, _down3 = open_raw () in
      Buffer.add_string up3.data "GET /1 HTTP/1.1\r\nHost: x\r\n\r\n";
      let* () = sleep 0.5 in
      print "keep-alive idle at 0.5s: %d" (S.connections server);
      Buffer.add_string up3.data "GET /2 ";
      let* () = sleep 0.5 in
      print "second head partial at +0.5s: %d" (S.connections server);
      let* () = sleep 0.6 in
      print "second head partial at +1.1s: %d" (S.connections server);
      return ());
  test "header_timeout closes stalled TLS handshake"
    ~server_tls:(server_tls [ "h2"; "http/1.1" ])
    ~config:{ Httpd.Server.default_config with header_timeout = 1. }
    (fun _ -> return (S.response 200 (String "ok")))
    (fun _ server ->
      let sleep d =
        Vrun.wait (fun k ->
            Vrun.after d k;
            ignore)
      in
      let up : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      in
      let sock : Vrun.socket =
        { server = Server.raw ignore; closed = false; link = Some (up, down) }
      in
      Vrun.spawn () (fun () -> S.serve server sock);
      let* () = sleep 0.5 in
      print "stalled tls at 0.5s: %d" (S.connections server);
      let* () = sleep 0.6 in
      print "stalled tls at 1.1s: %d" (S.connections server);
      return ());
  test "header_timeout closes incomplete HTTP/2 HEADERS block"
    ~config:
      {
        Httpd.Server.default_config with
        header_timeout = 1.;
        idle_timeout = 5.;
      }
    (fun _ -> return (S.response 200 (String "ok")))
    (fun _ server ->
      let sleep d =
        Vrun.wait (fun k ->
            Vrun.after d k;
            ignore)
      in
      let up : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      in
      let sock : Vrun.socket =
        { server = Server.raw ignore; closed = false; link = Some (up, down) }
      in
      Vrun.spawn () (fun () -> S.serve server sock);
      (* Complete 1st request so connection enters Idle, then send HEADERS
         without END_HEADERS (flags = 0x00) *)
      let settings = "\x00\x00\x00\x04\x00\x00\x00\x00\x00" in
      let req1 = "\x00\x00\x03\x01\x05\x00\x00\x00\x01\x82\x84\x86" in
      Buffer.add_string up.data
        ("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" ^ settings ^ req1);
      let* () = sleep 0.5 in
      print "h2 idle at 0.5s: %d" (S.connections server);
      (* HEADERS stream 3 without END_HEADERS *)
      let partial_hdr = "\x00\x00\x01\x01\x00\x00\x00\x00\x03\x82" in
      Buffer.add_string up.data partial_hdr;
      let* () = sleep 0.5 in
      print "h2 partial header at +0.5s: %d" (S.connections server);
      let* () = sleep 0.6 in
      print "h2 partial header at +1.1s: %d" (S.connections server);
      return ());
  test "idle_timeout closes idle HTTP/1.1 and HTTP/2 connections"
    ~config:{ Httpd.Server.default_config with idle_timeout = 2. }
    (fun _ -> return (S.response 200 (String "ok")))
    (fun _ server ->
      let sleep d =
        Vrun.wait (fun k ->
            Vrun.after d k;
            ignore)
      in
      let c1 =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with protocols = [ `Http1 ] }
          ()
      and c2 =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
          ()
      in
      let* () = fetch ~label:"h1: " c1 (request "http://example.test/1") in
      let* () = fetch ~label:"h2: " c2 (request "http://example.test/2") in
      let* () = sleep 1.0 in
      print "idle at 1.0s: %d" (S.connections server);
      let* () = sleep 1.2 in
      print "idle at 2.2s: %d" (S.connections server);
      return ());
  test "read_timeout aborts stalled request body (HTTP/1.1)"
    ~config:{ Httpd.Server.default_config with read_timeout = 1. }
    (fun r ->
      let* res = S.Body.to_string r.body in
      print "h1 body result: %s"
        (match res with
        | Ok s -> "ok:" ^ s
        | Error e -> "error:" ^ Httpd.Server.error_to_string e);
      return (S.response 200 Empty))
    (fun _ server ->
      let up : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      in
      Buffer.add_string up.data
        "POST /slow HTTP/1.1\r\nHost: x\r\nContent-Length: 10\r\n\r\nhi";
      let sock : Vrun.socket =
        { server = Server.raw ignore; closed = false; link = Some (up, down) }
      in
      S.serve server sock);
  test "read_timeout aborts only stalled stream over HTTP/2"
    ~protocols:[ `Http2_cleartext ]
    ~config:{ Httpd.Server.default_config with read_timeout = 1. }
    (fun r ->
      if r.target = "/fast" then return (S.response 200 (String "fast-ok"))
      else
        let* res = S.Body.to_string r.body in
        print "h2 stalled stream: %s"
          (match res with
          | Ok s -> "ok:" ^ s
          | Error e -> "error:" ^ Httpd.Server.error_to_string e);
        return (S.response 200 Empty))
    (fun client _ ->
      let slow_body =
        Client.Stream
          {
            length = Some 10L;
            next =
              (fun () ->
                Vrun.wait (fun k ->
                    Vrun.after 5. (fun () -> k None);
                    ignore));
            release = ignore;
          }
      in
      let p1 =
        fetch ~label:"slow: " client
          (request ~meth:`POST ~body:slow_body "http://example.test/slow")
      in
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 1.5 k;
            ignore)
      in
      let* () =
        fetch ~label:"fast: " client (request "http://example.test/fast")
      in
      p1);
  test "write_timeout closes connection when client stops reading"
    ~config:{ Httpd.Server.default_config with write_timeout = 1. }
    (fun _ -> return (S.response 200 (String (String.make (256 * 1024) 'w'))))
    (fun _ server ->
      let sleep d =
        Vrun.wait (fun k ->
            Vrun.after d k;
            ignore)
      in
      let up : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      in
      Buffer.add_string up.data "GET /big HTTP/1.1\r\nHost: x\r\n\r\n";
      let sock : Vrun.socket =
        { server = Server.raw ignore; closed = false; link = Some (up, down) }
      in
      Vrun.spawn () (fun () -> S.serve server sock);
      let* () = sleep 0.5 in
      print "stalled writer at 0.5s: %d" (S.connections server);
      let* () = sleep 0.7 in
      print "stalled writer at 1.2s: %d" (S.connections server);
      return ());
  test "max_connections rejects excess connections immediately"
    ~protocols:[ `Http1 ]
    ~config:{ Httpd.Server.default_config with max_connections = 2 }
    (fun r ->
      if r.target = "/hold" then
        let* () =
          Vrun.wait (fun k ->
              Vrun.after 1. k;
              ignore)
        in
        return (S.response 200 (String "held"))
      else return (S.response 200 (String "ok")))
    (fun client server ->
      let p1 =
        fetch ~label:"c1: " client (request "http://example.test/hold")
      in
      let p2 =
        fetch ~label:"c2: " client (request "http://example.test/hold")
      in
      let* () = ticks 3 in
      print "active while 2 held: %d" (S.connections server);
      let* () =
        fetch ~label:"c3: " client (request "http://example.test/excess")
      in
      let* () = p1 in
      let* () = p2 in
      fetch ~label:"c4: " client (request "http://example.test/after"));
  print "== config validation";
  let check_invalid label cfg =
    match S.create ~config:cfg () (fun _ -> return (S.response 200 Empty)) with
    | _ -> print "%s: unexpectedly accepted" label
    | exception Invalid_argument _ -> print "%s: rejected" label
  in
  let dc = Httpd.Server.default_config in
  check_invalid "max_connections=0" { dc with max_connections = 0 };
  check_invalid "max_resets=0" { dc with max_resets = 0 };
  check_invalid "min_data_rate=-1" { dc with min_data_rate = -1 };
  check_invalid "max_target=0" { dc with max_target = 0 };
  check_invalid "max_headers=1023" { dc with max_headers = 1023 };
  check_invalid "max_headers=2 MiB" { dc with max_headers = 2097152 };
  check_invalid "header_timeout=0" { dc with header_timeout = 0. };
  check_invalid "header_timeout=-1" { dc with header_timeout = -1. };
  check_invalid "header_timeout=nan" { dc with header_timeout = Float.nan };
  check_invalid "idle_timeout=0" { dc with idle_timeout = 0. };
  check_invalid "read_timeout=-1" { dc with read_timeout = -1. };
  check_invalid "write_timeout=nan" { dc with write_timeout = Float.nan };
  ignore
    (S.create
       ~config:
         {
           dc with
           header_timeout = Float.infinity;
           idle_timeout = Float.infinity;
           read_timeout = Float.infinity;
           write_timeout = Float.infinity;
         } () (fun _ -> return (S.response 200 Empty)));
  print "infinity timeouts: accepted";
  let h2_preface = "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" in
  let h2_frame ~typ ~flags ~stream payload =
    let len = String.length payload in
    let b = Bytes.create (9 + len) in
    Bytes.set_uint8 b 0 ((len lsr 16) land 0xff);
    Bytes.set_uint16_be b 1 (len land 0xffff);
    Bytes.set_uint8 b 3 typ;
    Bytes.set_uint8 b 4 flags;
    Bytes.set_int32_be b 5 (Int32.of_int (stream land 0x7fffffff));
    Bytes.blit_string payload 0 b 9 len;
    Bytes.unsafe_to_string b
  in
  let h2_encode_headers hs =
    let enc = Hpack.Encoder.create 4096 in
    let f = Faraday.create 256 in
    List.iter
      (fun (name, value) ->
        Hpack.Encoder.encode_header enc f
          { Hpack.name; value; sensitive = false })
      hs;
    Faraday.serialize_to_string f
  in
  let h2_find_goaway raw =
    let len = String.length raw in
    let rec go pos acc =
      if pos + 9 > len then List.rev acc
      else
        let flen =
          (Char.code raw.[pos] lsl 16)
          lor (Char.code raw.[pos + 1] lsl 8)
          lor Char.code raw.[pos + 2]
        in
        if pos + 9 + flen > len then List.rev acc
        else
          let typ = Char.code raw.[pos + 3] in
          let acc =
            if typ = 7 && flen >= 8 then
              let last =
                Int32.to_int (String.get_int32_be raw (pos + 9)) land 0x7fffffff
              in
              let code = Int32.to_int (String.get_int32_be raw (pos + 13)) in
              let debug = String.sub raw (pos + 17) (flen - 8) in
              (last, code, debug) :: acc
            else acc
          in
          go (pos + 9 + flen) acc
    in
    go 0 []
  in
  let h2_find_rst raw =
    let len = String.length raw in
    let rec go pos acc =
      if pos + 9 > len then List.rev acc
      else
        let flen =
          (Char.code raw.[pos] lsl 16)
          lor (Char.code raw.[pos + 1] lsl 8)
          lor Char.code raw.[pos + 2]
        in
        if pos + 9 + flen > len then List.rev acc
        else
          let typ = Char.code raw.[pos + 3] in
          let stream =
            Int32.to_int (String.get_int32_be raw (pos + 5)) land 0x7fffffff
          in
          let acc =
            if typ = 3 && flen = 4 then
              let code = Int32.to_int (String.get_int32_be raw (pos + 9)) in
              (stream, code) :: acc
            else acc
          in
          go (pos + 9 + flen) acc
    in
    go 0 []
  in
  test "HTTP/2 request trailers"
    ~config:{ Httpd.Server.default_config with protocols = [ `Http2 ] }
    (fun r ->
      let before = S.Body.trailers r.body in
      let* body = S.Body.to_string r.body in
      let after = S.Body.trailers r.body in
      let fmt ts =
        String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) ts)
      in
      print "h2 trailers before=[%s] body=%s after=[%s]" (fmt before)
        (match body with Ok s -> s | Error _ -> "err")
        (fmt after);
      return (S.response 200 (String (fmt after))))
    (fun _ server ->
      let up : Vrun.pipe =
        { data = Buffer.create 256; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 256; eof = false; gone = false }
      in
      let req_hdrs =
        h2_encode_headers
          [
            (":method", "POST");
            (":scheme", "http");
            (":path", "/tr");
            (":authority", "example.test");
          ]
      in
      let trailers =
        h2_encode_headers [ ("x-checksum", "abc"); ("x-sig", "def") ]
      in
      Buffer.add_string up.data h2_preface;
      Buffer.add_string up.data (h2_frame ~typ:4 ~flags:0 ~stream:0 "");
      Buffer.add_string up.data (h2_frame ~typ:1 ~flags:4 ~stream:1 req_hdrs);
      Buffer.add_string up.data (h2_frame ~typ:0 ~flags:0 ~stream:1 "payload");
      Buffer.add_string up.data (h2_frame ~typ:1 ~flags:5 ~stream:1 trailers);
      up.eof <- true;
      let sock : Vrun.socket =
        { server = Server.raw ignore; closed = false; link = Some (up, down) }
      in
      S.serve server sock);
  let test_h2_flood label frames =
    test ("HTTP/2 DoS: " ^ label)
      ~config:{ Httpd.Server.default_config with protocols = [ `Http2 ] }
      (fun _ -> return (S.response 200 (String "ok")))
      (fun _ server ->
        let up : Vrun.pipe =
          { data = Buffer.create 4096; eof = false; gone = false }
        and down : Vrun.pipe =
          { data = Buffer.create 4096; eof = false; gone = false }
        in
        Buffer.add_string up.data h2_preface;
        Buffer.add_string up.data (h2_frame ~typ:4 ~flags:0 ~stream:0 "");
        Buffer.add_string up.data frames;
        let sock : Vrun.socket =
          { server = Server.raw ignore; closed = false; link = Some (up, down) }
        in
        let* () = S.serve server sock in
        let goaways = h2_find_goaway (Buffer.contents down.data) in
        print "goaways: %s, conns=%d"
          (String.concat "; "
             (List.map
                (fun (last, code, dbg) ->
                  Printf.sprintf "(%d,code=%d,%S)" last code dbg)
                goaways))
          (S.connections server);
        return ())
  in
  let repeat n s = String.concat "" (List.init n (fun _ -> s)) in
  test_h2_flood "rapid RST_STREAM flood"
    (String.concat ""
       (List.init 1001 (fun i ->
            h2_frame ~typ:3 ~flags:0 ~stream:((2 * i) + 1) "\x00\x00\x00\x08")));
  test_h2_flood "PING flood"
    (repeat 101 (h2_frame ~typ:6 ~flags:0 ~stream:0 "12345678"));
  (* The requests in progress when a client goes over a limit are not bad ones:
     neither [on_refused] nor the client hears of a 400. *)
  test "HTTP/2 DoS: requests in progress, cut by a flood"
    (fun _ -> return (S.response 200 (String "unused")))
    (fun _ _ ->
      let sleep d =
        Vrun.wait (fun k ->
            Vrun.after d k;
            ignore)
      in
      let on_refused _ : Httpd.Server.refusal -> unit = function
        | Refused_connection why -> print "  refused connection: %s" why
        | Refused_request { status; target; _ } ->
            print "  refused request: %d %s" status
              (Option.value target ~default:"?")
        | _ -> print "  refused"
      in
      let on_response (r : S.request) (sent : Httpd.Server.sent) =
        print "  %s: %d, complete %b" r.target sent.status sent.complete
      in
      let server =
        S.create ~on_refused ~on_response () (fun r ->
            let* b = S.Body.to_string r.body in
            print "  %s: the body %s" r.target
              (match b with
              | Ok _ -> "came"
              | Error e -> "failed: " ^ Httpd.Server.error_to_string e);
            let* () = sleep 1. in
            return (S.response 200 (String "ok")))
      in
      let up : Vrun.pipe =
        { data = Buffer.create 4096; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 4096; eof = false; gone = false }
      in
      let add ~typ ~flags ~stream payload =
        Buffer.add_string up.data (h2_frame ~typ ~flags ~stream payload)
      in
      let head meth path =
        h2_encode_headers
          [
            (":method", meth);
            (":scheme", "http");
            (":path", path);
            (":authority", "example.test");
          ]
      in
      Buffer.add_string up.data h2_preface;
      add ~typ:4 ~flags:0 ~stream:0 "";
      add ~typ:1 ~flags:4 ~stream:1 (head "POST" "/uploading");
      add ~typ:0 ~flags:0 ~stream:1 "abc";
      add ~typ:1 ~flags:5 ~stream:3 (head "GET" "/waiting");
      Vrun.spawn () (fun () ->
          let* () = sleep 0.5 in
          for _ = 1 to 101 do
            add ~typ:6 ~flags:0 ~stream:0 "12345678"
          done;
          return ());
      let* () =
        S.serve server
          { server = Server.raw ignore; closed = false; link = Some (up, down) }
      in
      let* () = sleep 2. in
      let sent = Buffer.contents down.data in
      let rec frames i =
        if i + 9 > String.length sent then []
        else
          let len =
            (Char.code sent.[i] lsl 16) lor String.get_uint16_be sent (i + 1)
          in
          (Char.code sent.[i + 3], String.get_uint16_be sent (i + 7))
          :: frames (i + 9 + len)
      in
      print "  frames of the requests:%s"
        (String.concat ""
           (List.filter_map
              (fun (typ, stream) ->
                if stream = 0 then None
                else Some (Printf.sprintf " type %d on %d" typ stream))
              (frames 0)));
      return ());
  test_h2_flood "SETTINGS flood"
    (repeat 101 (h2_frame ~typ:4 ~flags:0 ~stream:0 ""));
  test_h2_flood "empty DATA flood"
    (let hdrs =
       h2_encode_headers
         [ (":method", "POST"); (":scheme", "http"); (":path", "/") ]
     in
     h2_frame ~typ:1 ~flags:4 ~stream:1 hdrs
     ^ repeat 101 (h2_frame ~typ:0 ~flags:0 ~stream:1 ""));
  test_h2_flood "DATA flood, only padding"
    (let hdrs =
       h2_encode_headers
         [ (":method", "POST"); (":scheme", "http"); (":path", "/") ]
     in
     h2_frame ~typ:1 ~flags:4 ~stream:1 hdrs
     ^ repeat 101 (h2_frame ~typ:0 ~flags:8 ~stream:1 "\x04\x00\x00\x00\x00"));
  test_h2_flood "PRIORITY flood"
    (repeat 101 (h2_frame ~typ:2 ~flags:0 ~stream:1 "\x00\x00\x00\x00\x10"));
  test_h2_flood "CONTINUATION flood"
    (let hdrs =
       h2_encode_headers
         [ (":method", "GET"); (":scheme", "http"); (":path", "/") ]
     in
     h2_frame ~typ:1 ~flags:1 ~stream:1 hdrs
     ^ repeat 101 (h2_frame ~typ:9 ~flags:0 ~stream:1 ""));
  List.iter
    (fun (max_resets, batches) ->
      test
        (Printf.sprintf "HTTP/2, max_resets = %d: %s" max_resets
           (String.concat ", then after 1 s "
              (List.map (Printf.sprintf "%d resets") batches)))
        ~config:{ Httpd.Server.default_config with max_resets }
        (fun _ -> return (S.response 200 (String "ok")))
        (fun _ server ->
          let sleep d =
            Vrun.wait (fun k ->
                Vrun.after d k;
                ignore)
          in
          let up : Vrun.pipe =
            { data = Buffer.create 4096; eof = false; gone = false }
          and down : Vrun.pipe =
            { data = Buffer.create 4096; eof = false; gone = false }
          in
          let head =
            h2_encode_headers
              [ (":method", "GET"); (":scheme", "http"); (":path", "/") ]
          in
          Buffer.add_string up.data h2_preface;
          Buffer.add_string up.data (h2_frame ~typ:4 ~flags:0 ~stream:0 "");
          Vrun.spawn () (fun () ->
              let rec go stream = function
                | [] ->
                    up.eof <- true;
                    return ()
                | n :: rest ->
                    for i = 0 to n - 1 do
                      let stream = stream + (2 * i) in
                      Buffer.add_string up.data
                        (h2_frame ~typ:1 ~flags:5 ~stream head);
                      Buffer.add_string up.data
                        (h2_frame ~typ:3 ~flags:0 ~stream "\x00\x00\x00\x08")
                    done;
                    let* () = sleep 1. in
                    go (stream + (2 * n)) rest
              in
              go 1 batches);
          let* () =
            S.serve server
              {
                server = Server.raw ignore;
                closed = false;
                link = Some (up, down);
              }
          in
          print "%s"
            (match h2_find_goaway (Buffer.contents down.data) with
            | [] -> "not cut"
            | (_, code, why) :: _ -> Printf.sprintf "cut: %d, %s" code why);
          return ()))
    [
      (10, [ 10 ]);
      (10, [ 11 ]);
      (10, [ 10; 2; 2 ]);
      (10, [ 10; 3 ]);
      (max_int, [ 2000 ]);
    ];
  test "HTTP/2 DoS: token bucket refills over time"
    ~config:{ Httpd.Server.default_config with protocols = [ `Http2 ] }
    (fun _ -> return (S.response 200 (String "ok")))
    (fun _ server ->
      let sleep d =
        Vrun.wait (fun k ->
            Vrun.after d k;
            ignore)
      in
      let up : Vrun.pipe =
        { data = Buffer.create 4096; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 4096; eof = false; gone = false }
      in
      Buffer.add_string up.data h2_preface;
      Buffer.add_string up.data (h2_frame ~typ:4 ~flags:0 ~stream:0 "");
      Buffer.add_string up.data
        (repeat 80 (h2_frame ~typ:6 ~flags:0 ~stream:0 "12345678"));
      let sock : Vrun.socket =
        { server = Server.raw ignore; closed = false; link = Some (up, down) }
      in
      let p = S.serve server sock in
      let* () = sleep 5. in
      Buffer.add_string up.data
        (repeat 80 (h2_frame ~typ:6 ~flags:0 ~stream:0 "12345678"));
      let hdrs =
        h2_encode_headers
          [ (":method", "GET"); (":scheme", "http"); (":path", "/alive") ]
      in
      Buffer.add_string up.data (h2_frame ~typ:1 ~flags:5 ~stream:1 hdrs);
      up.eof <- true;
      let* () = p in
      let goaways = h2_find_goaway (Buffer.contents down.data) in
      print "goaways=%d conns=%d" (List.length goaways) (S.connections server);
      return ());
  test "drain HTTP/1.1: finishes in-flight with Connection: close, drops idle"
    ~protocols:[ `Http1 ]
    (fun r ->
      if r.target = "/slow" then
        let* () =
          Vrun.wait (fun k ->
              Vrun.after 1. k;
              ignore)
        in
        return (S.response 200 (String "slow-done"))
      else return (S.response 200 (String "fast-done")))
    (fun client server ->
      let sleep d =
        Vrun.wait (fun k ->
            Vrun.after d k;
            ignore)
      in
      (* Establish an idle keep-alive connection. *)
      let* () =
        fetch ~label:"idle: " client (request "http://example.test/1")
      in
      (* Start an in-flight request on a second connection. *)
      let c2 =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with protocols = [ `Http1 ] }
          ()
      in
      let p_slow =
        let* r = Req.send c2 (request "http://example.test/slow") in
        match r with
        | Error e ->
            print "slow: error %s" (C.error_to_string e);
            return ()
        | Ok resp ->
            let conn_hdr =
              Option.value ~default:"<none>"
                (Navette_kit.Headers.get resp.headers "connection")
            in
            let* body = Client.Body.to_string resp.body in
            print "slow: %d conn=%s body=%s" resp.status conn_hdr
              (match body with Ok s -> s | Error _ -> "err");
            return ()
      in
      let* () = ticks 3 in
      print "before drain: conns=%d" (S.connections server);
      let p_drain = S.drain ~timeout:5. server in
      let* () = ticks 3 in
      print "during drain (idle closed): conns=%d" (S.connections server);
      (* New connection during drain is rejected immediately. *)
      let c3 =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with protocols = [ `Http1 ] }
          ()
      in
      let* () = fetch ~label:"new: " c3 (request "http://example.test/new") in
      let* () = sleep 1.2 in
      let* () = p_slow in
      let* () = p_drain in
      print "after drain: conns=%d" (S.connections server);
      return ());
  test
    "drain HTTP/2: sends GOAWAY, refuses new stream, finishes large in-flight"
    ~config:{ Httpd.Server.default_config with protocols = [ `Http2 ] }
    (fun r ->
      if r.target = "/slow" then
        let* () =
          Vrun.wait (fun k ->
              Vrun.after 1. k;
              ignore)
        in
        return (S.response 200 (String (String.make 100_000 'z')))
      else return (S.response 200 (String "ok")))
    (fun _ server ->
      let sleep d =
        Vrun.wait (fun k ->
            Vrun.after d k;
            ignore)
      in
      (* Use httpc for the in-flight 100 KiB flow-controlled stream, and a raw
         H2 socket to inspect GOAWAY + REFUSED_STREAM. *)
      let c =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
          ()
      in
      let p_big =
        let* r = Req.send c (request "http://example.test/slow") in
        match r with
        | Error e ->
            print "h2 slow: error %s" (C.error_to_string e);
            return ()
        | Ok resp ->
            let* body = Client.Body.to_string resp.body in
            print "h2 slow: %d len=%s" resp.status
              (match body with
              | Ok s -> string_of_int (String.length s)
              | Error _ -> "err");
            return ()
      in
      let up : Vrun.pipe =
        { data = Buffer.create 256; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 4096; eof = false; gone = false }
      in
      let slow_hdrs =
        h2_encode_headers
          [ (":method", "GET"); (":scheme", "http"); (":path", "/slow") ]
      in
      Buffer.add_string up.data h2_preface;
      Buffer.add_string up.data (h2_frame ~typ:4 ~flags:0 ~stream:0 "");
      Buffer.add_string up.data (h2_frame ~typ:1 ~flags:5 ~stream:1 slow_hdrs);
      let sock : Vrun.socket =
        { server = Server.raw ignore; closed = false; link = Some (up, down) }
      in
      let p_raw = S.serve server sock in
      let* () = ticks 5 in
      let p_drain = S.drain ~timeout:5. server in
      let* () = ticks 3 in
      (* Open stream 3 after GOAWAY: must be refused with REFUSED_STREAM (7). *)
      let new_hdrs =
        h2_encode_headers
          [ (":method", "GET"); (":scheme", "http"); (":path", "/new") ]
      in
      Buffer.add_string up.data (h2_frame ~typ:1 ~flags:5 ~stream:3 new_hdrs);
      (* Grant plenty of flow-control window on stream 1 and conn so the 100 KiB
         response finishes on the raw socket too. *)
      Buffer.add_string up.data
        (h2_frame ~typ:8 ~flags:0 ~stream:0 "\x00\x04\x00\x00");
      Buffer.add_string up.data
        (h2_frame ~typ:8 ~flags:0 ~stream:1 "\x00\x04\x00\x00");
      let* () = sleep 1.5 in
      let* () = p_big in
      let* () = p_raw in
      let* () = p_drain in
      let raw_out = Buffer.contents down.data in
      let goaways = h2_find_goaway raw_out in
      let rsts = h2_find_rst raw_out in
      print "raw goaways=%s rsts=%s conns=%d"
        (String.concat ";"
           (List.map
              (fun (last, code, _) -> Printf.sprintf "(%d,%d)" last code)
              goaways))
        (String.concat ";"
           (List.map (fun (s, code) -> Printf.sprintf "(%d,%d)" s code) rsts))
        (S.connections server);
      return ());
  test "drain timeout forces close on stuck handler" ~protocols:[ `Http1 ]
    (fun _ ->
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 10. k;
            ignore)
      in
      return (S.response 200 (String "late")))
    (fun client server ->
      let p_req =
        fetch ~label:"stuck: " client (request "http://example.test/stuck")
      in
      let* () = ticks 3 in
      let t0 = Vrun.now () in
      let* () = S.drain ~timeout:1. server in
      let dt = Vrun.now () -. t0 in
      print "drain finished in %.1fs, conns=%d" dt (S.connections server);
      p_req);
  test "drain on empty server and invalid timeout"
    (fun _ -> return (S.response 200 Empty))
    (fun _ server ->
      let check_bad label timeout =
        match S.drain ~timeout server with
        | _ -> print "%s: unexpectedly accepted" label
        | exception Invalid_argument _ -> print "%s: rejected" label
      in
      check_bad "drain(-1)" (-1.);
      check_bad "drain(nan)" Float.nan;
      let* () = S.drain ~timeout:0. server in
      print "empty drain(0): ok, conns=%d" (S.connections server);
      return ());

  (* --- HTTP/1.1 Upgrade (101 Switching Protocols) --- *)
  let read_exact_client u n =
    let buf = Buffer.create n in
    let rec loop () =
      if Buffer.length buf >= n then return (Ok (Buffer.contents buf))
      else
        let* r = Client.Upgraded.read u in
        match r with
        | Error e -> return (Error e)
        | Ok None -> return (Ok (Buffer.contents buf))
        | Ok (Some s) ->
            Buffer.add_string buf s;
            loop ()
    in
    loop ()
  in
  let echo_upgrade ?(first = "") ?(headers = []) protocol =
    S.upgrade ~protocol ~headers (fun u ->
        let* () =
          if first = "" then return ()
          else
            let* _ = S.Upgraded.write u first in
            return ()
        in
        let rec loop () =
          let* r = S.Upgraded.read u in
          match r with
          | Ok (Some s) -> (
              let* w = S.Upgraded.write u ("echo:" ^ s) in
              match w with Ok () -> loop () | Error _ -> return ())
          | Ok None | Error _ -> return ()
        in
        loop ())
  in

  test "upgrade: bidirectional exchange with Httpc.Client.upgrade (ws://)"
    (fun r ->
      if r.target = "/chat" then
        return
          (echo_upgrade ~first:"hi"
             ~headers:
               [
                 ("Sec-WebSocket-Accept", "abc");
                 ("Connection", "keep-alive");
                 ("Upgrade", "wrong");
               ]
             "websocket")
      else return (S.response 401 (String "denied")))
    (fun client server ->
      let* r =
        Client.upgrade client ~protocol:"websocket" `GET
          "ws://example.test/chat"
      in
      let* () =
        match r with
        | Error e ->
            print "upgrade error: %s" (C.error_to_string e);
            return ()
        | Ok (`Response resp) ->
            print "unexpected response: %d" resp.status;
            return ()
        | Ok (`Upgraded u) ->
            print "accept=%s conns=%d"
              (Option.value ~default:"none"
                 (Navette_kit.Headers.get
                    (Client.Upgraded.headers u)
                    "sec-websocket-accept"))
              (S.connections server);
            let* first = read_exact_client u 2 in
            print "first=%s"
              (match first with Ok s -> s | Error e -> C.error_to_string e);
            let* _ = Client.Upgraded.write u "hello" in
            let* r1 = read_exact_client u 10 in
            print "r1=%s"
              (match r1 with Ok s -> s | Error e -> C.error_to_string e);
            let* _ = Client.Upgraded.write u "again" in
            let* r2 = read_exact_client u 10 in
            print "r2=%s"
              (match r2 with Ok s -> s | Error e -> C.error_to_string e);
            Client.Upgraded.close u;
            let* () = ticks 5 in
            return ()
      in
      (* Declined upgrade returns an ordinary response *)
      let* r2 =
        Client.upgrade client ~protocol:"websocket" `GET
          "ws://example.test/denied"
      in
      match r2 with
      | Ok (`Response resp) ->
          let* body = Client.Body.to_string resp.body in
          print "declined: %d %s" resp.status
            (match body with Ok s -> s | Error _ -> "err");
          Client.close client;
          return ()
      | _ ->
          print "declined: unexpected";
          return ());

  test "upgrade: wss:// with ocaml-tls" ~tls:(C.Ocaml_tls authenticator)
    ~server_tls:(server_tls [ "h2"; "http/1.1" ])
    (fun r ->
      print "handler protocol=%s https=%b" (protocol r.protocol) r.https;
      return (echo_upgrade ~first:"tls!" "websocket"))
    (fun client _ ->
      let* r =
        Client.upgrade client ~protocol:"websocket" `GET
          "wss://example.test/chat"
      in
      match r with
      | Ok (`Upgraded u) ->
          let* first = read_exact_client u 4 in
          print "first=%s"
            (match first with Ok s -> s | Error e -> C.error_to_string e);
          let* _ = Client.Upgraded.write u "secret" in
          let* r1 = read_exact_client u 11 in
          print "r1=%s"
            (match r1 with Ok s -> s | Error e -> C.error_to_string e);
          Client.Upgraded.close u;
          let* () = ticks 5 in
          Client.close client;
          return ()
      | Ok (`Response resp) ->
          print "unexpected %d" resp.status;
          return ()
      | Error e ->
          print "error: %s" (C.error_to_string e);
          return ());

  test "upgrade: pipelined raw bytes after request head with FIN"
    ~protocols:[ `Http1 ]
    (fun _ ->
      return
        (S.upgrade ~protocol:"test" (fun u ->
             let buf = Buffer.create 16 in
             let rec drain_in () =
               let* r = S.Upgraded.read_slice u in
               match r with
               | Ok (Some { buf = bs; off; len }) ->
                   Buffer.add_string buf (Bigstringaf.substring bs ~off ~len);
                   drain_in ()
               | Ok None -> return ()
               | Error e ->
                   print "server read err: %s" (Httpd.Server.error_to_string e);
                   return ()
             in
             let* () = drain_in () in
             print "server saw: %S" (Buffer.contents buf);
             let* w = S.Upgraded.write u "reply" in
             print "server write after client FIN: %s"
               (match w with
               | Ok () -> "ok"
               | Error e -> Httpd.Server.error_to_string e);
             return ())))
    (fun _ server ->
      let up : Vrun.pipe =
        { data = Buffer.create 256; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 256; eof = false; gone = false }
      in
      Buffer.add_string up.data
        "GET /ws HTTP/1.1\r\n\
         Host: example.test\r\n\
         Connection: Upgrade\r\n\
         Upgrade: test\r\n\
         \r\n\
         pipelined!";
      up.eof <- true;
      let sock : Vrun.socket =
        { server = Server.raw ignore; closed = false; link = Some (up, down) }
      in
      let* () = S.serve server sock in
      print "raw wire: %S" (Buffer.contents down.data);
      return ());

  test "upgrade: quiet session has no read_timeout or idle_timeout"
    ~config:
      { Httpd.Server.default_config with read_timeout = 1.; idle_timeout = 1. }
    (fun _ -> return (echo_upgrade "websocket"))
    (fun client _ ->
      let* r =
        Client.upgrade client ~protocol:"websocket" `GET
          "ws://example.test/chat"
      in
      match r with
      | Ok (`Upgraded u) ->
          let* () =
            Vrun.wait (fun k ->
                Vrun.after 5. k;
                ignore)
          in
          let* _ = Client.Upgraded.write u "late" in
          let* r1 = read_exact_client u 9 in
          print "at %.0fs: %s" (Vrun.now ())
            (match r1 with Ok s -> s | Error e -> C.error_to_string e);
          Client.Upgraded.close u;
          let* () = ticks 5 in
          Client.close client;
          return ()
      | _ ->
          print "unexpected";
          return ());

  test "upgrade: cancelled read preserves bytes for next read"
    (fun _ ->
      return
        (S.upgrade ~protocol:"test" (fun u ->
             let p = S.Upgraded.read u in
             Vrun.after 1. (fun () -> Vrun.cancel p);
             let* () =
               Vrun.catch
                 (fun () ->
                   let* _ = p in
                   print "not cancelled?";
                   return ())
                 (fun _ ->
                   print "read cancelled at %.0fs" (Vrun.now ());
                   return ())
             in
             let* r = S.Upgraded.read u in
             print "next read: %s"
               (match r with
               | Ok (Some s) -> s
               | Ok None -> "eof"
               | Error e -> Httpd.Server.error_to_string e);
             let* _ = S.Upgraded.write u "got-it" in
             return ())))
    (fun client _ ->
      let* r =
        Client.upgrade client ~protocol:"test" `GET "ws://example.test/chat"
      in
      match r with
      | Ok (`Upgraded u) ->
          let* () =
            Vrun.wait (fun k ->
                Vrun.after 2. k;
                ignore)
          in
          let* _ = Client.Upgraded.write u "kept" in
          let* reply = read_exact_client u 6 in
          print "client got: %s"
            (match reply with Ok s -> s | Error e -> C.error_to_string e);
          Client.Upgraded.close u;
          let* () = ticks 5 in
          Client.close client;
          return ()
      | _ ->
          print "unexpected";
          return ());

  test
    "upgrade: concurrent writes, close flushes queued write, late write fails"
    (fun _ ->
      return
        (S.upgrade ~protocol:"test" (fun u ->
             let w1 = S.Upgraded.write u "one-" in
             let w2 = S.Upgraded.write u "two" in
             S.Upgraded.close u;
             let* r1 = w1 in
             let* r2 = w2 in
             let* r3 = S.Upgraded.write u "late" in
             let show = function
               | Ok () -> "ok"
               | Error e -> Httpd.Server.error_to_string e
             in
             print "w1=%s w2=%s late=%s" (show r1) (show r2) (show r3);
             return ())))
    (fun client _ ->
      let* r =
        Client.upgrade client ~protocol:"test" `GET "ws://example.test/chat"
      in
      match r with
      | Ok (`Upgraded u) ->
          let* all = read_exact_client u 100 in
          print "client received: %S"
            (match all with Ok s -> s | Error e -> C.error_to_string e);
          Client.Upgraded.close u;
          let* () = ticks 5 in
          Client.close client;
          return ()
      | _ ->
          print "unexpected";
          return ());

  print "== upgrade: validation and protocol errors";
  Vrun.reset ();
  let errors = ref [] in
  let check_bad_proto p =
    match S.upgrade ~protocol:p (fun _ -> return ()) with
    | _ -> print "proto %S: accepted" p
    | exception Invalid_argument _ -> print "proto %S: rejected" p
  in
  check_bad_proto "web socket";
  check_bad_proto "";
  check_bad_proto "a/b/c";
  (match S.upgrade ~protocol:"TLS/1.0" (fun _ -> return ()) with
  | _ -> print "proto \"TLS/1.0\": accepted"
  | exception Invalid_argument _ -> print "proto \"TLS/1.0\": rejected");
  let server =
    S.create
      ~on_error:(fun _ e _ -> errors := Printexc.to_string e :: !errors)
      ()
      (fun r ->
        match r.target with
        | "/h2" -> return (S.upgrade ~protocol:"test" (fun _ -> return ()))
        | "/h10" -> return (S.upgrade ~protocol:"test" (fun _ -> return ()))
        | "/unread" -> return (S.upgrade ~protocol:"test" (fun _ -> return ()))
        | "/read-then-upgrade" ->
            let* body = S.Body.to_string r.body in
            print "read body before upgrade: %s"
              (match body with Ok s -> s | Error _ -> "err");
            return
              (S.upgrade ~protocol:"test" (fun u ->
                   let* _ = S.Upgraded.write u "after-body" in
                   return ()))
        | "/bad-status" ->
            return (S.response 200 (S.Upgrade (fun _ -> return ())))
        | "/raise" ->
            return
              (S.upgrade ~protocol:"test" (fun _ -> failwith "boom in upgrade"))
        | _ -> return (S.response 200 Empty))
  in
  serve server;
  Vrun.run (fun () ->
      (* 1. Upgrade on HTTP/2 -> 500 *)
      let c_h2 =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
          ()
      in
      let* () = fetch ~label:"h2: " c_h2 (request "http://example.test/h2") in
      Client.close c_h2;
      (* 2. Upgrade on HTTP/1.0 -> 500 *)
      let raw_req wire =
        let up : Vrun.pipe =
          { data = Buffer.create 128; eof = true; gone = false }
        and down : Vrun.pipe =
          { data = Buffer.create 128; eof = false; gone = false }
        in
        Buffer.add_string up.data wire;
        let sock : Vrun.socket =
          { server = Server.raw ignore; closed = false; link = Some (up, down) }
        in
        let* () = S.serve server sock in
        return (Buffer.contents down.data)
      in
      let* out_h10 =
        raw_req
          "GET /h10 HTTP/1.0\r\nConnection: Upgrade\r\nUpgrade: test\r\n\r\n"
      in
      print "h10: %s" (List.hd (String.split_on_char '\r' out_h10));
      (* 3. Upgrade with unread body -> 500 *)
      let* out_unread =
        raw_req
          "POST /unread HTTP/1.1\r\n\
           Host: example.test\r\n\
           Content-Length: 5\r\n\
           Connection: Upgrade\r\n\
           Upgrade: test\r\n\
           \r\n\
           hello"
      in
      print "unread: %s" (List.hd (String.split_on_char '\r' out_unread));
      (* 4. Upgrade after reading body -> 101 + "after-body" *)
      let* out_read =
        raw_req
          "POST /read-then-upgrade HTTP/1.1\r\n\
           Host: example.test\r\n\
           Content-Length: 5\r\n\
           Connection: Upgrade\r\n\
           Upgrade: test\r\n\
           \r\n\
           hello"
      in
      print "read-then-upgrade: %S" out_read;
      (* 5. Non-101 status with Upgrade body -> 500 *)
      let c_h1 =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with protocols = [ `Http1 ] }
          ()
      in
      let* () =
        fetch ~label:"bad-status: " c_h1
          (request "http://example.test/bad-status")
      in
      (* 6. Exception inside upgrade callback calls on_error and closes *)
      let* r_raise =
        Client.upgrade c_h1 ~protocol:"test" `GET "ws://example.test/raise"
      in
      let* () =
        match r_raise with
        | Ok (`Upgraded u) ->
            let* res = Client.Upgraded.read u in
            print "after callback exn: %s"
              (match res with
              | Ok None -> "eof"
              | Ok (Some s) -> s
              | Error e -> C.error_to_string e);
            Client.Upgraded.close u;
            return ()
        | _ ->
            print "after callback exn: unexpected";
            return ()
      in
      Client.close c_h1;
      return ());
  Vrun.settle ();
  print "errors=%d conns=%d" (List.length !errors) (S.connections server);

  test "upgrade: drain waits for active session, timeout forces close"
    (fun _ ->
      return
        (S.upgrade ~protocol:"test" (fun u ->
             let* r = S.Upgraded.read u in
             print "server upgraded read on drain timeout: %s"
               (match r with
               | Ok None -> "eof"
               | Ok (Some s) -> s
               | Error e -> Httpd.Server.error_to_string e);
             return ())))
    (fun client server ->
      let* r =
        Client.upgrade client ~protocol:"test" `GET "ws://example.test/chat"
      in
      match r with
      | Ok (`Upgraded u) ->
          let* () = ticks 3 in
          let t0 = Vrun.now () in
          let* () = S.drain ~timeout:1. server in
          let dt = Vrun.now () -. t0 in
          print "drain finished in %.1fs, conns=%d" dt (S.connections server);
          let* cr = Client.Upgraded.read u in
          print "client read after drain: %s"
            (match cr with
            | Ok None -> "eof"
            | Ok (Some s) -> s
            | Error e -> C.error_to_string e);
          Client.Upgraded.close u;
          Client.close client;
          return ()
      | _ ->
          print "unexpected";
          return ());

  print
    "== upgrade: Connection: close, Upgrade (pipelined, follow-up, write fail)";
  Vrun.reset ();
  let cb_called = ref false in
  let server =
    S.create () (fun r ->
        return
          (S.upgrade ~protocol:"test" (fun u ->
               cb_called := true;
               let* stale = S.Body.next r.body in
               print "stale body read: %s"
                 (match stale with
                 | Ok None -> "eof"
                 | Ok (Some s) -> "data:" ^ s
                 | Error e -> "err:" ^ Httpd.Server.error_to_string e);
               let* msg = S.Upgraded.read u in
               let s =
                 match msg with
                 | Ok (Some s) -> s
                 | Ok None -> "<eof>"
                 | Error e -> "<err:" ^ Httpd.Server.error_to_string e ^ ">"
               in
               print "upgraded read: %S" s;
               let* _ = S.Upgraded.write u ("echo:" ^ s) in
               return ())))
  in
  Vrun.run (fun () ->
      (* A: Connection: close, Upgrade with pipelined bytes + EOF *)
      let up_a : Vrun.pipe =
        { data = Buffer.create 128; eof = true; gone = false }
      and down_a : Vrun.pipe =
        { data = Buffer.create 128; eof = false; gone = false }
      in
      Buffer.add_string up_a.data
        "GET /ws HTTP/1.1\r\n\
         Host: example.test\r\n\
         Connection: close, Upgrade\r\n\
         Upgrade: test\r\n\
         \r\n\
         pipelined-msg";
      let sock_a : Vrun.socket =
        {
          server = Server.raw ignore;
          closed = false;
          link = Some (up_a, down_a);
        }
      in
      let* () = S.serve server sock_a in
      print "pipelined response: %S" (Buffer.contents down_a.data);
      (* B: Connection: close, Upgrade with post-101 bytes sent later *)
      let up_b : Vrun.pipe =
        { data = Buffer.create 128; eof = false; gone = false }
      and down_b : Vrun.pipe =
        { data = Buffer.create 128; eof = false; gone = false }
      in
      Buffer.add_string up_b.data
        "GET /ws HTTP/1.1\r\n\
         Host: example.test\r\n\
         Connection: close, Upgrade\r\n\
         Upgrade: test\r\n\
         \r\n";
      let sock_b : Vrun.socket =
        {
          server = Server.raw ignore;
          closed = false;
          link = Some (up_b, down_b);
        }
      in
      let p_b = S.serve server sock_b in
      let* () = ticks 5 in
      Buffer.add_string up_b.data "after-101";
      up_b.eof <- true;
      let* () = p_b in
      print "follow-up response: %S" (Buffer.contents down_b.data);
      (* C: Write failure while sending 101 must not invoke upgrade callback *)
      cb_called := false;
      let up_c : Vrun.pipe =
        { data = Buffer.create 128; eof = false; gone = false }
      and down_c : Vrun.pipe =
        { data = Buffer.create 128; eof = false; gone = true }
      in
      Buffer.add_string up_c.data
        "GET /ws HTTP/1.1\r\n\
         Host: example.test\r\n\
         Connection: Upgrade\r\n\
         Upgrade: test\r\n\
         \r\n";
      let sock_c : Vrun.socket =
        {
          server = Server.raw ignore;
          closed = false;
          link = Some (up_c, down_c);
        }
      in
      let* () = S.serve server sock_c in
      print "write-failed callback called: %b, conns=%d" !cb_called
        (S.connections server);
      return ());

  test "Body.next_slice: cancelled read does not leak stale read_timeout"
    ~protocols:[ `Http1 ]
    ~config:{ Httpd.Server.default_config with read_timeout = 1.0 }
    (fun r ->
      let p1 = S.Body.next_slice r.body in
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 0.2 k;
            ignore)
      in
      Vrun.cancel p1;
      let show = function
        | Ok (Some (s : S.Body.slice)) ->
            Bigstringaf.substring s.buf ~off:s.off ~len:s.len
        | Ok None -> "<eof>"
        | Error e -> "<err:" ^ Httpd.Server.error_to_string e ^ ">"
      in
      let* s2 = S.Body.next_slice r.body in
      let s2 = show s2 in
      let* s3 = S.Body.next_slice r.body in
      let s3 = show s3 in
      let* s4 = S.Body.next_slice r.body in
      let s4 = show s4 in
      return (S.response 200 (String (s2 ^ "+" ^ s3 ^ "+" ^ s4))))
    (fun client _ ->
      let step = ref 0 in
      let body =
        Client.Stream
          {
            length = None;
            next =
              (fun () ->
                incr step;
                match !step with
                | 1 ->
                    let* () =
                      Vrun.wait (fun k ->
                          Vrun.after 0.6 k;
                          ignore)
                    in
                    return (Some "one")
                | 2 ->
                    (* 0.8s after chunk 1 (< 1.0s read_timeout), but at t=1.4s
                       which is after Read 2's 0.2+1.0=1.2s timer would fire
                       if it were not cancelled when Read 2 completed. *)
                    let* () =
                      Vrun.wait (fun k ->
                          Vrun.after 0.8 k;
                          ignore)
                    in
                    return (Some "two")
                | _ -> return None);
            release = ignore;
          }
      in
      let* () =
        fetch client (request ~meth:`POST ~body "http://example.test/cancel")
      in
      Client.close client;
      return ());

  test
    "HTTP/1.1: drain with buffered response on slow client does not hard-close"
    ~protocols:[ `Http1 ]
    (fun _ -> return (S.response 200 (String (String.make 200_000 'x'))))
    (fun client server ->
      let* res = Req.send client (request "http://example.test/big") in
      match res with
      | Error e ->
          print "unexpected error: %s" (kind e);
          return ()
      | Ok resp ->
          let drain_p = S.drain ~timeout:5. server in
          (* Wait longer than the 1.0s close timer before reading the body. *)
          let* () =
            Vrun.wait (fun k ->
                Vrun.after 1.5 k;
                ignore)
          in
          let* body = Client.Body.to_string resp.body in
          print "body len: %s"
            (match body with
            | Ok s -> string_of_int (String.length s)
            | Error e -> kind e);
          let* () = drain_p in
          Client.close client;
          return ());

  print "== HTTP/2: drain after rejected streams and late request trailers";
  Vrun.reset ();
  let h2_frame ~typ ~flags ~stream payload =
    let len = String.length payload in
    let b = Bytes.create (9 + len) in
    Bytes.set b 0 (Char.chr ((len lsr 16) land 0xff));
    Bytes.set b 1 (Char.chr ((len lsr 8) land 0xff));
    Bytes.set b 2 (Char.chr (len land 0xff));
    Bytes.set b 3 (Char.chr typ);
    Bytes.set b 4 (Char.chr flags);
    Bytes.set b 5 (Char.chr ((stream lsr 24) land 0x7f));
    Bytes.set b 6 (Char.chr ((stream lsr 16) land 0xff));
    Bytes.set b 7 (Char.chr ((stream lsr 8) land 0xff));
    Bytes.set b 8 (Char.chr (stream land 0xff));
    Bytes.blit_string payload 0 b 9 len;
    Bytes.unsafe_to_string b
  in
  let hpack_lit fields =
    String.concat ""
      (List.map
         (fun (k, v) ->
           "\x00"
           ^ String.make 1 (Char.chr (String.length k))
           ^ k
           ^ String.make 1 (Char.chr (String.length v))
           ^ v)
         fields)
  in
  let h2_preface = "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" in
  let h2_settings = h2_frame ~typ:4 ~flags:0 ~stream:0 "" in
  let release = ref ignore in
  let trailers_done = ref None in
  let server_h2 =
    S.create
      ~config:{ Httpd.Server.default_config with max_concurrent_streams = 1 } ()
      (fun r ->
        match r.target with
        | "/hold" ->
            let* () =
              Vrun.wait (fun k ->
                  release := k;
                  ignore)
            in
            return (S.response 200 (String "held"))
        | "/tr" ->
            let p =
              let* () = ticks 5 in
              let* b = S.Body.to_string r.body in
              let tr = S.Body.trailers r.body in
              print "late trailers body=%s trailers=%s"
                (match b with
                | Ok s -> s
                | Error e -> Httpd.Server.error_to_string e)
                (String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) tr));
              return ()
            in
            trailers_done := Some p;
            return (S.response 200 (String "fast"))
        | _ -> return (S.response 200 (String "ok")))
  in
  Vrun.run (fun () ->
      (* 1: MAX_CONCURRENT_STREAMS=1 rejections + graceful drain finishes promptly *)
      let up1 : Vrun.pipe =
        { data = Buffer.create 256; eof = false; gone = false }
      and down1 : Vrun.pipe =
        { data = Buffer.create 256; eof = false; gone = false }
      in
      let req_h path =
        hpack_lit [ (":method", "GET"); (":scheme", "http"); (":path", path) ]
      in
      Buffer.add_string up1.data
        (h2_preface ^ h2_settings
        ^ h2_frame ~typ:1 ~flags:5 ~stream:1 (req_h "/hold")
        ^ h2_frame ~typ:1 ~flags:5 ~stream:3 (req_h "/rej1")
        ^ h2_frame ~typ:1 ~flags:5 ~stream:5 (req_h "/rej2")
        ^ h2_frame ~typ:1 ~flags:5 ~stream:7 (req_h "/rej3"));
      let sock1 : Vrun.socket =
        { server = Server.raw ignore; closed = false; link = Some (up1, down1) }
      in
      let serve1 = S.serve server_h2 sock1 in
      let* () = ticks 5 in
      let t0 = Vrun.now () in
      let drain_p = S.drain ~timeout:5. server_h2 in
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 0.1 k;
            ignore)
      in
      !release ();
      let* () = drain_p in
      let dt = Vrun.now () -. t0 in
      up1.eof <- true;
      let* () = serve1 in
      print "h2 drain after rejections: %.1fs, conns=%d" dt
        (S.connections server_h2);
      (* 2: Request trailers arriving after server finished response *)
      let server_tr =
        S.create () (fun r ->
            let p =
              let* () = ticks 5 in
              let* b = S.Body.to_string r.body in
              let tr = S.Body.trailers r.body in
              print "late trailers body=%s trailers=%s"
                (match b with
                | Ok s -> s
                | Error e -> Httpd.Server.error_to_string e)
                (String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) tr));
              return ()
            in
            trailers_done := Some p;
            return (S.response 200 (String "fast")))
      in
      let up2 : Vrun.pipe =
        { data = Buffer.create 256; eof = false; gone = false }
      and down2 : Vrun.pipe =
        { data = Buffer.create 256; eof = false; gone = false }
      in
      let post_h =
        hpack_lit [ (":method", "POST"); (":scheme", "http"); (":path", "/tr") ]
      in
      Buffer.add_string up2.data
        (h2_preface ^ h2_settings
        ^ h2_frame ~typ:1 ~flags:4 ~stream:1 post_h
        ^ h2_frame ~typ:0 ~flags:0 ~stream:1 "hello"
        ^ h2_frame ~typ:1 ~flags:5 ~stream:1
            (hpack_lit [ ("x-late", "preserved") ]));
      let sock2 : Vrun.socket =
        { server = Server.raw ignore; closed = false; link = Some (up2, down2) }
      in
      let serve2 = S.serve server_tr sock2 in
      (* Wait until server has finished writing 200 "fast" (stream Closed
         Finished) and the deferred task has read the body and trailers. *)
      let* () = ticks 10 in
      let* () = match !trailers_done with Some p -> p | None -> return () in
      up2.eof <- true;
      let* () = serve2 in
      return ())

let counting_authenticator count =
 fun ?ip ~host certs ->
  incr count;
  authenticator ?ip ~host certs

let () =
  let close_handler (r : S.request) =
    return
      (S.response
         ~headers:
           [ ("x-protocol", protocol r.protocol); ("connection", "close") ]
         200 (String r.target))
  in
  let cert_checks = ref 0 in
  test "TLS 1.3 session resumption by default (HTTP/1.1)"
    ~tls:(C.Ocaml_tls (counting_authenticator cert_checks))
    ~server_tls:(server_tls [ "http/1.1" ])
    close_handler
    (fun client _ ->
      (* ocaml-tls issues a ticket on full handshakes (conns 1 and 3) and not
         on resumed ones (conns 2 and 4), so 4 connections do 2 cert checks. *)
      let* () = fetch client (request "https://example.test/1") in
      let* () = fetch client (request "https://example.test/2") in
      let* () = fetch client (request "https://example.test/3") in
      let* () = fetch client (request "https://example.test/4") in
      print "cert checks: %d" !cert_checks;
      return ());
  let cert_checks_h2 = ref 0 in
  test "TLS 1.3 session resumption by default (HTTP/2)"
    ~tls:(C.Ocaml_tls (counting_authenticator cert_checks_h2))
    ~server_tls:(server_tls [ "h2"; "http/1.1" ])
    ~config:{ Httpd.Server.default_config with idle_timeout = 1. }
    echo
    (fun client server ->
      let* () = fetch client (request "https://example.test/h2-1") in
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 2. k;
            ignore)
      in
      print "after idle: server conns=%d" (S.connections server);
      let* () = fetch client (request "https://example.test/h2-2") in
      print "cert checks: %d" !cert_checks_h2;
      return ());
  print "== Httpd.Server.ticket_cache validation";
  let check_invalid label f =
    match f () with
    | _ -> print "%s: unexpected ok" label
    | exception Invalid_argument _ -> print "%s: rejected" label
  in
  check_invalid "max_tickets=0" (fun () ->
      Httpd.Server.ticket_cache ~max_tickets:0 ~now:Vrun.now ());
  check_invalid "lifetime=0" (fun () ->
      Httpd.Server.ticket_cache ~lifetime:0l ~now:Vrun.now ());
  check_invalid "lifetime=604801" (fun () ->
      Httpd.Server.ticket_cache ~lifetime:604801l ~now:Vrun.now ());
  print "== Httpd.Server.ticket_cache eviction, expiry, and fallback";
  Vrun.reset ();
  let hits = ref 0 in
  let misses = ref 0 in
  let last_id = ref None in
  let tc =
    Httpd.Server.ticket_cache ~max_tickets:1 ~lifetime:120l ~now:Vrun.now ()
  in
  let tc_spy =
    {
      tc with
      lookup =
        (fun id ->
          match tc.lookup id with
          | None ->
              incr misses;
              None
          | Some _ as r ->
              incr hits;
              r);
      ticket_granted =
        (fun psk epoch ->
          last_id := Some psk.identifier;
          tc.ticket_granted psk epoch);
    }
  in
  let tls_capped =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ Certs.cert ], Certs.key))
         ~alpn_protocols:[ "http/1.1" ] ~ticket_cache:tc_spy ())
  in
  let server_capped = S.create ~tls:tls_capped () close_handler in
  serve server_capped;
  let checks_a = ref 0 and checks_b = ref 0 in
  let client_a =
    Client.create ~tls:(C.Ocaml_tls (counting_authenticator checks_a)) ()
  in
  let client_b =
    Client.create ~tls:(C.Ocaml_tls (counting_authenticator checks_b)) ()
  in
  Vrun.run (fun () ->
      (* A gets T1; B gets T2 and evicts T1 (max_tickets=1). *)
      let* () =
        fetch ~label:"a1: " client_a (request "https://example.test/a1")
      in
      let* () =
        fetch ~label:"b1: " client_b (request "https://example.test/b1")
      in
      (* B resumes with T2 (no cert check). *)
      let* () =
        fetch ~label:"b2: " client_b (request "https://example.test/b2")
      in
      (* A offers evicted T1 -> miss, clean fallback to full handshake, gets T3. *)
      let* () =
        fetch ~label:"a2: " client_a (request "https://example.test/a2")
      in
      let id_t3 = Option.get !last_id in
      (* Advance past lifetime=120s: A falls back to a full handshake (issuing
         T4), which also prunes expired T3 from the cache. *)
      let* () =
        Vrun.wait (fun k ->
            Vrun.after 125. k;
            ignore)
      in
      let* () =
        fetch ~label:"a3: " client_a (request "https://example.test/a3")
      in
      let pruned = tc.lookup id_t3 = None in
      print "checks_a=%d checks_b=%d hits=%d misses=%d pruned=%b" !checks_a
        !checks_b !hits !misses pruned;
      return ());
  Vrun.settle ();
  (* Explicit ~ticket_cache is not overwritten by S.create. *)
  let noop_tc =
    {
      Tls.Config.lookup = (fun _ -> None);
      ticket_granted = (fun _ _ -> ());
      lifetime = 0l;
      timestamp = (fun () -> Ptime.epoch);
    }
  in
  let tls_disabled =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ Certs.cert ], Certs.key))
         ~alpn_protocols:[ "http/1.1" ] ~ticket_cache:noop_tc ())
  in
  let checks_disabled = ref 0 in
  test "explicit ticket_cache disables resumption when overridden"
    ~tls:(C.Ocaml_tls (counting_authenticator checks_disabled))
    ~server_tls:tls_disabled close_handler
    (fun client _ ->
      let* () = fetch client (request "https://example.test/d1") in
      let* () = fetch client (request "https://example.test/d2") in
      print "cert checks: %d" !checks_disabled;
      return ())

let () =
  let big_payload k =
    String.init 131_072 (fun i -> Char.chr (65 + ((i + k) mod 26)))
  in
  let large_handler (r : S.request) =
    match r.target with
    | "/big" -> return (S.response 200 (String (big_payload 0)))
    | "/order/1" ->
        let* () =
          Vrun.wait (fun k ->
              Vrun.after 0.03 k;
              ignore)
        in
        return (S.response 200 (String "one"))
    | "/order/2" ->
        let* () =
          Vrun.wait (fun k ->
              Vrun.after 0.01 k;
              ignore)
        in
        return (S.response 200 (String "two"))
    | "/order/3" ->
        let* () =
          Vrun.wait (fun k ->
              Vrun.after 0.04 k;
              ignore)
        in
        return (S.response 200 (String "three"))
    | "/order/4" ->
        let* () =
          Vrun.wait (fun k ->
              Vrun.after 0.02 k;
              ignore)
        in
        return (S.response 200 (String "four"))
    | path when String.starts_with ~prefix:"/big/" path ->
        let k = int_of_string (String.sub path 5 (String.length path - 5)) in
        return (S.response 200 (String (big_payload k)))
    | _ -> return (S.response 404 Empty)
  in
  test "large String (>15 KiB) over HTTP/1.1: GET, HEAD, and mid-body abort"
    ~protocols:[ `Http1 ] large_handler (fun client _ ->
      let* r1 =
        Client.with_response client `GET "http://example.test/big" (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               return (resp.status, b)))
      in
      (match r1 with
      | Ok (st, Ok s) ->
          print "GET /big: %d len=%d match=%b" st (String.length s)
            (s = big_payload 0)
      | _ -> print "GET /big: failed");
      let* r2 =
        Client.with_response client `HEAD "http://example.test/big" (fun resp ->
            ok
              (let cl =
                 Option.value ~default:"-"
                   (Navette_kit.Headers.get resp.headers "content-length")
               in
               let* b = Client.Body.to_string resp.body in
               return (resp.status, cl, b)))
      in
      (match r2 with
      | Ok (st, cl, Ok s) ->
          print "HEAD /big: %d content-length=%s body_len=%d" st cl
            (String.length s)
      | _ -> print "HEAD /big: failed");
      let* r3 = Req.send client (request "http://example.test/big") in
      let* () =
        match r3 with
        | Ok resp ->
            let* first = Client.Body.next resp.body in
            print "abort /big: got_first=%b"
              (match first with Ok (Some s) -> s <> "" | _ -> false);
            Client.Body.abort resp.body;
            return ()
        | Error e ->
            print "abort /big error: %s" (C.error_to_string e);
            return ()
      in
      return ());

  test
    "HTTP/2: 4x128 KiB concurrent String responses and out-of-order \
     active-list completion"
    ~protocols:[ `Http2_cleartext ] large_handler (fun client _ ->
      let results = Array.make 4 "" in
      let ps =
        List.init 4 (fun k ->
            let* r =
              Client.with_response client `GET
                (Printf.sprintf "http://example.test/big/%d" k) (fun resp ->
                  ok
                    (let* b = Client.Body.to_string resp.body in
                     return b))
            in
            results.(k) <-
              (match r with
              | Ok (Ok s) ->
                  Printf.sprintf "big/%d: len=%d match=%b" k (String.length s)
                    (s = big_payload k)
              | Ok (Error e) | Error e ->
                  Printf.sprintf "big/%d: %s" k (C.error_to_string e));
            return ())
      in
      let* () =
        List.fold_left
          (fun acc p ->
            let* () = acc in
            p)
          (return ()) ps
      in
      Array.iter (print "%s") results;
      (* 4 concurrent streams finishing in order 2 (middle), 4 (tail), 1 (head), 3 *)
      let order = ref [] in
      let ps2 =
        List.init 4 (fun i ->
            let* r =
              Client.with_response client `GET
                (Printf.sprintf "http://example.test/order/%d" (i + 1))
                (fun resp -> ok (Client.Body.to_string resp.body))
            in
            (match r with
            | Ok (Ok s) -> order := s :: !order
            | _ -> order := "err" :: !order);
            return ())
      in
      let* () =
        List.fold_left
          (fun acc p ->
            let* () = acc in
            p)
          (return ()) ps2
      in
      print "completion order: %s" (String.concat ", " (List.rev !order));
      return ());

  (* HTTP/1.1 chunked request trailers via raw Vrun pipe. *)
  print "== HTTP/1.1 chunked request trailers";
  Vrun.reset ();
  let trailer_handler (r : S.request) =
    let* b = S.Body.to_string r.body in
    let tr = S.Body.trailers r.body in
    let tr_s = String.concat ", " (List.map (fun (k, v) -> k ^ "=" ^ v) tr) in
    match b with
    | Ok s -> return (S.response 200 (String (s ^ "|" ^ tr_s)))
    | Error e ->
        return (S.response 400 (String (Httpd.Server.error_to_string e)))
  in
  let server_tr = S.create () trailer_handler in
  let up : Vrun.pipe = { data = Buffer.create 64; eof = false; gone = false }
  and down : Vrun.pipe =
    { data = Buffer.create 64; eof = false; gone = false }
  in
  let placeholder = Server.raw ignore in
  let sock : Vrun.socket =
    { server = placeholder; closed = false; link = Some (up, down) }
  in
  Buffer.add_string up.data
    "POST /tr HTTP/1.1\r\n\
     Host: example.test\r\n\
     Transfer-Encoding: chunked\r\n\
     Connection: close\r\n\
     \r\n\
     5\r\n\
     hello\r\n\
     0\r\n\
     X-Checksum: abc123\r\n\
     X-End: yes\r\n\
     \r\n";
  up.eof <- true;
  Vrun.run (fun () -> S.serve server_tr sock);
  Vrun.settle ();
  let resp = Buffer.contents down.data in
  let body_part =
    match String.split_on_char '\n' resp with l -> List.hd (List.rev l)
  in
  print "chunked trailers response body: %S (conns=%d)" body_part
    (S.connections server_tr);

  (* S.Body.to_string ~max exact boundaries over HTTP/1.1 and HTTP/2. *)
  let max_handler (r : S.request) =
    let max =
      int_of_string (String.sub r.target 1 (String.length r.target - 1))
    in
    let* b = S.Body.to_string ~max r.body in
    match b with
    | Ok s -> return (S.response 200 (String ("ok:" ^ s)))
    | Error (`Too_large _) -> return (S.response 413 (String "too_large"))
    | Error ((`Timeout | `Closed _) as e) ->
        return
          (S.response 400 (String ("ended:" ^ Httpd.Server.error_to_string e)))
  in
  let run_max_checks client =
    let one max payload =
      fetch
        ~label:(Printf.sprintf "max=%d len=%d: " max (String.length payload))
        client
        (request ~meth:`POST
           ~body:(if payload = "" then Client.Empty else String payload)
           (Printf.sprintf "http://example.test/%d" max))
    in
    let* () = one 0 "" in
    let* () = one 0 "x" in
    let* () = one 5 "12345" in
    one 4 "12345"
  in
  test "S.Body.to_string ~max exact boundaries (HTTP/1.1)" ~protocols:[ `Http1 ]
    max_handler (fun client _ -> run_max_checks client);
  test "S.Body.to_string ~max exact boundaries (HTTP/2)"
    ~protocols:[ `Http2_cleartext ] max_handler (fun client _ ->
      run_max_checks client);

  (* HTTP/1.1 response trailers: String, Empty, sized Stream, HEAD, and HTTP/1.0 *)
  let h1_trailer_called = ref 0 in
  let h1_trailer_handler (r : S.request) =
    let tr () =
      incr h1_trailer_called;
      return [ ("grpc-status", "0"); ("x-tag", r.target) ]
    in
    match r.target with
    | "/string" -> return (S.response ~trailers:tr 200 (String "hello"))
    | "/empty" -> return (S.response ~trailers:tr 200 Empty)
    | "/sized-stream" ->
        let chunks = ref [ "ab"; "cd" ] in
        let next () =
          match !chunks with
          | [] -> return None
          | x :: rest ->
              chunks := rest;
              return (Some x)
        in
        return (S.response ~trailers:tr 200 (S.stream ~length:4L next))
    | _ -> return (S.response 404 Empty)
  in
  test "HTTP/1.1 response trailers (String, Empty, sized Stream, HEAD)"
    ~protocols:[ `Http1 ] h1_trailer_handler (fun client _ ->
      h1_trailer_called := 0;
      let* () =
        fetch ~label:"string: " client (request "http://example.test/string")
      in
      let* () =
        fetch ~label:"empty: " client (request "http://example.test/empty")
      in
      let* () =
        fetch ~label:"sized: " client
          (request "http://example.test/sized-stream")
      in
      let* () =
        fetch ~label:"head: " client
          (request ~meth:`HEAD "http://example.test/string")
      in
      print "trailers_called=%d" !h1_trailer_called;
      return ());

  print "== HTTP/1.0 response trailers are dropped";
  Vrun.reset ();
  let h10_called = ref false in
  let server_h10 =
    S.create () (fun _ ->
        return
          (S.response
             ~trailers:(fun () ->
               h10_called := true;
               return [ ("x-tr", "no") ])
             200 (String "plain10")))
  in
  let up10 : Vrun.pipe = { data = Buffer.create 64; eof = true; gone = false }
  and down10 : Vrun.pipe =
    { data = Buffer.create 64; eof = false; gone = false }
  in
  Buffer.add_string up10.data "GET / HTTP/1.0\r\n\r\n";
  let sock10 : Vrun.socket =
    { server = Server.raw ignore; closed = false; link = Some (up10, down10) }
  in
  Vrun.run (fun () -> S.serve server_h10 sock10);
  Vrun.settle ();
  let raw10 = Buffer.contents down10.data in
  print "h10 called=%b has_chunked=%b ends_plain10=%b" !h10_called
    (String.length raw10 >= 7
    &&
    let lc = String.lowercase_ascii raw10 in
    let rec find i =
      if i + 7 > String.length lc then false
      else if String.sub lc i 7 = "chunked" then true
      else find (i + 1)
    in
    find 0)
    (String.length raw10 >= 7
    && String.sub raw10 (String.length raw10 - 7) 7 = "plain10");

  (* Response compression: S.compress / S.compress_response *)
  print "== S.compress option validation";
  (match
     (S.compress ~level:0 (fun _ -> return (S.response 200 Empty)) : S.handler)
   with
  | _ -> print "level=0: accepted"
  | exception Invalid_argument _ -> print "level=0: rejected");
  (match
     (S.compress ~level:10 (fun _ -> return (S.response 200 Empty)) : S.handler)
   with
  | _ -> print "level=10: accepted"
  | exception Invalid_argument _ -> print "level=10: rejected");
  (match
     (S.compress ~min_size:(-1) (fun _ -> return (S.response 200 Empty))
       : S.handler)
   with
  | _ -> print "min_size=-1: accepted"
  | exception Invalid_argument _ -> print "min_size=-1: rejected");

  let big_text =
    String.concat "" (List.init 64 (fun i -> Printf.sprintf "hello-%02d!" i))
  in
  let comp_handler =
    S.compress (fun r ->
        match r.target with
        | "/str" ->
            return
              (S.response
                 ~headers:[ ("etag", "\"abc\""); ("vary", "Origin") ]
                 200 (String big_text))
        | "/ranges" ->
            return
              (S.response
                 ~headers:[ ("accept-ranges", "bytes") ]
                 200 (String big_text))
        | "/304" ->
            return (S.response ~headers:[ ("etag", "W/\"a\"") ] 304 Empty)
        | "/304-notransform" ->
            return
              (S.response
                 ~headers:[ ("cache-control", "no-transform") ]
                 304 Empty)
        | "/vary-star" ->
            return (S.response ~headers:[ ("vary", "*") ] 200 (String big_text))
        | "/stream" ->
            let n = ref 0 in
            let next () =
              incr n;
              if !n <= 4 then return (Some (String.make 200 'a'))
              else return None
            in
            return (S.response 200 (S.stream next))
        | "/small" -> return (S.response 200 (String "short"))
        | "/empty" -> return (S.response 200 Empty)
        | "/204" -> return (S.response 204 Empty)
        | "/already" ->
            return
              (S.response
                 ~headers:[ ("content-encoding", "br") ]
                 200 (String big_text))
        | "/range" ->
            return
              (S.response
                 ~headers:[ ("content-range", "bytes 0-9/100") ]
                 206 (String big_text))
        | "/notransform" ->
            return
              (S.response
                 ~headers:[ ("cache-control", "public, no-transform") ]
                 200 (String big_text))
        | _ -> return (S.response 404 Empty))
  in
  let check_comp client proto_label =
    let get_hdr hs k =
      List.find_map
        (fun (n, v) -> if String.lowercase_ascii n = k then Some v else None)
        hs
    in
    let inspect label ?(decompress = false) ?(headers = []) path =
      let* res =
        Client.send client ~decompress ~headers `GET
          ("http://example.test" ^ path)
      in
      match res with
      | Error e ->
          print "%s %s: error %s" proto_label label (kind e);
          return ()
      | Ok resp -> (
          let* body = Client.Body.to_string resp.body in
          let ce =
            Option.value (get_hdr resp.headers "content-encoding") ~default:"-"
          in
          let vary = Option.value (get_hdr resp.headers "vary") ~default:"-" in
          let etag = Option.value (get_hdr resp.headers "etag") ~default:"-" in
          match body with
          | Ok s ->
              if ce = "gzip" || ce = "deflate" then
                print "%s %s: %d ce=%s vary=%S etag=%s compressed=%b"
                  proto_label label resp.status ce vary etag
                  (String.length s > 0
                  && String.length s < String.length big_text)
              else
                print "%s %s: %d ce=%s vary=%S etag=%s len=%d matches=%b"
                  proto_label label resp.status ce vary etag (String.length s)
                  (s = big_text
                  || s = String.make 800 'a'
                  || s = "short" || s = "");
              return ()
          | Error e ->
              print "%s %s: body error %s" proto_label label (kind e);
              return ())
    in
    let* () = inspect "gzip-decompressed" ~decompress:true "/str" in
    let* () =
      inspect "gzip-raw" ~headers:[ ("Accept-Encoding", "gzip") ] "/str"
    in
    let* () =
      inspect "deflate-pref"
        ~headers:[ ("Accept-Encoding", "deflate;q=0.9, gzip;q=0.5") ]
        "/str"
    in
    let* () =
      inspect "gzip-zero-star"
        ~headers:[ ("Accept-Encoding", "gzip;q=0, *") ]
        "/str"
    in
    let* () =
      inspect "star-picks-gzip" ~headers:[ ("Accept-Encoding", "*") ] "/str"
    in
    let* () =
      inspect "identity-first"
        ~headers:[ ("Accept-Encoding", "identity, gzip;q=0.5") ]
        "/str"
    in
    let* () =
      inspect "identity-equal"
        ~headers:[ ("Accept-Encoding", "identity, gzip") ]
        "/str"
    in
    let* () = inspect "no-ae" "/str" in
    let* () =
      inspect "identity-only"
        ~headers:[ ("Accept-Encoding", "identity") ]
        "/str"
    in
    let* () =
      inspect "vary-star" ~headers:[ ("Accept-Encoding", "gzip") ] "/vary-star"
    in
    let* () = inspect "stream-gzip" ~decompress:true "/stream" in
    let* () =
      inspect "small" ~headers:[ ("Accept-Encoding", "gzip") ] "/small"
    in
    let* () =
      inspect "empty" ~headers:[ ("Accept-Encoding", "gzip") ] "/empty"
    in
    let* () = inspect "204" ~headers:[ ("Accept-Encoding", "gzip") ] "/204" in
    let* () =
      inspect "already-encoded"
        ~headers:[ ("Accept-Encoding", "gzip") ]
        "/already"
    in
    let* () =
      inspect "content-range" ~headers:[ ("Accept-Encoding", "gzip") ] "/range"
    in
    let* () =
      inspect "no-transform"
        ~headers:[ ("Accept-Encoding", "gzip") ]
        "/notransform"
    in
    let* () = inspect "304" ~headers:[ ("Accept-Encoding", "gzip") ] "/304" in
    let* () = inspect "304, no-transform" "/304-notransform" in
    let ranges headers =
      let* res =
        Client.send client ~headers `GET "http://example.test/ranges"
      in
      match res with
      | Error e ->
          print "%s ranges: error %s" proto_label (kind e);
          return ()
      | Ok resp ->
          let* _ = Client.Body.to_string resp.body in
          print "%s ranges: ce=%s accept-ranges=%s" proto_label
            (Option.value
               (get_hdr resp.headers "content-encoding")
               ~default:"-")
            (Option.value (get_hdr resp.headers "accept-ranges") ~default:"-");
          return ()
    in
    let* () = ranges [ ("Accept-Encoding", "gzip") ] in
    ranges [ ("Accept-Encoding", "identity") ]
  in
  test "response compression (HTTP/1.1)" ~protocols:[ `Http1 ] comp_handler
    (fun client _ -> check_comp client "h1");
  test "response compression (HTTP/2)" ~protocols:[ `Http2_cleartext ]
    comp_handler (fun client _ -> check_comp client "h2");

  (* 26. Body.set_limit edge cases over HTTP/1.1 and HTTP/2 *)
  let limit_handler (req : S.request) =
    match req.target with
    | "/lim10" -> (
        S.Body.set_limit req.body 10;
        let* r = S.Body.to_string req.body in
        match r with
        | Ok s ->
            return
              (S.response 200
                 (String (Printf.sprintf "ok:%d" (String.length s))))
        | Error (`Too_large _) ->
            let* again = S.Body.next req.body in
            let sticky =
              match again with Error (`Too_large _) -> true | _ -> false
            in
            return
              (S.response 413
                 (String (Printf.sprintf "too_large sticky=%b" sticky)))
        | Error (`Timeout | `Closed _) ->
            return (S.response 400 (String "ended")))
    | "/lim12-chunks" -> (
        S.Body.set_limit req.body 12;
        let* r = S.Body.to_string req.body in
        match r with
        | Ok s ->
            return
              (S.response 200
                 (String (Printf.sprintf "ok:%d" (String.length s))))
        | Error (`Too_large _) -> return (S.response 413 (String "too_large"))
        | Error (`Timeout | `Closed _) ->
            return (S.response 400 (String "ended")))
    | "/lim0" -> (
        S.Body.set_limit req.body 0;
        let* r = S.Body.to_string req.body in
        match r with
        | Ok s ->
            return
              (S.response 200
                 (String (Printf.sprintf "ok:%d" (String.length s))))
        | Error (`Too_large _) -> return (S.response 413 (String "too_large"))
        | Error (`Timeout | `Closed _) ->
            return (S.response 400 (String "ended")))
    | "/tighten" -> (
        S.Body.set_limit req.body 5;
        S.Body.set_limit req.body 100;
        let* r = S.Body.to_string req.body in
        match r with
        | Ok s ->
            return
              (S.response 200
                 (String (Printf.sprintf "ok:%d" (String.length s))))
        | Error (`Too_large _) -> return (S.response 413 (String "too_large"))
        | Error (`Timeout | `Closed _) ->
            return (S.response 400 (String "ended")))
    | "/after-read" -> (
        let* first = S.Body.next req.body in
        match first with
        | Ok (Some s) ->
            S.Body.set_limit req.body 4;
            let* second = S.Body.next req.body in
            return
              (S.response 200
                 (String
                    (Printf.sprintf "first=%d second_too_large=%b"
                       (String.length s)
                       (match second with
                       | Error (`Too_large _) -> true
                       | _ -> false))))
        | _ -> return (S.response 500 (String "unexpected")))
    | "/neg" ->
        let rejected =
          try
            S.Body.set_limit req.body (-1);
            false
          with Invalid_argument _ -> true
        in
        return
          (S.response 200 (String (Printf.sprintf "neg_rejected=%b" rejected)))
    | _ -> return (S.response 404 (String "not found"))
  in
  let check_limits client tag =
    let post label path body =
      let* r =
        Client.with_response client ~body `POST ("http://srv.test" ^ path)
          (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               return (resp.status, Result.value b ~default:"ERR")))
      in
      match r with
      | Ok (st, b) ->
          print "  %s %s: %d %s" tag label st b;
          return ()
      | Error e ->
          print "  %s %s: ERR %s" tag label (C.error_to_string e);
          return ()
    in
    let stream_chunks chunks =
      let rem = ref chunks in
      Client.Stream
        {
          length = None;
          next =
            (fun () ->
              match !rem with
              | [] -> return None
              | x :: xs ->
                  rem := xs;
                  return (Some x));
          release = ignore;
        }
    in
    let* () = post "exact10" "/lim10" (Client.String "0123456789") in
    let* () = post "over11" "/lim10" (Client.String "0123456789x") in
    let* () =
      post "chunks15>12" "/lim12-chunks"
        (stream_chunks [ "aaaaa"; "bbbbb"; "ccccc" ])
    in
    let* () =
      post "chunks12=12" "/lim12-chunks"
        (stream_chunks [ "aaaa"; "bbbb"; "cccc" ])
    in
    let* () = post "zero-empty" "/lim0" Client.Empty in
    let* () = post "zero-1byte" "/lim0" (Client.String "a") in
    let* () = post "tighten-6>5" "/tighten" (Client.String "123456") in
    let* () =
      post "after-read" "/after-read" (stream_chunks [ "123456"; "789" ])
    in
    post "neg" "/neg" Client.Empty
  in
  test "Body.set_limit (HTTP/1.1)" ~protocols:[ `Http1 ] limit_handler
    (fun client _ -> check_limits client "h1");
  test "Body.set_limit (HTTP/2)" ~protocols:[ `Http2_cleartext ] limit_handler
    (fun client _ -> check_limits client "h2")

let () =
  let handler (r : S.request) =
    let* r =
      Vrun.catch
        (fun () ->
          let* n =
            S.Body.fold r.body ~init:0 (fun n s ->
                if String.contains s '!' then Vrun.fail (Failure "refused")
                else return (n + String.length s))
          in
          return (Result.map string_of_int n))
        (fun e -> return (Ok (Printexc.to_string e)))
    in
    match r with
    | Ok s -> return (S.response 200 (String s))
    | Error _ -> return (S.response 400 Empty)
  in
  List.iter
    (fun p ->
      test
        ("Body.fold on the server, " ^ protocol p)
        ~protocols:
          [ (match p with `Http1 -> `Http1 | `Http2 -> `Http2_cleartext) ]
        handler
        (fun client _ ->
          let post body =
            let* r =
              Client.request client ~body:(String body) `POST
                "http://example.test/"
            in
            (match r with
            | Ok r -> print "%d %s" r.status r.body
            | Error e -> print "%s" (kind e));
            return ()
          in
          let* () = post (String.make 100_000 'x') in
          post "no!"))
    [ `Http1; `Http2 ]

(* Handlers and middleware without a server. *)
let () =
  print "== requests made by the program";
  Vrun.reset ();
  let show = function
    | Ok s -> Printf.sprintf "%S" s
    | Error e -> Httpd.Server.error_to_string e
  in
  let user : string Httpd.Server.Context.key = Httpd.Server.Context.key () in
  let count : int Httpd.Server.Context.key = Httpd.Server.Context.key () in
  let handler (r : S.request) =
    let* b = S.Body.to_string ~max:10 r.body in
    return
      (S.response 200
         (String
            (Printf.sprintf "%s %s, %s, user %s, count %s, peer %b"
               (Navette_kit.Method.to_string r.meth)
               r.target (show b)
               (Option.value
                  (Httpd.Server.Context.find user r.context)
                  ~default:"none")
               (match Httpd.Server.Context.find count r.context with
               | Some n -> string_of_int n
               | None -> "none")
               (r.peer <> None))))
  in
  Vrun.run (fun () ->
      let call r =
        let* (resp : S.response) = handler r in
        (match resp.body with
        | String s -> print "%d %s" resp.status s
        | _ -> print "another body");
        return ()
      in
      let* () = call (S.request `GET "/a") in
      let context =
        let open Httpd.Server.Context in
        empty |> add user "old" |> add count 3 |> add user "alice"
      in
      let* () =
        call
          (S.request ~body:(S.Body.of_string "hello") ~context
             ~peer:(Unix.ADDR_UNIX "") `POST "/b")
      in
      let* () =
        call (S.request ~body:(S.Body.of_string "more than ten") `POST "/c")
      in
      let pieces ?(last = Ok None) l =
        let left = ref l in
        S.Body.of_stream
          ~abort:(fun () -> print "  abort called")
          ~trailers:(fun () -> [ ("x-sum", "1") ])
          (fun () ->
            match !left with
            | [] -> return last
            | s :: rest ->
                left := rest;
                return (Ok (Some s)))
      in
      let trailers b = List.length (S.Body.trailers b) in
      let b = pieces [ "ab"; ""; "cd" ] in
      let before = trailers b in
      let* s = S.Body.next_slice b in
      (match s with
      | Ok (Some { buf; off; len }) ->
          print "a slice: %s" (Bigstringaf.substring buf ~off ~len)
      | _ -> print "no slice");
      let* rest = S.Body.to_string b in
      print "the rest: %s, trailers: %d then %d" (show rest) before (trailers b);
      S.Body.abort b;
      let* again = S.Body.to_string b in
      print "after the end: %s" (show again);
      let b = pieces [ "ab"; "cd" ] in
      S.Body.set_limit b 3;
      let* r = S.Body.fold b ~init:"" (fun acc s -> return (acc ^ s)) in
      print "past the limit: %s" (show r);
      let b = pieces [ "ab"; "cd" ] in
      let* _ = S.Body.next b in
      S.Body.abort b;
      S.Body.abort b;
      let* r = S.Body.to_string b in
      print "aborted: %s, trailers: %d" (show r) (trailers b);
      let b = pieces ~last:(Error (`Closed "gone")) [ "ab" ] in
      let* r = S.Body.to_string b in
      print "failed: %s" (show r);
      S.Body.abort S.Body.empty;
      let* r = S.Body.to_string S.Body.empty in
      print "empty: %s" (show r);
      return ())

let echo_body (r : S.request) =
  let* b = S.Body.to_string r.body in
  match b with
  | Ok s -> return (S.response 200 (String s))
  | Error e -> return (S.response 400 (String (Httpd.Server.error_to_string e)))

(* A middleware that replaces the request's body. *)
let () =
  let upper handler (r : S.request) =
    let body =
      S.Body.of_stream
        ~abort:(fun () -> S.Body.abort r.body)
        ~trailers:(fun () -> S.Body.trailers r.body)
        (fun () ->
          let* piece = S.Body.next r.body in
          return (Result.map (Option.map String.uppercase_ascii) piece))
    in
    handler { r with S.body }
  in
  List.iter
    (fun p ->
      test
        ("a request's body replaced, " ^ protocol p)
        ~protocols:
          [ (match p with `Http1 -> `Http1 | `Http2 -> `Http2_cleartext) ]
        (upper (fun r ->
             if r.target = "/abort" then (
               S.Body.abort r.body;
               return (S.response 200 Empty))
             else echo_body r))
        (fun client _ ->
          let* () =
            fetch client
              (request ~meth:`POST ~body:(String "hello") "http://example.test/")
          in
          fetch client
            (request ~meth:`POST ~body:(String "hello")
               "http://example.test/abort")))
    [ `Http1; `Http2 ]

(* What [on_error] gets, and what the default one writes. *)
let () =
  let failing (r : S.request) =
    match r.target with
    | "/stream?secret=1" ->
        return (S.response 200 (S.stream (fun () -> failwith "stream")))
    | "/release" ->
        return
          (S.response 200
             (S.stream
                ~release:(fun () -> failwith "release")
                (fun () -> return None)))
    | _ -> failwith "handler"
  in
  let run on_error =
    Vrun.reset ();
    let client = Client.create ~tls:C.No_tls ~config:C.default_config () in
    serve (S.create ?on_error () failing);
    Vrun.run (fun () ->
        let* () = fetch client (request "http://example.test/a?token=1") in
        let* () =
          fetch client (request "http://example.test/stream?secret=1")
        in
        fetch client (request "http://example.test/release"));
    Client.close client;
    Vrun.settle ()
  in
  Printexc.record_backtrace true;
  print "== on_error";
  run
    (Some
       (fun req e bt ->
         print "  %s: %s, a backtrace: %b"
           (match req with Some r -> r.S.target | None -> "no request")
           (Printexc.to_string e)
           (Printexc.raw_backtrace_length bt > 0)));
  Printexc.record_backtrace false;
  print "== on_error by default";
  let saved = Unix.dup Unix.stderr in
  flush stderr;
  Unix.dup2 Unix.stdout Unix.stderr;
  Fun.protect
    ~finally:(fun () ->
      flush stderr;
      Unix.dup2 saved Unix.stderr;
      Unix.close saved)
    (fun () -> run None)

(* Streams that are pushed, and the timers of a request. *)
let () =
  let sleep = S.Io.sleep in
  let result = function
    | Ok () -> "ok"
    | Error e -> Httpd.Server.error_to_string e
  in
  let push req ?(release = ignore) f =
    return (S.response 200 (S.push_stream req ~release f))
  in
  let left = ref ignore in
  let handler (r : S.request) =
    match r.target with
    | "/three" ->
        push r (fun write ->
            let* a = write "one, " in
            let* () = sleep r 1. in
            let* b = write "" in
            let* c = write "two, " in
            print "  written: %s, %s, %s" (result a) (result b) (result c);
            let* _ = write "three" in
            return ())
    | "/none" -> push r (fun _ -> return ())
    | "/fails" ->
        push r (fun write ->
            let* _ = write "some" in
            failwith "push")
    | "/two-writers" ->
        push r (fun write ->
            let task s =
              Vrun.wait (fun k ->
                  Vrun.spawn () (fun () ->
                      let* _ = write s in
                      k ();
                      return ());
                  ignore)
            in
            let* () = task "a" in
            task "b")
    | "/leave" ->
        let wake = ref ignore in
        push r
          ~release:(fun () ->
            print "  released";
            !wake ())
          (fun write ->
            let* a = write "first" in
            (* An event that does not come before the client leaves. *)
            let* () =
              Vrun.wait (fun k ->
                  wake := k;
                  ignore)
            in
            let* b = write "second" in
            print "  first: %s, second: %s" (result a) (result b);
            !left ();
            return ())
    | "/slow" -> (
        let* r =
          S.Io.with_timeout r 1. (fun () ->
              let* () = sleep r 5. in
              return "slept")
        in
        match r with
        | `Ok s -> return (S.response 200 (String s))
        | `Timeout -> return (S.response 503 (String "timeout")))
    | "/quick" -> (
        let* r = S.Io.with_timeout r infinity (fun () -> return "quick") in
        match r with
        | `Ok s -> return (S.response 200 (String s))
        | `Timeout -> return (S.response 503 (String "timeout")))
    | _ -> return (S.response 404 Empty)
  in
  List.iter
    (fun (name, protocols) ->
      test ("push_stream, " ^ name) ~protocols handler (fun client _ ->
          let get ?meth ?headers path =
            fetch client (request ?meth ?headers ("http://example.test" ^ path))
          in
          let* () = get "/three" in
          let* () = get "/none" in
          let* () = get "/fails" in
          let* () = get "/two-writers" in
          let* () = get "/slow" in
          let* () = get "/quick" in
          (* [f] is not called, but [release] is. *)
          let* () = get ~meth:`HEAD "/leave" in
          let* r = Client.send client `GET "http://example.test/leave" in
          match r with
          | Error e ->
              print "%s" (kind e);
              return ()
          | Ok resp ->
              let* _ = Client.Body.next resp.body in
              Vrun.wait (fun k ->
                  left := k;
                  Client.Body.abort resp.body;
                  ignore)))
    [ ("HTTP/1.1", [ `Http1 ]); ("HTTP/2", [ `Http2_cleartext ]) ];
  test "push_stream, compressed" (S.compress handler) (fun client _ ->
      let* r =
        Client.request client ~decompress:true `GET "http://example.test/three"
      in
      (match r with
      | Ok r -> print "%s" r.body
      | Error e -> print "%s" (kind e));
      return ());
  print "== a request without a server";
  Vrun.reset ();
  let refused f =
    match f () with
    | _ -> print "not refused"
    | exception Invalid_argument m -> print "%s" m
  in
  let r = S.request `GET "/slow" in
  refused (fun () -> ignore (sleep r 1. : unit Vrun.io));
  refused (fun () -> ignore (S.push_stream r (fun _ -> return ()) : S.body));
  let server = S.create () handler in
  Vrun.run (fun () ->
      let* resp = handler (S.request ~server `GET "/slow") in
      print "with one: %d" resp.status;
      return ())

(* The client's certificate. *)
let () =
  let subject = function
    | None -> "none"
    | Some c ->
        Fmt.str "%a" X509.Distinguished_name.pp (X509.Certificate.subject c)
  in
  let handler (r : S.request) =
    return (S.response 200 (String (subject r.client_certificate)))
  in
  let certificate =
    { C.chain = [ Certs.client_cert ]; key = Certs.client_key }
  in
  List.iter
    (fun (name, server_tls, certificate) ->
      print "== a client's certificate: %s" name;
      Vrun.reset ();
      let client =
        Client.create ~tls:(C.Ocaml_tls authenticator) ?certificate
          ~config:C.default_config ()
      in
      serve (S.create ~tls:server_tls () handler);
      Vrun.run (fun () ->
          let* () = fetch client (request "https://example.test/") in
          fetch client (request "https://example.test/"));
      Client.close client;
      Vrun.settle ())
    [
      ("HTTP/1.1", Certs.asking [ "http/1.1" ], Some certificate);
      ("HTTP/2", Certs.asking [ "h2" ], Some certificate);
      ("not asked", server_tls [ "h2" ], None);
    ]

(* [wire], sent by a client that then does [after]; what it gets. *)
let raw_exchange ?peer ?(after = fun (up : Vrun.pipe) -> up.eof <- true) server
    wire =
  let pipe () : Vrun.pipe =
    { data = Buffer.create 256; eof = false; gone = false }
  in
  let up = pipe () and down = pipe () in
  Buffer.add_string up.data wire;
  Vrun.after 1. (fun () -> after up);
  let sock : Vrun.socket =
    { server = Server.raw ignore; closed = false; link = Some (up, down) }
  in
  let* () = S.serve ?peer server sock in
  return (Buffer.contents down.data)

let first_line s =
  match String.index_opt s '\r' with Some i -> String.sub s 0 i | None -> s

(* Handlers that wait, while the client leaves. *)
let () =
  let event = function
    | `Stopped_sending -> "stopped sending"
    | `Gone `Timeout -> "gone: timeout"
    | `Gone (`Closed _) -> "gone"
    | `Gone (`Too_large _) -> "gone: too large"
  in
  let handler (r : S.request) =
    let seen e = print "  %s: %s" r.target (event e) in
    match r.target with
    | "/poll" ->
        (* Until the client leaves. *)
        let* () =
          Vrun.wait (fun k ->
              let stop = ref ignore and told = ref false in
              stop :=
                S.watch_client r (fun e ->
                    if not !told then (
                      told := true;
                      seen e;
                      k ()));
              !stop)
        in
        return (S.response 200 Empty)
    | "/late" ->
        let* () = S.Io.sleep r 3. in
        let (_ : unit -> unit) = S.watch_client r seen in
        print "  /late: watching";
        return (S.response 200 (String "late"))
    | "/two" ->
        let (_ : unit -> unit) = S.watch_client r seen in
        let stop = S.watch_client r (fun _ -> print "  not stopped") in
        let (_ : unit -> unit) = S.watch_client r (fun _ -> failwith "watch") in
        let (_ : unit -> unit) = S.watch_client r seen in
        stop ();
        let* () = S.Io.sleep r 3. in
        return (S.response 200 (String "answered"))
    | "/upload" ->
        let* _ = S.Body.to_string r.body in
        let (_ : unit -> unit) = S.watch_client r seen in
        let* () = S.Io.sleep r 3. in
        return (S.response 200 Empty)
    | "/quick" ->
        let (_ : unit -> unit) = S.watch_client r seen in
        return (S.response 200 (String "quick"))
    | "/stream" ->
        let (_ : unit -> unit) = S.watch_client r seen in
        return
          (S.response 200
             (S.stream (fun () ->
                  let* () = S.Io.sleep r 0.6 in
                  return (Some "x"))))
    | _ -> return (S.response 404 Empty)
  in
  let on_error req e _ =
    print "  on_error: %s %s"
      (match req with Some r -> r.S.target | None -> "no request")
      (Printexc.to_string e)
  in
  List.iter
    (fun (name, scheme, tls, server_tls, protocols) ->
      print "== watch_client, %s" name;
      Vrun.reset ();
      let client =
        Client.create ~tls ~config:{ C.default_config with protocols } ()
      in
      let server = S.create ?tls:server_tls ~on_error () handler in
      serve server;
      let leave ?meth ?body path =
        let* r =
          Req.send client ~attempt_timeout:1.
            (request ?meth ?body (scheme ^ "://example.test" ^ path))
        in
        (match r with
        | Ok r -> print "%s: %d" path r.status
        | Error e -> print "%s: %s" path (kind e));
        Vrun.wait (fun k ->
            Vrun.after 5. k;
            ignore)
      in
      Vrun.run (fun () ->
          let* () = leave "/poll" in
          let* () = leave "/late" in
          let* () = leave "/two" in
          let* () = leave ~meth:`POST ~body:(Client.String "hello") "/upload" in
          let* () = leave "/quick" in
          let* r =
            Client.send client `GET (scheme ^ "://example.test/stream")
          in
          (match r with
          | Ok r -> Client.Body.abort r.body
          | Error e -> print "%s" (kind e));
          Vrun.wait (fun k ->
              Vrun.after 5. k;
              ignore));
      (* The server closes. *)
      Vrun.run (fun () ->
          Vrun.after 0.5 (fun () -> S.close server);
          leave "/poll");
      Client.close client;
      Vrun.settle ();
      print "server connections: %d" (S.connections server))
    [
      ("HTTP/1.1", "http", C.No_tls, None, [ `Http1 ]);
      ("HTTP/2", "http", C.No_tls, None, [ `Http2_cleartext ]);
      ( "HTTP/1.1 over TLS",
        "https",
        C.Ocaml_tls authenticator,
        Some (server_tls [ "http/1.1" ]),
        [ `Http1 ] );
    ];
  print "== watch_client, a client that only ends its side";
  Vrun.reset ();
  let server = S.create ~on_error () handler in
  Vrun.run (fun () ->
      let* got =
        raw_exchange server "GET /two HTTP/1.1\r\nHost: example.test\r\n\r\n"
      in
      print "%s, answered: %b" (first_line got)
        (String.ends_with ~suffix:"answered" got);
      return ());
  print "== watch_client, a request that comes from no client";
  let stop = S.watch_client (S.request `GET "/") (fun _ -> print "called") in
  stop ()

(* The version of HTTP. *)
let () =
  let show (r : S.request) =
    let major, minor = r.version in
    Printf.sprintf "HTTP/%d.%d" major minor
  in
  let handler r = return (S.response 200 (String (show r))) in
  test "the request's version" ~protocols:[ `Http2_cleartext ] handler
    (fun client server ->
      let* () = fetch client (request "http://example.test/") in
      let raw version =
        let* got =
          raw_exchange server
            ("GET / HTTP/" ^ version ^ "\r\nHost: example.test\r\n\r\n")
        in
        let n = String.length got in
        print "%s: %s" version (String.sub got (n - 8) 8);
        return ()
      in
      let* () = raw "1.0" in
      let* () = raw "1.1" in
      print "made: %s, %s, %s"
        (show (S.request `GET "/"))
        (show (S.request ~protocol:`Http2 `GET "/"))
        (show (S.request ~version:(1, 0) `GET "/"));
      return ())

(* What the server turns away itself. *)
let () =
  print "== on_refused";
  let on_refused peer (refusal : Httpd.Server.refusal) =
    let peer =
      match peer with
      | Some (Unix.ADDR_UNIX p) -> p
      | Some (Unix.ADDR_INET _) -> "inet"
      | None -> "no address"
    in
    match refusal with
    | Refused_request { status; meth; target } ->
        let show = Option.fold ~none:"none" ~some:String.escaped in
        print "  %s: %d, method %s, target %s" peer status (show meth)
          (show target)
    | Refused_connection why -> print "  %s: %s" peer why
    | Slow_client _ -> print "  %s: too slow" peer
  in
  let handler (r : S.request) =
    print "  handler: %s" r.target;
    let* b = S.Body.to_string r.body in
    print "  body: %s" (if Result.is_ok b then "read" else "failed");
    return (S.response 200 Empty)
  in
  Vrun.reset ();
  let server = S.create ~on_refused () handler in
  let send name wire =
    print "%s" name;
    let* got = raw_exchange ~peer:(Unix.ADDR_UNIX "a") server wire in
    (* Over HTTP/2, what it gets is in frames. *)
    if got = "" || got.[0] = 'H' then print "  %S" (first_line got);
    return ()
  in
  let host = "Host: example.test\r\n" in
  Vrun.run (fun () ->
      let* () = send "no host" "GET /a HTTP/1.1\r\n\r\n" in
      let* () =
        send "two hosts" ("GET /a HTTP/1.1\r\n" ^ host ^ host ^ "\r\n")
      in
      let* () =
        send "a NUL" ("GET /a HTTP/1.1\r\n" ^ host ^ "X: a\000b\r\n\r\n")
      in
      let* () = send "not HTTP" "hello\r\n\r\n" in
      let* () = send "HTTP/3.0" ("GET /a HTTP/3.0\r\n" ^ host ^ "\r\n") in
      let* () =
        send "a bad length"
          ("POST /a HTTP/1.1\r\n" ^ host ^ "Content-Length: x\r\n\r\n")
      in
      let* () =
        send "an unknown expectation"
          ("POST /a HTTP/1.1\r\n" ^ host
         ^ "Expect: x\r\nContent-Length: 1\r\n\r\n")
      in
      let* () =
        send "a bad chunk, for the handler"
          ("POST /a HTTP/1.1\r\n" ^ host
         ^ "Transfer-Encoding: chunked\r\n\r\nzz\r\n")
      in
      let* () = send "headers too large" (String.make 1_100_000 'a') in
      let* () = send "a client that leaves" "GET /a HT" in
      let* () = send "a client that says nothing" "" in
      let h2 frames =
        "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n\x00\x00\x00\x04\x00\x00\x00\x00\x00"
        ^ frames
      in
      (* GET / with [:scheme], without a host, then with a bad one. *)
      let authority = "\x41\x03a b" in
      let block = "\x82\x84\x86" ^ authority in
      let* () =
        send "HTTP/2, a bad host"
          (h2
             ("\x00\x00"
             ^ String.make 1 (Char.chr (String.length block))
             ^ "\x01\x05\x00\x00\x00\x01" ^ block))
      in
      let* () =
        send "HTTP/2, no method"
          (h2 "\x00\x00\x02\x01\x05\x00\x00\x00\x01\x84\x86")
      in
      send "HTTP/2, too many pings"
        (h2
           (String.concat ""
              (List.init 150 (fun _ ->
                   "\x00\x00\x08\x06\x00\x00\x00\x00\x0012345678")))));
  let server = S.create ~tls:(server_tls [ "h2" ]) ~on_refused () handler in
  Vrun.run (fun () ->
      print "TLS, a bad record";
      let* _ = raw_exchange server "\x99\x03\x03\x00\x05hello" in
      print "TLS, a client that says nothing";
      let* _ = raw_exchange server "" in
      print "TLS, no protocol in common";
      serve server;
      let client =
        Client.create ~tls:(C.Ocaml_tls authenticator)
          ~config:{ C.default_config with protocols = [ `Http1 ] }
          ()
      in
      fetch client (request "https://example.test/"))

(* The program's own response to what the server refuses. *)
let () =
  print "== refusal_page";
  let page = ref (fun _ -> return ([], "")) in
  let server =
    S.create
      ~refusal_page:(fun r -> !page r)
      ~on_error:(fun r e _ ->
        print "  on_error, %s: %s"
          (if r = None then "no request" else "a request")
          (Printexc.to_string e))
      ()
      (fun r ->
        let* _ = S.Body.to_string r.body in
        return (S.response 200 (String "good")))
  in
  let own (r : Httpd.Server.refused_request) =
    let show = Option.value ~default:"none" in
    return
      ( [
          ("X-Own", "yes");
          ("Content-Length", "1");
          ("Connection", "keep-alive");
          ("Transfer-Encoding", "chunked");
        ],
        Printf.sprintf "own %d, peer %b, %s, %s" r.status (r.peer <> None)
          (show r.meth) (show r.target) )
  in
  let host = "Host: example.test\r\n" in
  (* The body over HTTP/2 is as it is in its frame. *)
  let own_body got =
    let is_own i = i + 4 <= String.length got && String.sub got i 4 = "own " in
    match List.find_opt is_own (List.init (String.length got) Fun.id) with
    | None -> "not the program's"
    | Some i ->
        String.sub got i (String.length got - i)
        |> String.to_seq
        |> Seq.take_while (fun c -> c >= ' ')
        |> String.of_seq
  in
  let exchange ?after wire =
    raw_exchange ?after ~peer:(Unix.ADDR_UNIX "a") server wire
  in
  let send ?(h2 = false) name wire =
    print "%s" name;
    let* got = exchange wire in
    if h2 then print "  %s" (own_body got) else print "  %S" got;
    return ()
  in
  let h2_start =
    "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n\x00\x00\x00\x04\x00\x00\x00\x00\x00"
  in
  let h2_get id block =
    "\x00\x00"
    ^ String.make 1 (Char.chr (String.length block))
    ^ "\x01\x05\x00\x00\x00"
    ^ String.make 1 (Char.chr id)
    ^ block
  in
  let bad_host = "\x82\x84\x86\x41\x03a b" in
  let requests =
    [
      ("no host", "GET /a HTTP/1.1\r\n\r\n");
      ("HEAD", "HEAD /a HTTP/1.1\r\n\r\n");
      ("not HTTP", "hello\r\n\r\n");
      ( "an unknown expectation",
        "POST /a HTTP/1.1\r\n" ^ host ^ "Expect: x\r\nContent-Length: 1\r\n\r\n"
      );
      ( "a bad chunk",
        "POST /a HTTP/1.1\r\n" ^ host
        ^ "Transfer-Encoding: chunked\r\n\r\nzz\r\n" );
      ( "after a good one",
        "GET /a HTTP/1.1\r\n" ^ host ^ "\r\nGET /b HTTP/1.1\r\n\r\n" );
      ("headers too large", "GET /a HTTP/1.1\r\nX: " ^ String.make 1_100_000 'a');
      ("HTTP/2, a bad host", h2_start ^ h2_get 1 bad_host);
      ("HTTP/2, no method", h2_start ^ h2_get 1 "\x84\x86");
    ]
  in
  let is_h2 name = String.starts_with ~prefix:"HTTP/2" name in
  let rec each f = function
    | [] -> return ()
    | x :: rest ->
        let* () = f x in
        each f rest
  in
  let sleep d = Vrun.wait (fun k -> Vrun.timer () d k) in
  let late d r =
    let* () = sleep d in
    own r
  in
  let bad = "GET /a HTTP/1.1\r\n\r\n" in
  Vrun.reset ();
  Vrun.run (fun () ->
      page := own;
      let* () =
        each (fun (name, wire) -> send ~h2:(is_h2 name) name wire) requests
      in
      (* The client closes its side after 1 s, or stays: the response is the
         same. *)
      print "late pages";
      let* () =
        each
          (fun (name, wire) ->
            page := own;
            let* at_once = exchange wire in
            page := late 2.;
            let t0 = Vrun.now () in
            let* closing = exchange wire in
            let waited = Vrun.now () -. t0 in
            let* staying =
              exchange wire ~after:(fun up ->
                  Vrun.after 9. (fun () -> up.eof <- true))
            in
            let show got = if is_h2 name then own_body got else got in
            print "  %s: the same: %b, %b; waited: %b" name
              (show closing = show at_once)
              (show staying = show at_once)
              (waited >= 2.);
            return ())
          requests
      in
      page := late 60.;
      let* () = send "too late" bad in
      let* () =
        send "too late, an expectation"
          (List.assoc "an unknown expectation" requests)
      in
      page := late 2.;
      print "the client leaves";
      let* _ =
        exchange bad ~after:(fun up ->
            up.eof <- true;
            up.gone <- true)
      in
      let* _ =
        exchange
          (h2_start ^ h2_get 1 bad_host)
          ~after:(fun up ->
            up.eof <- true;
            up.gone <- true)
      in
      (* The stream is reset while its page is made. *)
      let* got =
        exchange
          (h2_start ^ h2_get 1 bad_host
         ^ "\x00\x00\x04\x03\x00\x00\x00\x00\x01\x00\x00\x00\x08")
      in
      print "a stream reset: %s" (own_body got);
      let* got =
        exchange
          (h2_start ^ h2_get 1 bad_host ^ h2_get 3 "\x82\x84\x86\x41\x01a")
      in
      let has sub =
        let n = String.length sub in
        List.exists
          (fun i -> i + n <= String.length got && String.sub got i n = sub)
          (List.init (String.length got) Fun.id)
      in
      print "beside a good request: %s; the other: %b" (own_body got)
        (has "good");
      (page := fun _ -> return ([ ("X-A", "a\r\nb: c") ], "own"));
      let* () = send "a header that is not valid" bad in
      (page := fun _ -> failwith "oops");
      let* () = send "an exception" bad in
      (page :=
         fun _ ->
           let* () = sleep 0.5 in
           failwith "oops, later");
      let* () = send "a late exception" "hello\r\n\r\n" in
      print "connections: %d" (S.connections server);
      return ());
  List.iter
    (fun (name, wire) ->
      List.iter
        (fun (how, stop) ->
          Vrun.reset ();
          let server =
            S.create ~refusal_page:(late 2.) () (fun _ -> assert false)
          in
          Vrun.run (fun () ->
              let t0 = Vrun.now () in
              Vrun.after 0.5 (fun () -> Vrun.spawn () (fun () -> stop server));
              let* got =
                raw_exchange ~peer:(Unix.ADDR_UNIX "a") server wire
                  ~after:(fun up -> Vrun.after 9. (fun () -> up.eof <- true))
              in
              print "%s, %s: %s, after %.1f s" name how (own_body got)
                (Vrun.now () -. t0);
              return ()))
        [
          ("drained", fun server -> S.drain ~timeout:30. server);
          ( "closed",
            fun server ->
              S.close server;
              return () );
        ])
    [
      ("HTTP/1.1", bad);
      ("HTTP/1.1, not HTTP", "hello\r\n\r\n");
      ("HTTP/2", h2_start ^ h2_get 1 bad_host);
      ("HTTP/2, no method", h2_start ^ h2_get 1 "\x84\x86");
    ]

(* Pages of 200,000 bytes for refused requests, over HTTP/2, to a client whose
   window is of 65,535 bytes: it makes no more room, or a little at a time.
   A request without a host has an ordinary response; h2 itself refuses one
   without a method. *)
let () =
  print "== refused, and the client does not read, or slowly";
  let capacity = !Vrun.pipe_capacity in
  let bad_host = "\x82\x84\x86\x41\x03a b" and no_method = "\x84\x86" in
  let test name ~reads ids block =
    print "%s, %d refused" name (List.length ids);
    Vrun.reset ();
    (* Only the client's window holds the server back. *)
    Vrun.pipe_capacity := max_int;
    let t0 = Vrun.now () in
    let server =
      S.create
        ~config:{ Httpd.Server.default_config with write_timeout = 2. }
        ~refusal_page:(fun _ -> return ([], String.make 200_000 'a'))
        ~on_refused:(fun _ r ->
          match r with
          | Slow_client { during = `Response; _ } ->
              print "  too slow, after %.1f s" (Vrun.now () -. t0)
          | Refused_request { status; _ } -> print "  refused: %d" status
          | _ -> print "  another refusal")
        ()
        (fun _ -> assert false)
    in
    let frame ~typ ~flags id payload =
      Printf.sprintf "\x00\x00%c%c%c\x00\x00\x00%c%s"
        (Char.chr (String.length payload))
        (Char.chr typ) (Char.chr flags) (Char.chr id) payload
    in
    Vrun.run (fun () ->
        let* got =
          raw_exchange ~peer:(Unix.ADDR_UNIX "a") server
            ("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" ^ frame ~typ:4 ~flags:0 0 ""
            ^ String.concat ""
                (List.map (fun id -> frame ~typ:1 ~flags:5 id block) ids))
            ~after:(fun up ->
              Vrun.after 19. (fun () -> up.eof <- true);
              (* Room for 30,000 bytes more. *)
              let room id = frame ~typ:8 ~flags:0 id "\x00\x00\x75\x30" in
              let rec read n =
                if n > 0 then (
                  Buffer.add_string up.data (room 0 ^ room 1);
                  Vrun.after 1.5 (fun () -> read (n - 1)))
              in
              if reads then read 5)
        in
        let bytes =
          String.fold_left (fun n c -> if c = 'a' then n + 1 else n) 0 got
        in
        print "  over after %.1f s, %d bytes of pages" (Vrun.now () -. t0) bytes;
        return ());
    Vrun.settle ~d:20. ();
    print "  connections: %d, timers: %d" (S.connections server)
      (List.length !Vrun.timers)
  in
  List.iter
    (fun (name, block) ->
      test name ~reads:false [ 1 ] block;
      test name ~reads:false [ 1; 3; 5 ] block;
      test (name ^ ", read slowly") ~reads:true [ 1 ] block)
    [ ("a bad host", bad_host); ("no method", no_method) ];
  Vrun.pipe_capacity := capacity

(* The configuration that the program gives for each connection. *)
let () =
  print "== current_config";
  Vrun.reset ();
  let config = ref Httpd.Server.default_config in
  let server =
    S.create
      ~current_config:(fun () ->
        if !config.max_target = 7 then failwith "no configuration";
        !config)
      ~on_error:(fun _ e _ -> print "  on_error: %s" (Printexc.to_string e))
      ()
      (fun _ -> return (S.response 200 (String "ok")))
  in
  let send name max_target =
    config := { !config with max_target };
    let* got =
      raw_exchange server
        "GET /0123456789 HTTP/1.1\r\nHost: example.test\r\n\r\n"
    in
    print "%s: %s, max_target %d" name (first_line got)
      (S.config server).max_target;
    return ()
  in
  Vrun.run (fun () ->
      let* () = send "at first" 100 in
      let* () = send "smaller" 5 in
      let* () = send "not valid" 0 in
      let* () = send "an exception" 7 in
      send "larger" 50)

(* Values that a driver gives to the requests of a connection. *)
let () =
  print "== the driver's context";
  Vrun.reset ();
  let module Context = Httpd.Server.Context in
  let a = Context.key () and b = Context.key () in
  let server =
    S.create
      ~on_connection:(fun _ ->
        Httpd.Server.admit ~context:Context.(add a "the program's" empty) ())
      ()
      (fun r ->
        let show k = Option.value ~default:"none" (Context.find k r.context) in
        print "  a: %s, b: %s" (show a) (show b);
        return (S.response 200 Empty))
  in
  let up : Vrun.pipe = { data = Buffer.create 64; eof = false; gone = false }
  and down : Vrun.pipe =
    { data = Buffer.create 64; eof = false; gone = false }
  in
  Buffer.add_string up.data "GET / HTTP/1.1\r\nHost: a\r\n\r\n";
  Vrun.after 1. (fun () -> up.eof <- true);
  Vrun.run (fun () ->
      S.serve
        ~context:Context.(add a "the driver's" (add b "the driver's" empty))
        server
        { server = Server.raw ignore; closed = false; link = Some (up, down) })

(* A length for a pushed stream, and a head that is not valid. *)
let () =
  let push ?release r length pieces =
    return
      (S.response 200
         (S.push_stream ?release ~length r (fun write ->
              let rec loop = function
                | [] -> return ()
                | s :: rest -> (
                    let* w = write s in
                    match w with Ok () -> loop rest | Error _ -> return ())
              in
              loop pieces)))
  in
  let release () = print "  released" in
  let bad = [ ("X-A", "a\r\nb: c") ] in
  let handler (r : S.request) =
    match r.target with
    | "/exact" -> push ~release r 6L [ "abc"; "def" ]
    | "/short" -> push r 6L [ "abc" ]
    | "/long" -> push r 4L [ "abc"; "def" ]
    | "/bad-string" -> return (S.response ~headers:bad 200 (String "hi"))
    | "/bad-stream" ->
        return
          (S.response ~headers:bad 200
             (S.stream ~release (fun () -> return None)))
    | "/bad-status" -> return (S.response 700 (String "hi"))
    | "/bad-trailers" ->
        return (S.response ~trailers:(fun () -> return bad) 200 (String "body"))
    | _ -> return (S.response 404 Empty)
  in
  List.iter
    (fun (name, protocols) ->
      test ("a pushed stream's length, " ^ name) ~protocols handler
        (fun client _ ->
          let get ?meth path =
            print "%s" path;
            fetch client (request ?meth ("http://example.test" ^ path))
          in
          let* r = Client.request client `GET "http://example.test/exact" in
          (match r with
          | Ok r ->
              print "%s, length %s" r.body
                (Option.value ~default:"none"
                   (Navette_kit.Headers.get r.headers "content-length"))
          | Error e -> print "%s" (kind e));
          let* () = get ~meth:`HEAD "/exact" in
          let* () = get "/short" in
          let* () = get "/long" in
          let* () = get "/bad-string" in
          let* () = get "/bad-stream" in
          let* () = get "/bad-status" in
          get "/bad-trailers"))
    [ ("HTTP/1.1", [ `Http1 ]); ("HTTP/2", [ `Http2_cleartext ]) ]

(* What a driver's [listen] does with a connection that it has accepted. *)
let listen_on server =
  let held = ref [] and busy = ref false in
  let rec next () =
    match !held with
    | socket :: rest when not !busy ->
        busy := true;
        held := rest;
        Vrun.spawn () (fun () ->
            S.serve server socket ~next:(fun () ->
                busy := false;
                next ()))
    | _ -> ()
  in
  Vrun.hosts :=
    fun _ ->
      Vrun.Pipe
        (fun socket ->
          held := !held @ [ socket ];
          next ())

let sleep d =
  Vrun.wait (fun k ->
      Vrun.after d k;
      ignore)

(* A task, and the wait for its end. *)
let start f =
  let over = ref false and waiter = ref ignore in
  Vrun.spawn () (fun () ->
      let* () = f () in
      over := true;
      !waiter ();
      return ());
  fun () ->
    if !over then return ()
    else
      Vrun.wait (fun k ->
          waiter := k;
          ignore)

(* Connections past the limit. *)
let () =
  let handler (r : S.request) =
    let* () =
      match r.target with "/slow" -> S.Io.sleep r 10. | _ -> return ()
    in
    return (S.response 200 (String "ok"))
  in
  let config = { Httpd.Server.default_config with max_connections = 2 } in
  let run name f =
    print "== a full server: %s" name;
    Vrun.reset ();
    let server = S.create ~config () handler in
    listen_on server;
    let t0 = Vrun.now () in
    let client name =
      let c = Client.create ~tls:C.No_tls () in
      fun path ->
        let* r = Client.request c `GET ("http://example.test" ^ path) in
        print "  %.1f s: %s: %s"
          (Vrun.now () -. t0)
          name
          (match r with Ok r -> string_of_int r.status | Error e -> kind e);
        return ()
    in
    Vrun.run (fun () -> f server client);
    S.close server;
    Vrun.settle ();
    print "connections: %d" (S.connections server)
  in
  run "the oldest idle connection gives its place" (fun server client ->
      let a = client "a" and b = client "b" and c = client "c" in
      let* () = a "/" in
      let* () = sleep 2. in
      let* () = b "/" in
      let* () = sleep 0.5 in
      let* () = a "/" in
      let* () = sleep 2. in
      (* b has waited the longest. *)
      let* () = c "/" in
      print "  connections: %d" (S.connections server);
      let* () = a "/" in
      (* On a new connection, in the place of c or a, a second later. *)
      b "/");
  run "all busy" (fun server client ->
      let a = start (fun () -> client "a" "/slow")
      and b = start (fun () -> client "b" "/slow") in
      let* () = sleep 1. in
      let c = start (fun () -> client "c" "/")
      and d = start (fun () -> client "d" "/") in
      let* () = sleep 1. in
      print "  connections: %d" (S.connections server);
      let* () = a () in
      let* () = b () in
      let* () = c () in
      d ());
  run "clients that say nothing" (fun server client ->
      let silent () =
        Vrun.spawn () (fun () ->
            let pipe () : Vrun.pipe =
              { data = Buffer.create 10; eof = false; gone = false }
            in
            S.serve server
              {
                server = Server.raw ignore;
                closed = false;
                link = Some (pipe (), pipe ());
              })
      in
      silent ();
      silent ();
      client "a" "/");
  run "set_config" (fun server client ->
      let a = start (fun () -> client "a" "/slow")
      and b = start (fun () -> client "b" "/slow") in
      let* () = sleep 1. in
      let c = start (fun () -> client "c" "/slow") in
      let* () = sleep 1. in
      print "  2 s: connections: %d" (S.connections server);
      S.set_config server { (S.config server) with max_connections = 3 };
      let* () = sleep 1. in
      print "  3 s: connections: %d" (S.connections server);
      S.set_config server
        { (S.config server) with max_connections = 1; idle_timeout = 2. };
      let d = start (fun () -> client "d" "/") in
      let* () = a () in
      let* () = b () in
      let* () = c () in
      let* () = d () in
      print "  connections: %d" (S.connections server);
      (* d's connection has the new timeout. *)
      let* () = sleep 3. in
      print "  connections: %d" (S.connections server);
      (match S.set_config server { config with max_connections = 0 } with
      | () -> print "accepted"
      | exception Invalid_argument m -> print "%s" m);
      return ());
  run "the server closes while a connection waits" (fun server client ->
      let a = start (fun () -> client "a" "/slow")
      and b = start (fun () -> client "b" "/slow") in
      let* () = sleep 1. in
      let c = start (fun () -> client "c" "/") in
      let* () = sleep 1. in
      let* () = S.drain ~timeout:3. server in
      let* () = a () in
      let* () = b () in
      c ())

(* Clients that are too slow. *)
let () =
  let handler (r : S.request) =
    match r.target with
    | "/upload" ->
        let* b = S.Body.to_string r.body in
        (match b with
        | Ok s -> print "  read %d bytes" (String.length s)
        | Error e -> print "  %s" (Httpd.Server.error_to_string e));
        return (S.response 200 Empty)
    | "/download" ->
        return (S.response 200 (String (String.make 1_000_000 'x')))
    | "/slow-handler" ->
        let n = ref 0 in
        return
          (S.response 200
             (S.stream (fun () ->
                  incr n;
                  let* () = S.Io.sleep r 50. in
                  return (if !n > 3 then None else Some "x"))))
    | _ -> return (S.response 404 Empty)
  in
  List.iter
    (fun (name, protocols) ->
      List.iter
        (fun min_data_rate ->
          test (Printf.sprintf "at least %d bytes/s, %s" min_data_rate name)
            ~protocols
            ~config:{ Httpd.Server.default_config with min_data_rate } handler
            (fun client _ ->
              let upload what size every n =
                let left = ref n in
                let t0 = Vrun.now () in
                let* r =
                  Req.send client ~attempt_timeout:infinity
                    (request ~meth:`POST
                       ~body:
                         (Stream
                            {
                              length = None;
                              next =
                                (fun () ->
                                  let* () = sleep every in
                                  decr left;
                                  return
                                    (if !left < 0 then None
                                     else Some (String.make size 'x')));
                              release = ignore;
                            })
                       "http://example.test/upload")
                in
                print "%s: %s, %.0f s" what
                  (match r with
                  | Ok r -> string_of_int r.status
                  | Error _ -> "failed")
                  (Vrun.now () -. t0);
                return ()
              in
              (* 20 bytes/s, 10000 bytes/s, then a fast start. *)
              let* () = upload "a trickle" 400 20. 10 in
              let* () = upload "fast enough" 200_000 20. 10 in
              let first = ref true in
              let left = ref 20 in
              let* r =
                Req.send client ~attempt_timeout:infinity
                  (request ~meth:`POST
                     ~body:
                       (Stream
                          {
                            length = None;
                            next =
                              (fun () ->
                                if !first then (
                                  first := false;
                                  return (Some (String.make 1_000_000 'x')))
                                else
                                  let* () = sleep 20. in
                                  decr left;
                                  return (if !left < 0 then None else Some "x"));
                            release = ignore;
                          })
                     "http://example.test/upload")
              in
              print "a trickle after a fast start: %s"
                (match r with
                | Ok r -> string_of_int r.status
                | Error _ -> "failed");
              let* r =
                Req.send client ~read_timeout:infinity
                  (request "http://example.test/slow-handler")
              in
              match r with
              | Error e ->
                  print "%s" (kind e);
                  return ()
              | Ok r ->
                  let* b = Client.Body.to_string r.body in
                  print "a slow handler: %s"
                    (match b with Ok s -> s | Error e -> kind e);
                  return ()))
        [ 0; 5000 ])
    [ ("HTTP/1.1", [ `Http1 ]); ("HTTP/2", [ `Http2_cleartext ]) ]

(* Clients that read a response of 1 MB at a given speed. *)
let () =
  let size = 1_000_000 in
  let handler _ = return (S.response 200 (String (String.make size 'x'))) in
  let download server ~h2 speed =
    let pipe () : Vrun.pipe =
      { data = Buffer.create 10; eof = false; gone = false }
    in
    let up = pipe () and down = pipe () in
    let sock link : Vrun.socket =
      { server = Server.raw ignore; closed = false; link = Some link }
    in
    let ours = sock (down, up) in
    Vrun.spawn () (fun () -> S.serve server (sock (up, down)));
    let buf = Bigstringaf.create 65536 in
    let got = ref 0 and over = ref false in
    (* At most [n] bytes. *)
    let rec take n =
      if n = 0 then return ()
      else
        let* k = Vrun.read ours buf ~off:0 ~len:(min n 65536) in
        got := !got + k;
        if k = 0 then (
          over := true;
          return ())
        else take (n - k)
    in
    let t0 = Vrun.now () in
    let* () =
      if h2 then (
        let update stream n =
          let b = Bytes.make 13 '\000' in
          Bytes.set_int32_be b 0 0x00000408l;
          Bytes.set_int32_be b 5 stream;
          Bytes.set_int32_be b 9 n;
          Bytes.to_string b
        in
        let* () =
          Vrun.write ours
            [
              "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n";
              "\x00\x00\x00\x04\x00\x00\x00\x00\x00";
              "\x00\x00\x03\x01\x05\x00\x00\x00\x01\x82\x84\x86";
            ]
        in
        Vrun.spawn () (fun () -> take max_int);
        (* The first window holds 65535 bytes. *)
        let rec loop () =
          let* () = sleep 10. in
          let before = !got in
          let n = Int32.of_int (speed * 10) in
          let* () = Vrun.write ours [ update 0l n; update 1l n ] in
          let* () = sleep 0.1 in
          (* Nothing comes once the stream is reset. *)
          if !over || !got >= size || !got - before < 1000 then return ()
          else loop ()
        in
        loop ())
      else
        let* () =
          Vrun.write ours [ "GET / HTTP/1.1\r\nHost: example.test\r\n\r\n" ]
        in
        let rec loop () =
          let* () = sleep 10. in
          let* () = take (speed * 10) in
          if !over || !got >= size then return () else loop ()
        in
        loop ()
    in
    print "  %d bytes/s: %s, %.0f s" speed
      (if !got >= size then "all of it"
       else Printf.sprintf "cut after %d bytes" !got)
      (Vrun.now () -. t0);
    up.eof <- true;
    return ()
  in
  List.iter
    (fun (h2, min_data_rate) ->
      print "== downloads over %s, at least %d bytes/s"
        (if h2 then "HTTP/2" else "HTTP/1.1")
        min_data_rate;
      Vrun.reset ();
      let server =
        S.create
          ~config:{ Httpd.Server.default_config with min_data_rate }
          () handler
      in
      Vrun.run (fun () ->
          let* () = download server ~h2 4000 in
          download server ~h2 10_000);
      Vrun.settle ())
    [ (false, 0); (false, 5000); (true, 0); (true, 5000) ]

(* {1 Raw clients, and what the server says of them} *)

let pipe () : Vrun.pipe = { data = Buffer.create 10; eof = false; gone = false }

let sock link : Vrun.socket =
  { server = Server.raw ignore; closed = false; link = Some link }

let raw_connect ?peer server =
  let up = pipe () and down = pipe () in
  Vrun.spawn () (fun () -> S.serve ?peer server (sock (up, down)));
  (sock (down, up), up)

(* What comes until the end, or for [d] seconds. *)
let raw_read ?(d = 1.) s =
  let buf = Bigstringaf.create 65536 in
  let got = Buffer.create 100 and over = ref false in
  Vrun.spawn () (fun () ->
      let rec loop () =
        let* n = Vrun.read s buf ~off:0 ~len:65536 in
        if n = 0 then (
          over := true;
          return ())
        else (
          Buffer.add_string got (Bigstringaf.substring buf ~off:0 ~len:n);
          loop ())
      in
      loop ());
  let* () = sleep d in
  return (Buffer.contents got, !over)

let first_line s =
  match String.index_opt s '\r' with Some i -> String.sub s 0 i | None -> s

let show = function None -> "?" | Some s -> s

let print_refusal _ = function
  | Httpd.Server.Refused_request { status; meth; target } ->
      print "  refused: %d %s %s" status (show meth) (show target)
  | Refused_connection why -> print "  refused: %s" why
  | Slow_client { during; meth; target } ->
      print "  slow: %s %s %s"
        (match during with
        | `Handshake -> "handshake"
        | `Headers -> "headers"
        | `Body -> "body"
        | `Response -> "response")
        (show meth) (show target)

let print_sent (r : S.request) (s : Httpd.Server.sent) =
  print "  sent: %s: %d, %d bytes, complete: %b" r.target s.status s.bytes
    s.complete

let on_error _ e _ = print "  error: %s" (Printexc.to_string e)

(* The limits on the head of a request. *)
let () =
  print "== heads too large";
  Vrun.reset ();
  let config =
    { Httpd.Server.default_config with max_target = 100; max_headers = 2000 }
  in
  let server =
    S.create ~config ~on_refused:print_refusal ~on_response:print_sent ()
      (fun r ->
        print "  handler: %d bytes of target" (String.length r.target);
        return (S.response 200 (String "ok")))
  in
  let ask name data =
    let s, up = raw_connect server in
    let* () = Vrun.write s data in
    let* got, over = raw_read s in
    print "%s: %s, closed: %b" name (first_line got) over;
    up.eof <- true;
    return ()
  in
  let get ?(meth = "GET") n h =
    Printf.sprintf "%s /%s HTTP/1.1\r\nHost: a\r\nX: %s\r\n\r\n" meth
      (String.make (n - 1) 't')
      (String.make h 'h')
  in
  Vrun.run (fun () ->
      let* () = ask "a target that fits" [ get 100 1 ] in
      let* () = ask "a target too long" [ get 101 1 ] in
      let* () = ask "a target and a head too long" [ get 3000 1 ] in
      let* () =
        ask "a target without an end" [ "GET /" ^ String.make 3000 't' ]
      in
      let* () = ask "headers that fit" [ get 1 1900 ] in
      let* () = ask "headers too large" [ get 1 2000 ] in
      let* () = ask "HEAD" [ get ~meth:"HEAD" 1 2000 ] in
      let* () =
        ask "headers without an end"
          [ "GET / HTTP/1.1\r\nX: "; String.make 60_000 'h' ]
      in
      let* () = ask "not HTTP" [ String.make 5000 'z' ] in
      let s, _ = raw_connect server in
      let* () = Vrun.write s [ get 1 1; get 1 2000 ] in
      let* got, over = raw_read s in
      let count = ref 0 in
      String.iteri
        (fun i _ ->
          if i + 9 <= String.length got && String.sub got i 9 = "HTTP/1.1 " then (
            incr count;
            print "  response %d: %s" !count (String.sub got (i + 9) 3)))
        got;
      print "two requests, closed: %b" over;
      return ());
  S.close server;
  Vrun.settle ();
  test "a target too long, HTTP/2" ~protocols:[ `Http2_cleartext ] ~config
    (fun _ -> return (S.response 200 (String "ok")))
    (fun client _ ->
      let* () =
        fetch client (request ("http://example.test/" ^ String.make 100 't'))
      in
      fetch client (request "http://example.test/"))

(* Slow clients: what [on_refused] says. *)
let () =
  print "== slow clients";
  Vrun.reset ();
  let server =
    S.create ~on_refused:print_refusal ~on_response:print_sent ~on_error ()
      (fun r ->
        if r.meth = `POST then
          let* b = S.Body.to_string r.body in
          return
            (S.response (match b with Ok _ -> 200 | Error _ -> 408) Empty)
        else return (S.response 200 (String (String.make 1_000_000 'x'))))
  in
  let ask name data =
    print "%s" name;
    let s, up = raw_connect server in
    let* () = if data = [] then return () else Vrun.write s data in
    let* () = sleep 100. in
    up.eof <- true;
    return ()
  in
  Vrun.run (fun () ->
      let* () = ask "nothing" [] in
      let* () = ask "half a head" [ "GET / HT" ] in
      let* () = ask "half a preface" [ "PRI * HT" ] in
      let* () =
        ask "HTTP/2, and no request"
          [
            "PRI * HTTP/2.0\r\n\
             \r\n\
             SM\r\n\
             \r\n\
             \x00\x00\x00\x04\x00\x00\x00\x00\x00";
          ]
      in
      let* () =
        ask "half a body"
          [ "POST /up HTTP/1.1\r\nHost: a\r\nContent-Length: 10\r\n\r\nabc" ]
      in
      let* () =
        ask "a response not read" [ "GET /down HTTP/1.1\r\nHost: a\r\n\r\n" ]
      in
      ask "a response not read, HTTP/2"
        [
          "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n";
          "\x00\x00\x00\x04\x00\x00\x00\x00\x00";
          "\x00\x00\x03\x01\x05\x00\x00\x00\x01\x82\x84\x86";
        ]);
  S.close server;
  Vrun.settle ();
  print "connections: %d" (S.connections server)

(* What [on_response] says. *)
let () =
  let handler (r : S.request) =
    match r.target with
    | "/string" -> return (S.response 200 (String "hello"))
    | "/large" -> return (S.response 200 (String (String.make 300_000 'x')))
    | "/empty" -> return (S.response 204 Empty)
    | "/trailers" ->
        return
          (S.response 200 (String "hello") ~trailers:(fun () ->
               return [ ("x", "y") ]))
    | "/stream" ->
        let n = ref 0 in
        return
          (S.response 200
             (S.stream (fun () ->
                  incr n;
                  let* () = S.Io.sleep r 1. in
                  return (if !n > 5 then None else Some "piece"))))
    | "/midway" ->
        let n = ref 0 in
        return
          (S.response 200
             (S.stream (fun () ->
                  incr n;
                  if !n > 2 then failwith "midway";
                  let* () = S.Io.sleep r 1. in
                  return (Some "piece"))))
    | "/fails" -> failwith "fails"
    | "/invalid" ->
        return (S.response 200 ~headers:[ ("a b", "") ] (String "hello"))
    | "/slow" ->
        let* () = S.Io.sleep r 10. in
        return (S.response 200 (String "hello"))
    | _ -> return (S.response 404 (String "no"))
  in
  List.iter
    (fun (name, protocols) ->
      print "== on_response, %s" name;
      Vrun.reset ();
      let server = S.create ~on_response:print_sent ~on_error () handler in
      serve server;
      let client =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with protocols }
          ()
      in
      Vrun.run (fun () ->
          let get ?(meth = `GET) path =
            let* _ =
              Client.request client meth ("http://example.test" ^ path)
            in
            sleep 0.1
          in
          let* () = get "/string" in
          let* () = get "/large" in
          let* () = get "/empty" in
          let* () = get "/trailers" in
          let* () = get "/stream" in
          let* () = get "/midway" in
          let* () = get "/fails" in
          let* () = get "/invalid" in
          let* () = get ~meth:`HEAD "/large" in
          (* The client leaves in the middle, then before the response. *)
          let* r = Client.send client `GET "http://example.test/stream" in
          let* () =
            match r with
            | Ok r ->
                let* _ = Client.Body.next r.body in
                let* () = sleep 1.5 in
                Client.Body.abort r.body;
                sleep 5.
            | Error _ -> return ()
          in
          let* _ =
            Client.request client ~attempt_timeout:2. `GET
              "http://example.test/slow"
          in
          sleep 20.);
      S.close server;
      Client.close client;
      Vrun.settle ())
    [ ("HTTP/1.1", [ `Http1 ]); ("HTTP/2", [ `Http2_cleartext ]) ]

(* [on_connection]. *)
let () =
  print "== on_connection";
  Vrun.reset ();
  let who : string Httpd.Server.Context.key = Httpd.Server.Context.key () in
  let on_connection = function
    | Some (Unix.ADDR_UNIX name) ->
        print "  %s connects" name;
        if name = "raises" then failwith "raises"
        else if name = "bad" then Httpd.Server.Refuse
        else
          Httpd.Server.admit
            ~context:Httpd.Server.Context.(add who name empty)
            ~on_close:(fun () ->
              print "  %s closes" name;
              if name = "b" then failwith "on_close")
            ()
    | _ -> Httpd.Server.admit ()
  in
  let config = { Httpd.Server.default_config with max_connections = 2 } in
  let server =
    S.create ~config ~on_connection ~on_error () (fun r ->
        let* () = S.Io.sleep r 0.1 in
        return
          (S.response 200
             (String (show (Httpd.Server.Context.find who r.context)))))
  in
  Vrun.run (fun () ->
      let connect name =
        let s, up = raw_connect ~peer:(Unix.ADDR_UNIX name) server in
        let* () = Vrun.write s [ "GET / HTTP/1.1\r\nHost: a\r\n\r\n" ] in
        let* got, over = raw_read s in
        let n = String.length got in
        print "%s: %s, closed: %b, connections: %d" name
          (String.sub got (max 0 (n - 1)) (min n 1))
          over (S.connections server);
        return up
      in
      let* a = connect "a" in
      let* _ = connect "bad" in
      let* _ = connect "raises" in
      let* b = connect "b" in
      let* _ = connect "c" in
      a.eof <- true;
      let* () = sleep 1. in
      b.eof <- true;
      let* () = sleep 1. in
      print "connections: %d" (S.connections server);
      let* _ = connect "d" in
      let* () = S.drain server in
      print "drained, connections: %d" (S.connections server);
      return ())

(* Servers that share a pool. *)
let () =
  print "== a pool for two servers";
  Vrun.reset ();
  let pool = Httpd.Server.Pool.create ~max_connections:2 () in
  let make () =
    S.create ~pool () (fun r ->
        let* () = if r.target = "/slow" then S.Io.sleep r 10. else return () in
        return (S.response 200 Empty))
  in
  let s1 = make () and s2 = make () in
  let state what =
    print "%.1f s: %s: %d + %d = %d" (Vrun.now ()) what (S.connections s1)
      (S.connections s2)
      (Httpd.Server.Pool.connections pool)
  in
  Vrun.run (fun () ->
      let connect name server path =
        let up = pipe () and down = pipe () in
        Vrun.spawn () (fun () ->
            S.serve server
              ~next:(fun () -> state (name ^ " has its place"))
              (sock (up, down)));
        Buffer.add_string up.data
          (Printf.sprintf "GET %s HTTP/1.1\r\nHost: a\r\n\r\n" path);
        up
      in
      let _ = connect "a" s1 "/" in
      let* () = sleep 2. in
      let _ = connect "b" s2 "/slow" in
      let* () = sleep 2. in
      (* a, idle on the other server, leaves. *)
      let _ = connect "c" s2 "/slow" in
      let* () = sleep 1. in
      let _ = connect "d" s1 "/slow" in
      let _ = connect "e" s2 "/slow" in
      let* () = sleep 1. in
      state "d and e wait";
      (* e's server closes: d goes on alone. *)
      S.close s2;
      let* () = sleep 2. in
      state "after close";
      Httpd.Server.Pool.set_max_connections pool 1;
      let _ = connect "f" s1 "/" in
      let* () = sleep 20. in
      state "at the end";
      return ());
  S.close s1;
  Vrun.settle ();
  state "closed"

(* A busy connection leaves its long timer alone: some event loops keep a
   cancelled one until its time comes. *)
let () =
  print "== the timers of a busy connection";
  Vrun.reset ();
  let server = S.create () (fun _ -> return (S.response 200 Empty)) in
  let s, up = raw_connect server in
  ignore (s : Vrun.socket);
  let long () =
    List.filter_map
      (fun (at, id, _) -> if at -. Vrun.now () > 1. then Some id else None)
      !Vrun.timers
  in
  Vrun.run (fun () ->
      let ids = Hashtbl.create 10 in
      let rec go n =
        if n = 0 then return ()
        else (
          Buffer.add_string up.data "GET / HTTP/1.1\r\nHost: a\r\n\r\n";
          let* () = sleep 0.01 in
          List.iter (fun id -> Hashtbl.replace ids id ()) (long ());
          go (n - 1))
      in
      let* () = go 500 in
      print "long timers in 5 s: %d" (Hashtbl.length ids);
      up.eof <- true;
      sleep 10.);
  S.close server;
  Vrun.settle ();
  print "timers left: %d" (List.length !Vrun.timers)

(* Requests with a body, and without. *)
let () =
  let handler (r : S.request) =
    let before = S.Body.is_empty r.body in
    let* b = S.Body.to_string r.body in
    print "  %s: empty: %b, then %b, %s" r.target before
      (S.Body.is_empty r.body)
      (match b with
      | Ok s -> Printf.sprintf "%d bytes" (String.length s)
      | Error e -> Httpd.Server.error_to_string e);
    return (S.response 200 Empty)
  in
  print "== Body.is_empty";
  Vrun.reset ();
  let server = S.create () handler in
  let ask data =
    let s, up = raw_connect server in
    let* () = Vrun.write s [ data ] in
    let* () = sleep 1. in
    up.eof <- true;
    sleep 1.
  in
  let post path rest =
    Printf.sprintf "POST /%s HTTP/1.1\r\nHost: a\r\n%s" path rest
  in
  let h2 frames =
    "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" ^ "\x00\x00\x00\x04\x00\x00\x00\x00\x00"
    ^ frames
  in
  Vrun.run (fun () ->
      print "HTTP/1.1";
      let* () = ask "GET /get HTTP/1.1\r\nHost: a\r\n\r\n" in
      let* () = ask (post "length-0" "Content-Length: 0\r\n\r\n") in
      let* () = ask (post "length-3" "Content-Length: 3\r\n\r\nabc") in
      let* () =
        ask (post "no-chunk" "Transfer-Encoding: chunked\r\n\r\n0\r\n\r\n")
      in
      print "HTTP/2, the end with the headers, then with DATA";
      let* () = ask (h2 "\x00\x00\x03\x01\x05\x00\x00\x00\x01\x82\x84\x86") in
      let* () =
        ask
          (h2
             ("\x00\x00\x03\x01\x04\x00\x00\x00\x01\x82\x84\x86"
            ^ "\x00\x00\x00\x00\x01\x00\x00\x00\x01"))
      in
      return ());
  let show name b = print "%s: %b" name (S.Body.is_empty b) in
  show "empty" S.Body.empty;
  show "of_string, nothing" (S.Body.of_string "");
  show "of_string" (S.Body.of_string "a");
  show "of_stream" (S.Body.of_stream (fun () -> return (Ok None)));
  S.close server;
  Vrun.settle ()

(* A function for one response, before the one for them all. *)
let () =
  print "== on_sent";
  Vrun.reset ();
  let show who (s : Httpd.Server.sent) =
    print "  %s: %d, %d bytes, complete: %b" who s.status s.bytes s.complete
  in
  let handler (r : S.request) =
    let respond ?headers status body =
      return (S.response ?headers ~on_sent:(show "on_sent") status body)
    in
    match r.target with
    | "/string" -> respond 200 (String "hello")
    | "/raises" ->
        return
          (S.response ~on_sent:(fun _ -> failwith "on_sent") 200 (String "x"))
    | "/bad-header" -> respond ~headers:[ ("a b", "c") ] 200 (String "hello")
    | "/interim" -> respond 103 Empty
    | "/cut" ->
        let n = ref 0 in
        respond 200
          (S.stream (fun () ->
               incr n;
               if !n = 1 then return (Some "abc") else failwith "cut"))
    | "/left" ->
        let* () = sleep 5. in
        respond 200 (String "late")
    | _ -> return (S.response 404 Empty)
  in
  let on_error _ e _ = print "  error: %s" (Printexc.to_string e) in
  let run server paths =
    Vrun.run (fun () ->
        let rec go = function
          | [] -> return ()
          | path :: rest ->
              print "%s" path;
              let s, up = raw_connect server in
              let* () =
                Vrun.write s [ "GET " ^ path ^ " HTTP/1.1\r\nHost: a\r\n\r\n" ]
              in
              let* () = sleep 1. in
              up.eof <- true;
              if path = "/left" then Vrun.close s;
              let* () = sleep 10. in
              go rest
        in
        go paths);
    S.close server;
    Vrun.settle ()
  in
  run
    (S.create () ~on_error ~on_response:(fun _ -> show "on_response") handler)
    [ "/string"; "/raises"; "/bad-header"; "/interim"; "/cut"; "/left"; "/no" ];
  print "without on_response";
  run (S.create () ~on_error handler) [ "/string"; "/no" ]

(* A client pipelines requests and does not read: the server stops taking those
   that it has read, and some are still in its buffer when it closes. No handler
   gets the next: its stream would fail once the connection is over. *)
let () =
  print "== a request left in a pipeline, and close";
  Vrun.reset ();
  let capacity = !Vrun.pipe_capacity in
  Vrun.pipe_capacity := 4096;
  let closed = ref false in
  let handler (r : S.request) =
    if !closed then (
      print "  a handler gets a request, after close";
      return
        (S.response 200
           (S.stream (fun () ->
                let* () = sleep 0.1 in
                failwith "it fails"))))
    else
      (* The others come meanwhile, all in one read. *)
      let* () = if r.target = "/0" then sleep 0.2 else return () in
      let* _ = S.Body.to_string r.body in
      return (S.response 200 (String (String.make 100_000 'x')))
  in
  let server =
    S.create ()
      ~on_error:(fun _ e _ -> print "  error: %s" (Printexc.to_string e))
      handler
  in
  let s, up = raw_connect server in
  Vrun.run (fun () ->
      let* () =
        Vrun.write s
          (List.init 20 (fun i ->
               Printf.sprintf
                 "POST /%d HTTP/1.1\r\nHost: a\r\nContent-Length: 3\r\n\r\nabc"
                 i))
      in
      let* () = sleep 0.5 in
      closed := true;
      S.close server;
      let* () = sleep 10. in
      up.eof <- true;
      sleep 1.);
  Vrun.settle ();
  Vrun.pipe_capacity := capacity;
  print "connections: %d, timers: %d" (S.connections server)
    (List.length !Vrun.timers)

(* Refused HTTP/2 HEAD request must not send an error body. *)
let () =
  print "== refused HTTP/2 HEAD has no body";
  Vrun.reset ();
  let handler _ = return (S.response 200 (String "ok")) in
  let server =
    S.create
      ~config:{ Httpd.Server.default_config with max_target = 10 }
      () handler
  in
  (Vrun.hosts :=
     fun _ ->
       Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve server sock)));
  Vrun.run (fun () ->
      let client =
        Client.create ~tls:C.No_tls
          ~config:
            {
              C.default_config with
              protocols = [ `Http2_cleartext ];
              cleartext = C.Cleartext_anywhere;
              proxy = C.No_proxy;
            }
          ()
      in
      let* r =
        Client.with_response client `HEAD
          "http://example.test/this-target-is-too-long" (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               return (resp.status, b)))
      in
      (match r with
      | Ok (st, Ok b) -> print "HEAD 414: %d body_len=%d" st (String.length b)
      | Ok (st, Error e) ->
          print "HEAD 414: %d body_err=%s" st (C.error_to_string e)
      | Error e -> print "HEAD 414: err=%s" (C.error_to_string e));
      Client.close client;
      return ());
  S.close server;
  Vrun.settle ()

(* The program turns on all the debug logs again whenever it can: before each
   step of the client and of the server, which share ocaml-tls's source, so
   that neither relies on what the other did. *)
let debug_logs () = Logs.set_level (Some Logs.Debug)

module Noisy = struct
  include Vrun

  let noisy p =
    Vrun.bind p (fun v ->
        debug_logs ();
        Vrun.return v)

  let bind p f =
    Vrun.bind p (fun v ->
        debug_logs ();
        f v)

  let wait f = noisy (Vrun.wait f)
  let read s buf ~off ~len = noisy (Vrun.read s buf ~off ~len)
  let write s strings = noisy (Vrun.write s strings)
  let write_iovecs s iovecs = noisy (Vrun.write_iovecs s iovecs)
  let write_last s strings = noisy (Vrun.write_last s strings)
end

module Noisy_client = C.Make (Noisy)
module Noisy_server = Httpd.Server.Make (Noisy)

let is_tracing src = Logs.Src.name src = "tls.tracing"

(* An https:// proxy, which opens tunnels. It has its own use of ocaml-tls,
   whose logs are not looked at. *)
let tunnel_proxy tls socket =
  let quietly f =
    List.iter
      (fun src -> if is_tracing src then Logs.Src.set_level src None)
      (Logs.Src.list ());
    let v = f () in
    debug_logs ();
    v
  in
  let st = ref (Tls.Engine.server tls) in
  let buf = Bigstringaf.create 16384 in
  let receive s =
    let* n = Vrun.read s buf ~off:0 ~len:16384 in
    return (Bigstringaf.substring buf ~off:0 ~len:(max n 0))
  in
  let send data =
    match quietly (fun () -> Tls.Engine.send_application_data !st [ data ]) with
    | Some (st', record) ->
        st := st';
        Vrun.write socket [ record ]
    | None -> return ()
  in
  (* The data of the client, one piece at a time; [""] at the end. *)
  let rec next () =
    let* bytes = receive socket in
    if bytes = "" then return ""
    else
      match quietly (fun () -> Tls.Engine.handle_tls !st bytes) with
      | Error _ -> return ""
      | Ok (st', _, `Response r, `Data data) -> (
          st := st';
          let* () =
            match r with Some r -> Vrun.write socket [ r ] | None -> return ()
          in
          match data with Some d when d <> "" -> return d | _ -> next ())
  in
  let* _connect = next () in
  let* origin =
    Vrun.connect () ~host:"example.test" ~port:443 ~local_only:false
      ~on_cancel:ignore
  in
  let* () = send "HTTP/1.1 200 OK\r\n\r\n" in
  Vrun.spawn () (fun () ->
      let rec down () =
        let* data = receive origin in
        if data = "" then return ()
        else
          let* () = send data in
          down ()
      in
      down ());
  let rec up () =
    let* data = next () in
    if data = "" then (
      Vrun.close origin;
      return ())
    else
      let* () = Vrun.write origin [ data ] in
      up ()
  in
  up ()

(* What ocaml-tls writes to the debug logs. *)
let () =
  print "== debug logs";
  let secret = String.make 64 'Z' in
  let traced = ref 0 and secrets = ref 0 in
  let contains s sub =
    let n = String.length sub in
    let rec go i =
      i + n <= String.length s && (String.sub s i n = sub || go (i + 1))
    in
    go 0
  in
  let report src _ ~over k msgf =
    if is_tracing src then incr traced;
    msgf (fun ?header:_ ?tags:_ fmt ->
        Format.kasprintf
          (fun s ->
            (* The secret is long enough for the dump, in hexadecimal, to have
               a part of it on one line. *)
            if contains s "5a 5a 5a" || contains s "5a5a 5a5a" then incr secrets;
            over ();
            k ())
          fmt)
  in
  Logs.set_reporter { Logs.report };
  let run name ?(url = "https://example.test/") ?(proxy = C.No_proxy) ~tracing
      protocol =
    Vrun.reset ();
    traced := 0;
    secrets := 0;
    debug_logs ();
    let alpn = match protocol with `Http1 -> "http/1.1" | `Http2 -> "h2" in
    let config = { Httpd.Server.default_config with tls_tracing = tracing } in
    let server ?(cert = Certs.cert) ?(key = Certs.key) () =
      Noisy_server.create ~config
        ~tls:
          (Result.get_ok
             (Tls.Config.server
                ~certificates:(`Single ([ cert ], key))
                ~alpn_protocols:[ alpn ] ()))
        ()
        (fun r ->
          let* _ = Noisy_server.Body.to_string r.body in
          return (Noisy_server.response 200 (String secret)))
    in
    let origin = server () in
    (* The proxy of an http URL is an httpd server, which answers itself. *)
    let forward = server ~cert:Certs.proxy_cert ~key:Certs.proxy_key () in
    let tunnel =
      Result.get_ok
        (Tls.Config.server
           ~certificates:(`Single ([ Certs.proxy_cert ], Certs.proxy_key))
           ())
    in
    let https = String.starts_with ~prefix:"https" url in
    (Vrun.hosts :=
       fun (host, _) ->
         Vrun.Pipe
           (fun socket ->
             Vrun.spawn () (fun () ->
                 if host = "example.test" then Noisy_server.serve origin socket
                 else if https then tunnel_proxy tunnel socket
                 else Noisy_server.serve forward socket)));
    let c =
      Noisy_client.create ~tls:(C.Ocaml_tls authenticator)
        ~config:
          {
            C.default_config with
            tls_tracing = tracing;
            proxy;
            cleartext = Cleartext_anywhere;
          }
        ()
    in
    Vrun.run (fun () ->
        let get () =
          let* r =
            Noisy_client.request c `POST url
              ~headers:[ ("authorization", "Bearer " ^ secret) ]
              ~body:(String secret)
          in
          (match r with
          | Ok r -> print "  %d, the body: %b" r.status (r.body = secret)
          | Error e -> print "  %s" (C.error_to_string e));
          return ()
        in
        let* () = get () in
        get ());
    debug_logs ();
    Noisy_client.close c;
    debug_logs ();
    Noisy_server.close origin;
    Noisy_server.close forward;
    Vrun.settle ();
    print "%s, %s: traced: %b, secrets: %b" name
      (match protocol with `Http1 -> "HTTP/1.1" | `Http2 -> "HTTP/2")
      (!traced > 0) (!secrets > 0)
  in
  let proxy = C.Proxy { url = "https://proxy.test:3128"; no_proxy = "" } in
  List.iter
    (fun protocol ->
      run "by default" ~tracing:false protocol;
      run "tls_tracing" ~tracing:true protocol;
      run "through an https:// proxy" ~proxy ~tracing:false protocol)
    [ `Http1; `Http2 ];
  run "an http URL, through an https:// proxy" ~url:"http://example.test/"
    ~proxy ~tracing:false `Http1;
  Logs.set_level None;
  Logs.set_reporter Logs.nop_reporter
