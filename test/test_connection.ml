open Httpc_test_support
(* Httpc.Connection against a server without I/O (Server), bytes moved by
   hand: requests reused on one connection, request bodies, back-pressure,
   a server that closes, errors that say whether the request left, TLS. *)

module C = Httpc.Connection
module H = Httpun

let print fmt = Printf.printf (fmt ^^ "\n%!")

(* Moves bytes both ways until nothing moves. [eof]: the client sees the
   end of the input once the server has closed and its bytes are read. *)
let run ?(max = 1000) ?(patch = Fun.id) c s =
  let rec loop n =
    if n > max then print "(run: too many steps)"
    else
      let moved = ref false in
      (match C.next_write c with
      | `Write strings ->
          List.iter (Server.input s) strings;
          C.write_done c;
          moved := true
      | `Yield | `Close -> ());
      (match C.next_read c with
      | `Read (buf, off, len) ->
          if Server.has_output s then (
            let data = patch (Server.take s len) in
            Bigstringaf.blit_from_string data ~src_off:0 buf ~dst_off:off
              ~len:(String.length data);
            C.read_done c (String.length data);
            moved := true)
          else if s.Server.out_closed then (
            C.read_done c 0;
            moved := true)
      | `Yield | `Close -> ());
      if !moved then loop (n + 1)
  in
  loop 0

let get ?(headers = []) ?(on_error = fun _ -> ()) c ~target k =
  C.request c ~meth:"GET" ~target
    ~headers:(("Host", "example.test") :: headers)
    ~length:(`Fixed 0L) ~on_response:k ~on_error

(* Reads a whole body. *)
let read_all r k =
  let b = Buffer.create 100 in
  let rec go () =
    C.read_body r
      ~on_chunk:(fun s ->
        Buffer.add_string b s;
        go ())
      ~on_eof:(fun () -> k (Buffer.contents b))
  in
  go ()

let respond ?(headers = []) reqd status body =
  H.Reqd.respond_with_string reqd
    (H.Response.create
       ~headers:
         (H.Headers.of_list
            (("Content-Length", string_of_int (String.length body)) :: headers))
       status)
    body

let report_error e = print "error: %s" (C.error_to_string e)

(* Two requests, one after the other, on one connection. *)
let () =
  print "== two requests on one connection";
  let n = ref 0 in
  let s =
    Server.create (fun reqd ->
        incr n;
        respond reqd `OK (Printf.sprintf "response %d" !n))
  in
  let c = C.create () in
  run c s;
  print "ready: %b, can take: %b" (C.is_ready c) (C.can_take c);
  let rec ask i =
    if i <= 2 then (
      let r = ref None in
      r :=
        Some
          (get c ~target:"/a" ~on_error:report_error (fun resp ->
               print "status %d" resp.C.status;
               read_all (Option.get !r) (fun body -> print "body: %s" body)));
      C.close_body (Option.get !r);
      run c s;
      print "can take: %b" (C.can_take c);
      ask (i + 1))
  in
  ask 1;
  print "requests seen by the server: %d" !n

(* Interim responses, then the response, in pieces of a few bytes: the
   end of each head is found across reads. *)
let () =
  print "== interim responses, in pieces";
  let response =
    "HTTP/1.1 100 Continue\r\n\
     \r\n\
     HTTP/1.1 103 Early Hints\r\n\
     Link: </a>\r\n\
     \r\n\
     HTTP/1.1 200 OK\r\n\
     Content-Length: 5\r\n\
     \r\n\
     hello"
  in
  List.iter
    (fun piece ->
      let c = C.create () in
      let r = ref None in
      r :=
        Some
          (get c ~target:"/" ~on_error:report_error (fun resp ->
               read_all (Option.get !r) (fun body ->
                   print "pieces of %d bytes: status %d, body %s" piece
                     resp.C.status body)));
      C.close_body (Option.get !r);
      let rec write () =
        match C.next_write c with
        | `Write _ ->
            C.write_done c;
            write ()
        | `Yield | `Close -> ()
      in
      write ();
      let rec feed off =
        if off < String.length response then
          match C.next_read c with
          | `Read (buf, boff, len) ->
              let n = min (min piece len) (String.length response - off) in
              Bigstringaf.blit_from_string response ~src_off:off buf
                ~dst_off:boff ~len:n;
              C.read_done c n;
              feed (off + n)
          | `Yield | `Close ->
              print "pieces of %d bytes: stopped at %d" piece off
      in
      feed 0)
    [ 1; 2; 3; 5; 7; 1000 ]

(* A request body written in two parts, with flush. *)
let () =
  print "== a body in two parts";
  let s =
    Server.create (fun reqd ->
        let body = H.Reqd.request_body reqd in
        let b = Buffer.create 10 in
        let rec go () =
          H.Body.Reader.schedule_read body
            ~on_eof:(fun () -> respond reqd `OK ("got " ^ Buffer.contents b))
            ~on_read:(fun bs ~off ~len ->
              Buffer.add_string b (Bigstringaf.substring bs ~off ~len);
              go ())
        in
        go ())
  in
  let c = C.create () in
  let rr = ref None in
  let r =
    C.request c ~meth:"POST" ~target:"/upload"
      ~headers:[ ("Host", "example.test") ]
      ~length:(`Fixed 11L)
      ~on_response:(fun resp ->
        print "status %d" resp.C.status;
        read_all (Option.get !rr) (fun body -> print "body: %s" body))
      ~on_error:report_error
  in
  rr := Some r;
  C.write r "hello ";
  C.flush r (fun () -> print "flushed the first part");
  run c s;
  C.write r "world";
  C.close_body r;
  run c s;
  print "can take: %b" (C.can_take c)

(* An idle connection that the server closes: the client sees it. *)
let () =
  print "== the server closes an idle connection";
  let s = Server.create (fun reqd -> respond reqd `OK "") in
  let c = C.create () in
  C.set_on_change c (fun () ->
      print "change: closed %b, can take %b" (C.is_closed c) (C.can_take c));
  run c s;
  Server.close s;
  run c s;
  print "closed: %b" (C.is_closed c)

(* The server closes a reused connection when the request arrives,
   without a response. *)
let () =
  print "== closed before the response";
  let s = ref None in
  let n = ref 0 in
  let server =
    Server.create (fun reqd ->
        incr n;
        if !n = 1 then respond reqd `OK "first"
        else Server.close (Option.get !s))
  in
  s := Some server;
  let c = C.create () in
  let r = ref None in
  r :=
    Some
      (get c ~target:"/1" ~on_error:report_error (fun _ ->
           read_all (Option.get !r) (fun body -> print "body: %s" body)));
  C.close_body (Option.get !r);
  run c server;
  let r2 = get c ~target:"/2" ~on_error:report_error (fun _ -> ()) in
  C.close_body r2;
  run c server;
  print "sent: %b, closed: %b" (C.sent r2) (C.is_closed c)

(* A request made as the first one's response ends, within httpun's own call,
   before httpun knows that the connection closes: it waits behind the first
   one, and httpun does not report it. *)
let () =
  print "== closed with a request behind another one";
  let server =
    Server.create (fun reqd ->
        respond ~headers:[ ("Connection", "close") ] reqd `OK "first")
  in
  let c = C.create () in
  let r = ref None in
  r :=
    Some
      (get c ~target:"/1" ~on_error:report_error (fun _ ->
           read_all (Option.get !r) (fun body ->
               print "body: %s" body;
               let r2 =
                 get c ~target:"/2" ~on_error:report_error (fun _ -> ())
               in
               C.close_body r2)));
  C.close_body (Option.get !r);
  run c server;
  print "closed: %b" (C.is_closed c)

(* A write fails: its bytes may have left, so the request counts as sent;
   the error comes once the reading ends. *)
let () =
  print "== a write fails";
  let s = Server.create (fun reqd -> respond reqd `OK "") in
  let c = C.create () in
  run c s;
  let r = get c ~target:"/" ~on_error:report_error (fun _ -> ()) in
  C.close_body r;
  (match C.next_write c with
  | `Write _ -> C.write_failed c "broken pipe"
  | _ -> print "nothing to write?");
  print "sent: %b, can take: %b" (C.sent r) (C.can_take c);
  C.read_done c 0

(* The server answers before the body is written, then stops reading: the
   write fails, and the answer is read. *)
let () =
  print "== an early answer, then a failed write";
  let s = Server.create (fun reqd -> respond reqd `Unauthorized "no") in
  let c = C.create () in
  run c s;
  let rr = ref None in
  let r =
    C.request c ~meth:"PUT" ~target:"/upload"
      ~headers:[ ("Host", "example.test") ]
      ~length:(`Fixed 100_000L)
      ~on_response:(fun resp ->
        print "status %d" resp.C.status;
        read_all (Option.get !rr) (fun body -> print "body: %s" body))
      ~on_error:report_error
  in
  rr := Some r;
  (* The head goes out, and the server answers it. *)
  (match C.next_write c with
  | `Write strings ->
      List.iter (Server.input s) strings;
      C.write_done c
  | _ -> print "nothing to write?");
  C.write r (String.make 100_000 'x');
  C.close_body r;
  (match C.next_write c with
  | `Write _ -> C.write_failed c "broken pipe"
  | _ -> print "nothing to write?");
  run c s

(* The server answers before the body is written, then closes; the client's
   next write fails. The body is still read. *)
let () =
  print "== an early answer, then the server closes";
  let server = ref None in
  let s =
    Server.create (fun reqd ->
        respond reqd `Unauthorized "no";
        Server.close (Option.get !server))
  in
  server := Some s;
  let c = C.create () in
  run c s;
  let response = ref None in
  let r =
    C.request c ~meth:"PUT" ~target:"/upload"
      ~headers:[ ("Host", "example.test") ]
      ~length:(`Fixed 100_000L)
      ~on_response:(fun resp -> response := Some resp)
      ~on_error:report_error
  in
  run c s;
  (* The client goes on with the body: the socket fails. *)
  C.write r (String.make 1000 'x');
  (match C.next_write c with
  | `Write _ -> C.write_failed c "broken pipe"
  | _ -> print "nothing to write?");
  run c s;
  print "closed: %b" (C.is_closed c);
  match !response with
  | Some resp ->
      print "status %d" resp.C.status;
      read_all r (fun body -> print "body: %s" body)
  | None -> print "no response"

(* The server closes the connection before the request is written: the
   request was not sent. *)
let () =
  print "== closed before the request is written";
  let s = Server.create (fun reqd -> respond reqd `OK "") in
  let c = C.create () in
  run c s;
  let r = get c ~target:"/" ~on_error:report_error (fun _ -> ()) in
  C.close_body r;
  C.read_done c 0;
  print "sent: %b" (C.sent r)

(* A response body that is not read: the client stops reading. *)
let () =
  print "== back-pressure on a response body";
  let big = String.make 1_000_000 'x' in
  let s = Server.create (fun reqd -> respond reqd `OK big) in
  let c = C.create () in
  let r = ref None in
  let got = ref 0 in
  r := Some (get c ~target:"/big" (fun resp -> print "status %d" resp.C.status));
  C.close_body (Option.get !r);
  run c s;
  print "client stopped reading: %b"
    (match C.next_read c with `Yield -> true | _ -> false);
  print "the server still has bytes to send: %b" (Server.has_output s);
  let rec go () =
    C.read_body (Option.get !r)
      ~on_chunk:(fun data ->
        got := !got + String.length data;
        go ())
      ~on_eof:(fun () -> print "read %d bytes" !got)
  in
  go ();
  run ~max:100_000 c s;
  print "can take: %b" (C.can_take c)

(* Abort in the middle of a response body. *)
let () =
  print "== abort";
  let s =
    Server.create (fun reqd -> respond reqd `OK (String.make 100_000 'y'))
  in
  let c = C.create () in
  let r = ref None in
  r :=
    Some
      (get c ~target:"/" ~on_error:report_error (fun _ ->
           C.read_body (Option.get !r)
             ~on_chunk:(fun _ -> C.abort (Option.get !r))
             ~on_eof:(fun () -> print "eof")));
  C.close_body (Option.get !r);
  run c s;
  print "closed: %b, can take: %b" (C.is_closed c) (C.can_take c)

(* Connection: close in the response. *)
let () =
  print "== Connection: close";
  let s =
    Server.create (fun reqd ->
        respond ~headers:[ ("Connection", "close") ] reqd `OK "bye")
  in
  let c = C.create () in
  let r = ref None in
  r :=
    Some
      (get c ~target:"/" ~on_error:report_error (fun _ ->
           read_all (Option.get !r) (fun body -> print "body: %s" body)));
  C.close_body (Option.get !r);
  run c s;
  print "closed: %b, can take: %b" (C.is_closed c) (C.can_take c)

(* The same, just after the response, before the reading loop closes the
   connection: it takes no request, and says that it never will. *)
let () =
  print "== Connection: close, before the reading loop goes on";
  let state c = Printf.sprintf "%b, %b" (C.can_take c) (C.is_spent c) in
  let try_ headers =
    let s = Server.create (fun reqd -> respond ~headers reqd `OK "bye") in
    let c = C.create () in
    let r = ref None in
    r := Some (get c ~target:"/" (fun _ -> read_all (Option.get !r) ignore));
    C.close_body (Option.get !r);
    let during = state c in
    (match C.next_write c with
    | `Write strings ->
        List.iter (Server.input s) strings;
        C.write_done c
    | `Yield | `Close -> ());
    (match C.next_read c with
    | `Read (buf, off, len) ->
        let data = Server.take s len in
        Bigstringaf.blit_from_string data ~src_off:0 buf ~dst_off:off
          ~len:(String.length data);
        C.read_done c (String.length data)
    | `Yield | `Close -> ());
    print "can take, spent: during the request %s; after it %s" during (state c)
  in
  try_ [];
  try_ [ ("Connection", "close") ]

(* TLS *)

let ca, cert, key = (Certs.ca, Certs.cert, Certs.key)

let server_tls =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ cert ], key))
       ~alpn_protocols:[ "http/1.1" ] ())

let client_tls name =
  Result.get_ok
    (Tls.Config.client
       ~authenticator:
         (X509.Authenticator.chain_of_trust
            ~time:(fun () -> Some (Ptime_clock.now ()))
            [ ca ])
       ~peer_name:(Domain_name.host_exn (Domain_name.of_string_exn name))
       ~alpn_protocols:[ "http/1.1" ] ())

let () =
  print "== TLS";
  let s =
    Server.create ~tls:server_tls (fun reqd -> respond reqd `OK "secret")
  in
  let c = C.create ~tls:(client_tls "example.test") () in
  print "ready before the handshake: %b" (C.is_ready c);
  run c s;
  print "ready after it: %b (%s)" (C.is_ready c)
    (Option.value ~default:"no failure" (C.failure c));
  let r = ref None in
  r :=
    Some
      (get c ~target:"/" ~on_error:report_error (fun resp ->
           print "status %d" resp.C.status;
           read_all (Option.get !r) (fun body -> print "body: %s" body)));
  C.close_body (Option.get !r);
  run c s;
  print "can take: %b" (C.can_take c)

let () =
  print "== TLS, the wrong name";
  let s = Server.create ~tls:server_tls (fun reqd -> respond reqd `OK "") in
  let c = C.create ~tls:(client_tls "other.test") () in
  run c s;
  (* The message shows the certificate, whose dates change. *)
  let failure = Option.value ~default:"none" (C.failure c) in
  print "ready: %b, failure: %s" (C.is_ready c)
    (match String.index_opt failure '\n' with
    | Some i -> String.sub failure 0 i ^ " ..."
    | None -> failure)

let () =
  print "== TLS, a certificate that x509 cannot decode";
  (* A certificate whose CRL reason is 7, which RFC 5280 does not assign:
     the server's has 6, made 7 on the way, in TLS 1.2's clear
     Certificate message. x509 1.2.0 raises Not_found on it
     (mirleft/ocaml-x509#202). *)
  let key = X509.Private_key.generate `ED25519 in
  let cert =
    let now = Ptime_clock.now () in
    let span s = Option.get (Ptime.add_span now (Ptime.Span.of_int_s s)) in
    let csr =
      Result.get_ok (X509.Signing_request.create (Certs.dn "example.test") key)
    in
    Result.get_ok
      (X509.Signing_request.sign csr ~valid_from:(span (-3600))
         ~valid_until:(span 3600)
         ~extensions:
           X509.Extension.(singleton Reason (false, `Certificate_hold))
         key (Certs.dn "example.test"))
  in
  let tls =
    Result.get_ok
      (Tls.Config.server ~version:(`TLS_1_2, `TLS_1_2)
         ~certificates:(`Single ([ cert ], key))
         ~alpn_protocols:[ "http/1.1" ] ())
  in
  let s = Server.create ~tls (fun reqd -> respond reqd `OK "") in
  let c = C.create ~tls:(client_tls "example.test") () in
  let reason = "\x55\x1d\x15\x04\x03\x0a\x01" in
  let patch data =
    match Str.search_forward (Str.regexp_string (reason ^ "\x06")) data 0 with
    | i ->
        let b = Bytes.of_string data in
        Bytes.set b (i + String.length reason) '\x07';
        Bytes.to_string b
    | exception Not_found -> data
  in
  run ~patch c s;
  print "ready: %b, failure: %s" (C.is_ready c)
    (Option.value ~default:"none" (C.failure c))

(* Switching protocols *)

let upgrade_request c ~on_response ~on_error =
  C.request ~upgrade:true c ~meth:"GET" ~target:"/chat"
    ~headers:
      [
        ("Host", "example.test"); ("Connection", "Upgrade"); ("Upgrade", "test");
      ]
    ~length:`None ~on_response ~on_error

let after_head s =
  let rec go i =
    if i + 4 > String.length s then s
    else if String.sub s i 4 = "\r\n\r\n" then
      String.sub s (i + 4) (String.length s - i - 4)
    else go (i + 1)
  in
  go 0

(* The client asks to switch, gets the server's bytes in [pieces], then the
   end of the input; once switched, it writes "ping", and reads to the
   end. What it read, and what it wrote after its request. *)
let switched pieces =
  let c = C.create () in
  let log = Buffer.create 100 in
  let got = Buffer.create 100 in
  let r = ref None in
  let rec read_on () =
    C.read_body (Option.get !r)
      ~on_chunk:(fun s ->
        Buffer.add_string got s;
        read_on ())
      ~on_eof:(fun () ->
        Printf.bprintf log "read %S, then the end; " (Buffer.contents got))
  in
  r :=
    Some
      (upgrade_request c
         ~on_error:(fun e ->
           Printf.bprintf log "error: %s; " (C.error_to_string e))
         ~on_response:(fun resp ->
           Printf.bprintf log "%d, %s; " resp.C.status
             (String.concat ", "
                (List.map (fun (n, v) -> n ^ ": " ^ v) resp.C.headers));
           C.write (Option.get !r) "ping";
           C.flush (Option.get !r) (fun () -> Buffer.add_string log "flushed; ");
           read_on ()));
  C.close_body (Option.get !r);
  let out = Buffer.create 100 in
  let rec drain () =
    match C.next_write c with
    | `Write l ->
        List.iter (Buffer.add_string out) l;
        C.write_done c;
        drain ()
    | `Yield | `Close -> ()
  in
  let give p =
    (match C.next_read c with
    | `Read (buf, off, _) ->
        Bigstringaf.blit_from_string p ~src_off:0 buf ~dst_off:off
          ~len:(String.length p);
        C.read_done c (String.length p)
    | `Yield -> Buffer.add_string log "(not reading) "
    | `Close -> Buffer.add_string log "(closed) ");
    drain ()
  in
  drain ();
  List.iter give (List.filter (fun p -> p <> "") pieces);
  give "";
  Printf.bprintf log "wrote %S after the request"
    (after_head (Buffer.contents out));
  Buffer.contents log

let switch_response =
  "HTTP/1.1 101 Switching Protocols\r\n\
   Upgrade: test\r\n\
   Connection: Upgrade\r\n\
   \r\n"

(* What follows the 101 in the same read is the new protocol's, however the
   bytes are cut. *)
let () =
  print "== switching protocols, cut anywhere";
  let s = switch_response ^ "HTTP/1.1 200 OK\r\n\r\nhello" in
  let n = String.length s in
  let results = Hashtbl.create 4 in
  let note r = Hashtbl.replace results r () in
  for k = 0 to n do
    note (switched [ String.sub s 0 k; String.sub s k (n - k) ])
  done;
  note (switched (List.init n (fun i -> String.make 1 s.[i])));
  Hashtbl.iter (fun r () -> print "%s" r) results

let () =
  print "== an upgrade refused";
  let s =
    Server.create (fun reqd ->
        let req = H.Reqd.request reqd in
        respond reqd `Unauthorized
          (Printf.sprintf "no %s"
             (Option.get (H.Headers.get req.headers "upgrade"))))
  in
  let c = C.create () in
  run c s;
  let r = ref None in
  r :=
    Some
      (upgrade_request c ~on_error:report_error ~on_response:(fun resp ->
           print "status %d" resp.C.status;
           read_all (Option.get !r) (fun body -> print "body: %s" body)));
  C.close_body (Option.get !r);
  run c s;
  print "can take: %b" (C.can_take c)

(* Over ocaml-tls: the bytes go through the connection's TLS both ways, and
   closing sends close_notify. *)
let () =
  print "== switching protocols over TLS";
  let received = Buffer.create 100 in
  let switched = ref false in
  let s = ref None in
  s :=
    Some
      (Server.raw ~tls:server_tls (fun data ->
           Buffer.add_string received data;
           let srv = Option.get !s in
           if not !switched then (
             if
               after_head (Buffer.contents received) <> Buffer.contents received
             then (
               switched := true;
               Buffer.clear received;
               Server.send srv (switch_response ^ "hello")))
           else Server.send srv (String.uppercase_ascii data)));
  let s = Option.get !s in
  let c = C.create ~tls:(client_tls "example.test") () in
  run c s;
  let r = ref None in
  let got = Buffer.create 100 in
  let rec read_on () =
    C.read_body (Option.get !r)
      ~on_chunk:(fun d ->
        Buffer.add_string got d;
        read_on ())
      ~on_eof:(fun () -> print "the end")
  in
  r :=
    Some
      (upgrade_request c ~on_error:report_error ~on_response:(fun resp ->
           print "status %d" resp.C.status;
           C.write (Option.get !r) "ping";
           read_on ()));
  C.close_body (Option.get !r);
  run c s;
  print "read: %s" (Buffer.contents got);
  C.abort (Option.get !r);
  run c s;
  print "closed: %b, close_notify on the server: %b" (C.is_closed c)
    s.Server.close_notify

(* The 101 comes before the driver says that the request's head was
   written: those bytes are httpun's, and a flush of the new protocol's
   waits for its own. *)
let () =
  print "== switching protocols, with the request's write in flight";
  let c = C.create () in
  let r = ref None in
  r :=
    Some
      (upgrade_request c ~on_error:report_error ~on_response:(fun resp ->
           print "status %d" resp.C.status;
           C.write (Option.get !r) "ping";
           C.flush (Option.get !r) (fun () -> print "flushed")));
  C.close_body (Option.get !r);
  (match C.next_write c with
  | `Write _ -> print "the head, in flight"
  | `Yield | `Close -> print "nothing to write?");
  (match C.next_read c with
  | `Read (buf, off, _) ->
      Bigstringaf.blit_from_string switch_response ~src_off:0 buf ~dst_off:off
        ~len:(String.length switch_response);
      C.read_done c (String.length switch_response)
  | `Yield | `Close -> print "not reading?");
  print "the head written";
  C.write_done c;
  match C.next_write c with
  | `Write l ->
      print "then %s" (String.concat "" l);
      C.write_done c
  | `Yield | `Close -> print "nothing more to write?"

let () =
  print "== flush wakes on write_failed";
  let c = C.create () in
  let r =
    C.request c ~meth:"POST" ~target:"/up"
      ~headers:[ ("Host", "example.test") ]
      ~length:`Chunked
      ~on_response:(fun _ -> ())
      ~on_error:(fun _ -> ())
  in
  C.write r "hello";
  let flushed = ref 0 in
  C.flush r (fun () -> incr flushed);
  C.write_failed c "broken";
  C.flush r (fun () -> incr flushed);
  print "flushed callbacks: %d" !flushed

let () =
  print "== H2_tap preface and bounded control frames";
  let t = H2_tap.create ~preface:true ~max_block:16384 () in
  let before = H2_tap.in_progress t in
  let feed s = H2_tap.feed t s in
  ignore (feed "PRI ");
  let mid = H2_tap.in_progress t in
  ignore (feed "* HTTP/2.0\r\n\r\nSM\r\n\r\n");
  let after = H2_tap.in_progress t in
  (* Unknown frame type 0x0a emits Control_frame. *)
  let ev_unk = feed "\x00\x00\x00\x0a\x00\x00\x00\x00\x00" in
  (* PING ACK emits Ping_ack. *)
  let ev_ping_ack =
    feed "\x00\x00\x08\x06\x01\x00\x00\x00\x00\x01\x02\x03\x04\x05\x06\x07\x08"
  in
  (* Oversized RST_STREAM (len=100000) is skipped without unbounded buffering. *)
  let ev_rst = feed "\x01\x86\xa0\x03\x00\x00\x00\x00\x01" in
  print "preface in_progress: before=%b mid=%b after=%b" before mid after;
  print "unknown=%b ping_ack=%b oversized_rst=%d"
    (ev_unk = [ H2_tap.Control_frame ])
    (ev_ping_ack = [ H2_tap.Ping_ack ])
    (List.length ev_rst)
