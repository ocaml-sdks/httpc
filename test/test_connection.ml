(* Httpc.Connection against a server without I/O (Server), bytes moved by
   hand: requests reused on one connection, request bodies, back-pressure,
   a server that closes, errors that say whether the request left, TLS. *)

module C = Httpc.Connection
module H = Httpun

let print fmt = Printf.printf (fmt ^^ "\n%!")

(* Moves bytes both ways until nothing moves. [eof]: the client sees the
   end of the input once the server has closed and its bytes are read. *)
let run ?(max = 1000) c s =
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
            let data = Server.take s len in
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

(* The socket fails before the request is written. *)
let () =
  print "== the socket fails before the request is written";
  let s = Server.create (fun reqd -> respond reqd `OK "") in
  let c = C.create () in
  run c s;
  let r = get c ~target:"/" ~on_error:report_error (fun _ -> ()) in
  C.close_body r;
  (match C.next_write c with
  | `Write _ -> C.write_failed c "broken pipe"
  | _ -> print "nothing to write?");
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

(* TLS *)

let () = Mirage_crypto_rng_unix.use_default ()

(* A CA, and a certificate for [name] that it signs. *)
let certificates name =
  let dn cn =
    X509.Distinguished_name.
      [ Relative_distinguished_name.singleton (CN (Common_name.v cn)) ]
  in
  let now = Ptime_clock.now () in
  let valid_from = Option.get (Ptime.sub_span now (Ptime.Span.of_int_s 3600)) in
  let valid_until =
    Option.get (Ptime.add_span now (Ptime.Span.of_int_s 3600))
  in
  let sign ~extensions key subject ~issuer_key ~issuer =
    let csr = Result.get_ok (X509.Signing_request.create subject key) in
    Result.get_ok
      (X509.Signing_request.sign csr ~valid_from ~valid_until ~extensions
         issuer_key issuer)
  in
  let ca_key = X509.Private_key.generate `ED25519 in
  let ca =
    sign ca_key (dn "Test CA") ~issuer_key:ca_key ~issuer:(dn "Test CA")
      ~extensions:
        X509.Extension.(
          add Basic_constraints
            (true, (true, None))
            (singleton Key_usage (true, [ `Key_cert_sign ])))
  in
  let key = X509.Private_key.generate `ED25519 in
  let cert =
    sign key (dn name) ~issuer_key:ca_key ~issuer:(dn "Test CA")
      ~extensions:
        X509.Extension.(
          singleton Subject_alt_name
            (false, X509.General_name.(singleton DNS [ name ])))
  in
  (ca, cert, key)

let ca, cert, key = certificates "example.test"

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
