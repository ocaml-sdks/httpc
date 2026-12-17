open Httpc_test_support
(* Httpc.Connection over HTTP/2, against h2's server without I/O (Server),
   bytes moved by hand: streams at once, the server's limit, a stream
   reset by either side, GOAWAY, responses not read, ALPN. *)

module C = Httpc.Connection

let print fmt = Printf.printf (fmt ^^ "\n%!")

(* Moves bytes both ways until nothing moves. *)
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

let report_error e = print "error: %s" (C.error_to_string e)

let request ?(meth = "GET") ?(length = `Fixed 0L) ?(on_error = report_error) c
    ~target k =
  let r = ref None in
  r :=
    Some
      (C.request c ~meth ~target
         ~headers:[ ("Host", "example.test"); ("Connection", "keep-alive") ]
         ~length
         ~on_response:(fun resp -> k (Option.get !r) resp)
         ~on_error);
  Option.get !r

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

(* Prints the status and the body. *)
let show r (resp : C.response) =
  read_all r (fun body ->
      print "%d %s" resp.status
        (if String.length body > 40 then
           Printf.sprintf "(%d bytes)" (String.length body)
         else body))

let respond reqd status body =
  H2.Reqd.respond_with_string reqd
    (H2.Response.create
       ~headers:
         (H2.Headers.of_list
            [ ("content-length", string_of_int (String.length body)) ])
       status)
    body

let echo reqd =
  let req = H2.Reqd.request reqd in
  respond reqd `OK
    (Printf.sprintf "%s %s, authority %s"
       (H2.Method.to_string req.meth)
       req.target
       (Option.value ~default:"none" (H2.Headers.get req.headers ":authority")))

let h2_server ?max_concurrent h2 =
  Server.create ?max_concurrent ~h2 (fun _ -> assert false)

let state c =
  print "ready: %b, capacity: %d, active: %d, going away: %b" (C.is_ready c)
    (C.capacity c) (C.active c) (C.is_going_away c)

let () =
  print "== three streams at once";
  let s = h2_server echo in
  let c = C.create ~protocol:`Http2 () in
  print "ready before the server's SETTINGS: %b" (C.is_ready c);
  run c s;
  state c;
  let rs =
    List.map
      (fun target ->
        let r = request c ~target show in
        C.close_body r;
        r)
      [ "/a"; "/b"; "/c" ]
  in
  state c;
  run c s;
  ignore rs;
  state c

let () =
  print "== the server's limit";
  let pending = ref [] in
  let s =
    h2_server ~max_concurrent:2 (fun reqd -> pending := reqd :: !pending)
  in
  let c = C.create ~protocol:`Http2 () in
  run c s;
  state c;
  List.iter (fun target -> C.close_body (request c ~target show)) [ "/1"; "/2" ];
  run c s;
  state c;
  List.iter (fun reqd -> respond reqd `OK "done") (List.rev !pending);
  pending := [];
  run c s;
  state c

let () =
  print "== a stream reset by the client";
  let pending = ref [] in
  let s =
    h2_server (fun reqd ->
        pending := ((H2.Reqd.request reqd).target, reqd) :: !pending)
  in
  let c = C.create ~protocol:`Http2 () in
  run c s;
  let first = request c ~target:"/first" show in
  C.close_body first;
  C.close_body (request c ~target:"/second" show);
  run c s;
  C.abort first;
  run c s;
  respond (List.assoc "/second" !pending) `OK "second, answered";
  run c s;
  state c

let () =
  print "== a body not read does not hold back another stream";
  let s =
    h2_server (fun reqd ->
        match (H2.Reqd.request reqd).target with
        | "/big" -> respond reqd `OK (String.make (6 * 1024 * 1024) 'x')
        | _ -> respond reqd `OK "small")
  in
  let c = C.create ~protocol:`Http2 () in
  run c s;
  let big = ref None in
  C.close_body
    (request c ~target:"/big" (fun r resp ->
         print "big: %d, not read" resp.status;
         big := Some r));
  run c s;
  C.close_body (request c ~target:"/small" show);
  run c s;
  print "now reading the big one";
  show (Option.get !big) { status = 200; headers = [] };
  run c s;
  state c

let () =
  print "== GOAWAY: the stream in progress goes on";
  let pending = ref [] in
  let s = h2_server (fun reqd -> pending := reqd :: !pending) in
  let c = C.create ~protocol:`Http2 () in
  run c s;
  C.close_body (request c ~target:"/slow" show);
  run c s;
  (* h2's server closes the connection on [shutdown]: the frame is
     injected. *)
  Server.inject s (Server.goaway ~last:1 ~code:0);
  run c s;
  state c;
  List.iter (fun reqd -> respond reqd `OK "answered after GOAWAY") !pending;
  run c s;
  state c

(* The server's frames are injected: h2's server does not refuse a stream
   it has taken. *)
let () =
  print "== a stream refused by the server";
  let s = ref None in
  let server =
    h2_server (fun reqd ->
        match (H2.Reqd.request reqd).target with
        | "/refused" ->
            Server.inject (Option.get !s)
              (Server.rst_stream ~stream:3 ~code:7 (* REFUSED_STREAM *))
        | _ -> respond reqd `OK "taken")
  in
  s := Some server;
  let c = C.create ~protocol:`Http2 () in
  run c server;
  C.close_body (request c ~target:"/taken" show);
  let r =
    request c ~target:"/refused"
      ~on_error:(fun e ->
        print "error: %s (sent: %b)" (C.error_to_string e) e.C.sent)
      show
  in
  C.close_body r;
  run c server;
  print "sent: %b" (C.sent r);
  state c

let () =
  print "== an early answer, then RST_STREAM NO_ERROR";
  let s = ref None in
  let server =
    h2_server (fun reqd ->
        respond reqd `Unauthorized "no";
        Server.inject (Option.get !s) (Server.rst_stream ~stream:1 ~code:0))
  in
  s := Some server;
  let c = C.create ~protocol:`Http2 () in
  run c server;
  let flushed = ref false in
  let r = request c ~meth:"PUT" ~length:(`Fixed 100_000L) ~target:"/up" show in
  C.write r (String.make 1000 'x');
  C.flush r (fun () -> flushed := true);
  run c server;
  print "flushed: %b" !flushed;
  state c

let () =
  print "== RST_STREAM NO_ERROR before the response's end";
  let s = ref None in
  let server =
    h2_server (fun reqd ->
        let body =
          H2.Reqd.respond_with_streaming reqd (H2.Response.create `OK)
        in
        H2.Body.Writer.write_string body "the beginning";
        H2.Body.Writer.flush body (fun _ ->
            Server.inject (Option.get !s) (Server.rst_stream ~stream:1 ~code:0)))
  in
  s := Some server;
  let c = C.create ~protocol:`Http2 () in
  run c server;
  C.close_body (request c ~target:"/cut" show);
  run c server;
  state c

(* h2 reads a body in place: a chunk that comes while a read waits is a
   slice of the bytes read, which must stay as they are while the caller
   holds it, whatever comes meanwhile, on its stream or another. *)
let () =
  print "== a chunk kept while more comes, on two streams";
  let writers = Hashtbl.create 2 in
  let s =
    h2_server (fun reqd ->
        Hashtbl.replace writers (H2.Reqd.request reqd).target
          (H2.Reqd.respond_with_streaming reqd (H2.Response.create `OK)))
  in
  let c = C.create ~protocol:`Http2 () in
  run c s;
  let send target data =
    let w = Hashtbl.find writers target in
    H2.Body.Writer.write_string w data;
    H2.Body.Writer.flush w ignore
  in
  let kept = ref None in
  let a =
    request c ~target:"/a" (fun r _ ->
        C.read_body_slice r
          ~on_chunk:(fun buf ~off ~len -> kept := Some (buf, off, len))
          ~on_eof:(fun () -> print "no chunk"))
  in
  let b = request c ~target:"/b" (fun _ _ -> ()) in
  C.close_body a;
  C.close_body b;
  run c s;
  let first = String.make 1000 'a' in
  send "/a" first;
  run c s;
  let rest_a =
    String.concat "" (List.init 8 (fun i -> String.make 10000 "bcdefghi".[i]))
  and rest_b = String.make 80000 'z' in
  String.iteri
    (fun i _ ->
      if i mod 10000 = 0 then (
        send "/a" (String.sub rest_a i 10000);
        send "/b" (String.sub rest_b i 10000)))
    rest_a;
  H2.Body.Writer.close (Hashtbl.find writers "/a");
  H2.Body.Writer.close (Hashtbl.find writers "/b");
  run c s;
  (match !kept with
  | Some (buf, off, len) ->
      print "the chunk kept: %s"
        (if Bigstringaf.substring buf ~off ~len = first then "as sent"
         else "changed")
  | None -> print "no chunk kept");
  let check name r expected =
    read_all r (fun body ->
        print "the rest of %s: %d bytes, %s" name (String.length body)
          (if body = expected then "as sent" else "changed"))
  in
  check "/a" a rest_a;
  check "/b" b rest_b;
  run c s;
  state c

let () =
  print "== the server closes the connection";
  let s = h2_server (fun _ -> ()) in
  let c = C.create ~protocol:`Http2 () in
  run c s;
  let r = request c ~target:"/never" show in
  C.close_body r;
  run c s;
  Server.close s;
  run c s;
  print "closed: %b" (C.is_closed c)

(* ALPN *)

let ca = Certs.ca

let server_tls protocols =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:protocols ())

let client_tls protocols =
  Result.get_ok
    (Tls.Config.client
       ~authenticator:
         (X509.Authenticator.chain_of_trust
            ~time:(fun () -> Some (Ptime_clock.now ()))
            [ ca ])
       ~peer_name:
         (Domain_name.host_exn (Domain_name.of_string_exn "example.test"))
       ~alpn_protocols:protocols ())

let () =
  List.iter
    (fun (name, server_protocols, client_protocols) ->
      print "== ALPN: %s" name;
      let s =
        Server.create ~tls:(server_tls server_protocols) ~h2:echo (fun reqd ->
            Httpun.Reqd.respond_with_string reqd
              (Httpun.Response.create
                 ~headers:(Httpun.Headers.of_list [ ("Content-Length", "8") ])
                 `OK)
              "http/1.1")
      in
      let c = C.create ~tls:(client_tls client_protocols) () in
      run c s;
      print "protocol: %s"
        (match C.protocol c with
        | Some `Http1 -> "HTTP/1.1"
        | Some `Http2 -> "HTTP/2"
        | None -> "none");
      C.close_body (request c ~target:"/alpn" show);
      run c s)
    [
      ("both offer h2", [ "h2"; "http/1.1" ], [ "h2"; "http/1.1" ]);
      ("the server takes only http/1.1", [ "http/1.1" ], [ "h2"; "http/1.1" ]);
      ("the client offers only http/1.1", [ "h2"; "http/1.1" ], [ "http/1.1" ]);
    ]
