open Httpc_test_support
(* Httpc.Client against servers that send what they want: broken, hostile
   or endless responses, over HTTP/1.1 and HTTP/2. Each case prints what
   the client made of it, and how much it read; in every case the request
   must end, no exception may escape, and once idle no connection or timer
   may be left. The last part damages valid responses at random. *)

module C = Httpc.Client
module Client = C.Make (Vrun)

let print fmt = Printf.printf (fmt ^^ "\n%!")
let ( let* ) = Vrun.bind

(* HTTP/2 frames *)

let frame = Server.frame
let settings = frame ~typ:4 ~flags:0 ~stream:0 ""
let settings_ack = frame ~typ:4 ~flags:1 ~stream:0 ""

(* A header block: [:status] from the static table, the others literal. *)
let block status headers =
  let lit s = String.make 1 (Char.chr (String.length s)) ^ s in
  String.concat ""
    ((match status with
     | 200 -> "\x88"
     | 404 -> "\x8d"
     | n -> "\x08" ^ lit (string_of_int n))
    :: List.map (fun (k, v) -> "\x00" ^ lit k ^ lit v) headers)

let headers ?(end_stream = false) ?(end_headers = true) ~stream b =
  frame ~typ:1
    ~flags:((if end_stream then 1 else 0) lor if end_headers then 4 else 0)
    ~stream b

let data ?(end_stream = true) ~stream s =
  frame ~typ:0 ~flags:(if end_stream then 1 else 0) ~stream s

(* A block of trailers: literal fields, without [:status]. *)
let tblock fields =
  let lit s = String.make 1 (Char.chr (String.length s)) ^ s in
  String.concat "" (List.map (fun (k, v) -> "\x00" ^ lit k ^ lit v) fields)

let continuation ?(end_headers = false) ~stream b =
  frame ~typ:9 ~flags:(if end_headers then 4 else 0) ~stream b

let ok2 ~stream =
  headers ~stream (block 200 [ ("content-length", "2") ]) ^ data ~stream "ok"

(* The requests seen in what the client sent, HTTP/1.1 heads or HTTP/2
   HEADERS frames with their stream, the payloads of the PINGs, and how
   many bytes were looked at: the rest is incomplete. *)
(* When set, the client's HTTP/2 frames on streams other than 0, as
   "type/flags", flag 1 being END_STREAM. *)
let frame_log = ref None

(* The sizes of the HEADERS frames that the client sends, when [Some]. *)
let headers_sizes = ref None

let requests_in ~h2 input =
  if not h2 then
    let rec heads i acc =
      match Str.search_forward (Str.regexp_string "\r\n\r\n") input i with
      | j -> heads (j + 4) (0 :: acc)
      | exception Not_found -> (List.rev acc, [], i)
    in
    heads 0 []
  else
    let rec frames off acc pings =
      if off + 9 > String.length input then (List.rev acc, List.rev pings, off)
      else
        let len =
          (Char.code input.[off] lsl 16)
          lor (Char.code input.[off + 1] lsl 8)
          lor Char.code input.[off + 2]
        in
        if off + 9 + len > String.length input then
          (List.rev acc, List.rev pings, off)
        else
          let typ = Char.code input.[off + 3] in
          let ack = Char.code input.[off + 4] land 1 = 1 in
          let pings =
            if typ = 6 && not ack then String.sub input (off + 9) len :: pings
            else pings
          in
          let stream =
            Int32.to_int (String.get_int32_be input (off + 5)) land 0x7FFFFFFF
          in
          (match !frame_log with
          | Some log when stream <> 0 ->
              let kind =
                if typ = 0 then "DATA"
                else if typ = 1 then "HEADERS"
                else string_of_int typ
              in
              Buffer.add_string log
                (Printf.sprintf " %s/%d" kind (Char.code input.[off + 4]))
          | _ -> ());
          (match !headers_sizes with
          | Some l when typ = 1 -> l := len :: !l
          | _ -> ());
          let acc = if typ = 1 then stream :: acc else acc in
          frames (off + 9 + len) acc pings
    in
    frames 0 [] []

(* Each request on a connection calls [respond server ~stream ~n], [n]
   counting the requests from 1. With [pong], PINGs are answered. *)
let host ?(pong = false) ~h2 ~greet respond =
  let conns = ref 0 in
  Vrun.hosts :=
    fun _ ->
      incr conns;
      let conn = !conns in
      Vrun.Serve
        (fun () ->
          (* The bytes not looked at yet, after the HTTP/2 preface. *)
          let seen = ref 0
          and input = ref ""
          and skip = ref (if h2 then 24 else 0) in
          let greeted = ref false in
          let rec server =
            lazy
              (Server.raw ~h2 (fun s ->
                   let s =
                     let k = min !skip (String.length s) in
                     skip := !skip - k;
                     String.sub s k (String.length s - k)
                   in
                   input := !input ^ s;
                   if not !greeted then (
                     greeted := true;
                     Server.send (Lazy.force server) greet);
                   let reqs, pings, used = requests_in ~h2 !input in
                   if pong then
                     List.iter
                       (fun p ->
                         Server.send (Lazy.force server)
                           (frame ~typ:6 ~flags:1 ~stream:0 p))
                       pings;
                   input := String.sub !input used (String.length !input - used);
                   List.iter
                     (fun stream ->
                       incr seen;
                       let stream = if h2 then stream else (2 * !seen) - 1 in
                       respond (Lazy.force server) ~conn ~stream ~n:!seen)
                     reqs))
          in
          Lazy.force server)

let failed = ref 0

let check what ok =
  if not ok then (
    incr failed;
    print "  FAILED: %s" what)

(* What the caller may get as a header, checked on every response: a name
   made of a token's characters (or HTTP/2's [:status]), a value without
   control characters but tabs. Written apart from the library's own
   check. *)
let well_formed (n, v) =
  let tchar c =
    (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || String.contains "!#$%&'*+-.^_`|~" c
  in
  (n = ":status" || (n <> "" && String.for_all tchar n))
  && String.for_all
       (fun c -> c = '\t' || (Char.code c >= 0x20 && Char.code c <> 0x7f))
       v

let check_headers headers =
  List.iter
    (fun (n, v) ->
      check
        (Printf.sprintf "a header delivered: %S: %S" n v)
        (well_formed (n, v)))
    headers

(* Sends [requests] GETs one after the other, and prints what came. *)
let run_case ?(h2 = false) ?greet ?(requests = 1) ?(timeout = 5.)
    ?(deadline = 3.) ?(quiet = false) ?tls ?(config = Fun.id) ?(https = h2)
    ?(meth = `GET) ?(headers = []) ?(body = (Client.Empty : Client.body)) name
    respond =
  if not quiet then print "== %s%s" name (if h2 then " (HTTP/2)" else "");
  Vrun.reset ();
  let tls =
    match tls with Some t -> t | None -> if h2 then C.Runner_tls else No_tls
  in
  let client = Client.create ~tls ~config:(config C.default_config) () in
  let greet =
    match greet with
    | Some g -> g
    | None -> if h2 then settings ^ settings_ack else ""
  in
  host ~h2 ~greet respond;
  let url = (if https then "https" else "http") ^ "://example.test/" in
  let outcomes = ref [] in
  let one () =
    let* r = Client.send client ~timeout { meth; url; headers; body } in
    match r with
    | Error e -> Vrun.return ("error: " ^ C.error_to_string e)
    | Ok resp -> (
        check_headers resp.headers;
        let* b = Client.Body.to_string resp.body in
        match b with
        | Ok b ->
            let trailers = Client.Body.trailers resp.body in
            check_headers trailers;
            Vrun.return
              (Printf.sprintf "%d, %d bytes%s%s" resp.status (String.length b)
                 (if String.length b <= 16 then Printf.sprintf " %S" b else "")
                 (if trailers = [] then ""
                  else
                    Printf.sprintf ", trailers %s"
                      (String.concat ", "
                         (List.map
                            (fun (n, v) ->
                              if String.length v <= 16 then
                                Printf.sprintf "%s: %S" n v
                              else
                                Printf.sprintf "%s: (%d bytes)" n
                                  (String.length v))
                            trailers))))
        | Error e ->
            Vrun.return
              (Printf.sprintf "%d, body: %s" resp.status (C.error_to_string e)))
  in
  (* A body may last until the connection closes, which these servers may
     never do: the caller's deadline, 3 s by default, ends it. *)
  let one () =
    let p = one () in
    let stop = Vrun.timer () deadline (fun () -> Vrun.cancel p) in
    let* o =
      Vrun.catch
        (fun () -> p)
        (function
          | Vrun.Cancelled -> Vrun.return "cancelled at the deadline"
          | e -> Vrun.fail e)
    in
    stop ();
    Vrun.return o
  in
  let rec all k =
    if k = 0 then Vrun.return ()
    else
      let* o = one () in
      outcomes := o :: !outcomes;
      all (k - 1)
  in
  (match Vrun.run ~max_time:3600. (fun () -> all requests) with
  | () -> ()
  | exception e ->
      check (Printf.sprintf "the run failed: %s" (Printexc.to_string e)) false);
  let took =
    List.fold_left (fun n s -> n + s.Vrun.server.Server.sent) 0 !Vrun.sockets
  in
  (match Vrun.settle ~d:100. () with
  | () -> ()
  | exception e ->
      check (Printf.sprintf "settling failed: %s" (Printexc.to_string e)) false);
  let open_ = List.filter (fun s -> not s.Vrun.closed) !Vrun.sockets in
  check "connections closed once idle" (open_ = []);
  check "no timer left" (!Vrun.timers = []);
  let outcomes = List.rev !outcomes in
  if not quiet then (
    List.iter (fun o -> print "  %s" o) outcomes;
    print "  read %d bytes, at %gs" took (Vrun.now () -. 100.));
  outcomes

let case ?h2 ?greet ?requests ?timeout ?deadline ?tls ?config ?https ?meth
    ?headers ?body name respond =
  ignore
    (run_case ?h2 ?greet ?requests ?timeout ?deadline ?tls ?config ?https ?meth
       ?headers ?body name respond
      : string list)

(* Sends [chunk] every 10 ms, for ever (until the client closes). *)
let endless server chunk =
  let closed () =
    server.Server.out_closed
    || List.exists
         (fun so -> so.Vrun.server == server && so.Vrun.closed)
         !Vrun.sockets
  in
  let rec go () =
    if not (closed ()) then (
      Server.send server chunk;
      Vrun.after 0.01 go)
  in
  go ()

let ok1 = "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok"

let () =
  (* HTTP/1.1 *)
  case "a valid response, for reference" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s ok1);
  case "garbage" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s "\x00\xff garbage \r\n\r\n";
      Server.close s);
  case "a status line, then the connection closes"
    (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s "HTTP/1.1 200 OK\r\n";
      Server.close s);
  case "headers that never end" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s "HTTP/1.1 200 OK\r\n";
      endless s (String.concat "" (List.init 512 (fun _ -> "X-a: b\r\n"))));
  case "one header line that never ends" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s "HTTP/1.1 200 OK\r\nX-a: ";
      endless s (String.make 1024 'a'));
  case "a status line that never ends" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s "HTTP/1.1 200 ";
      endless s (String.make 1024 'a'));
  case "100 Continue, then the response" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 100 Continue\r\n\
         \r\n\
         HTTP/1.1 103 Early Hints\r\n\
         Link: </a>\r\n\
         \r\n\
         HTTP/1.1 200 OK\r\n\
         Content-Length: 2\r\n\
         \r\n\
         ok");
  case "an empty line of bare LFs, then a header that never ends"
    (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s "HTTP/1.1 200 OK\r\nX-a: b\n\n";
      endless s (String.make 4096 'b'));
  case "100 Continue, for ever" (fun s ~conn:_ ~stream:_ ~n:_ ->
      endless s "HTTP/1.1 100 Continue\r\n\r\n");
  case "a negative Content-Length" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s "HTTP/1.1 200 OK\r\nContent-Length: -1\r\n\r\nok");
  case "a Content-Length too large for an integer"
    (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\nContent-Length: 99999999999999999999999\r\n\r\nok");
  case "a Content-Length in hexadecimal" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s "HTTP/1.1 200 OK\r\nContent-Length: 0x2\r\n\r\nok");
  case "a header value with a bare LF" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\n\
         X-a: b\n\
         Set-Cookie: c=d\r\n\
         Content-Length: 2\r\n\
         \r\n\
         ok");
  case "a header value with a NUL" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\nX-a: b\x00c\r\nContent-Length: 2\r\n\r\nok");
  case "an empty header name" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s "HTTP/1.1 200 OK\r\n: b\r\nContent-Length: 2\r\n\r\nok");
  case "a header name with a control character" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\nX\x01a: b\r\nContent-Length: 2\r\n\r\nok");
  case "a header value with bytes from 0x80, allowed"
    (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\nX-a: caf\xc3\xa9\r\nContent-Length: 2\r\n\r\nok");
  case "two Content-Lengths that differ" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nContent-Length: 5\r\n\r\nok");
  case "a status code of one digit" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s "HTTP/1.1 2 OK\r\nContent-Length: 2\r\n\r\nok");
  case "a chunk size too large for an integer" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\n\
         Transfer-Encoding: chunked\r\n\
         \r\n\
         fffffffffffffffffffffff\r\n\
         ok");
  case "chunk extensions and a trailer section, allowed"
    (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\n\
         Transfer-Encoding: chunked\r\n\
         \r\n\
         1;a=b\r\n\
         o\r\n\
         1 ; c=\"d e\"\r\n\
         k\r\n\
         0;f\r\n\
         X-a: 1\r\n\
         X-b: 2\r\n\
         \r\n");
  case "a chunk extension that never ends" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n2;x=";
      endless s (String.make 1024 'a'));
  case "trailers that never end" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n2\r\nok\r\n0\r\n";
      (* 1 KiB at a time: httpun takes 64 KiB of trailers. *)
      endless s (String.concat "" (List.init 128 (fun _ -> "X-a: b\r\n"))));
  case "a trailer line that never ends" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\n\
         Transfer-Encoding: chunked\r\n\
         \r\n\
         2\r\n\
         ok\r\n\
         0\r\n\
         X-a: ";
      endless s (String.make 1024 'a'));
  case "empty chunks, for ever" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n1\r\nx\r\n";
      endless s "0;x\r\n");
  case ~requests:2 "more bytes than Content-Length, then a second request"
    (fun s ~conn ~stream:_ ~n ->
      if n = 1 then
        (* A second response, for no request, after the first. *)
        Server.send s
          (Printf.sprintf "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nc%d%s"
             conn "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nextra")
      else
        Server.send s
          (Printf.sprintf "HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\nconn %d"
             conn));
  (* The whole response comes in one read, and its body is read before the
     client's loop looks at the connection again. *)
  let chunked = "Transfer-Encoding: chunked\r\n\r\n2\r\nok\r\n0\r\n\r\n" in
  case ~requests:3 "Connection: close and a chunked body, then other requests"
    (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s ("HTTP/1.1 200 OK\r\nConnection: close\r\n" ^ chunked));
  case ~requests:3 "Connection: close and a longer body, then other requests"
    (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        ("HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Length: 20000\r\n\r\n"
       ^ String.make 20000 'x'));
  case ~requests:3 "HTTP/1.0 and a longer body, then other requests"
    (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        ("HTTP/1.0 200 OK\r\nContent-Length: 20000\r\n\r\n"
       ^ String.make 20000 'x'));
  case ~requests:3 "the caller's Connection: close, and a chunked body"
    ~headers:[ ("Connection", "close") ]
    (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s ("HTTP/1.1 200 OK\r\n" ^ chunked));
  case ~requests:3 "a second response after a chunked body"
    (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        ("HTTP/1.1 200 OK\r\n" ^ chunked
       ^ "HTTP/1.1 200 OK\r\nContent-Length: 4\r\n\r\nevil"));
  case ~requests:3 "a few bytes after a chunked body"
    (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s ("HTTP/1.1 200 OK\r\n" ^ chunked ^ "HT"));
  (* The second attempt, on a new connection, still has the time to wait for
     its place that the first one did not use. *)
  case ~requests:2 "queue_timeout, a kept connection that closes after it"
    ~config:(fun c -> { c with queue_timeout = 1. })
    (fun s ~conn ~stream:_ ~n ->
      if conn = 1 && n = 2 then Vrun.after 1.5 (fun () -> Server.close s)
      else Server.send s ok1);
  case ~requests:2 "a response before the request, then the request"
    (fun s ~conn ~stream:_ ~n ->
      Server.send s
        (Printf.sprintf "HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\nconn %d"
           conn);
      if n = 1 then
        Server.send s "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nearly");
  (* HTTP/2: the server's SETTINGS come first, unless [greet] says
     otherwise. *)
  case ~h2:true "a valid response, for reference" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s (ok2 ~stream));
  case ~h2:true "a header value with CR and LF" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream
           (block 200 [ ("x-a", "b\r\nx-b: c"); ("content-length", "2") ])
        ^ data ~stream "ok"));
  case ~h2:true "an empty HEADERS frame, the block in a CONTINUATION frame"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~end_headers:false ~stream ""
        ^ continuation ~end_headers:true ~stream
            (block 200 [ ("content-length", "2") ])
        ^ data ~stream "ok"));
  case ~h2:true "a PING on a stream, then the response, in one write"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s (frame ~typ:6 ~flags:0 ~stream:1 "12345678" ^ ok2 ~stream));
  case ~h2:true "a :status of one digit" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 2 [ ("content-length", "2") ])
        ^ data ~stream "ok"));
  case ~h2:true "a HEADER_TABLE_SIZE of 0xffffffff"
    ~greet:
      (frame ~typ:4 ~flags:0 ~stream:0 "\x00\x01\xff\xff\xff\xff" ^ settings_ack)
    (fun s ~conn:_ ~stream ~n:_ -> Server.send s (ok2 ~stream));
  case ~h2:true "a DATA frame after the response, in the same write"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s (ok2 ~stream ^ data ~stream "late"));
  case ~h2:true "a HEADERS frame after the response, in the same write"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (ok2 ~stream ^ headers ~end_stream:true ~stream (block 200 [])));
  case ~h2:true "a whole response, then the end of the connection"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s (ok2 ~stream);
      Server.close s);
  case ~h2:true "a header name that is not a token"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [ ("x-{", "1"); ("content-length", "2") ])
        ^ data ~stream "ok"));
  case ~h2:true "a Content-Length in hexadecimal" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [ ("content-length", "0x2") ])
        ^ data ~stream "ok"));
  case ~h2:true "a body shorter than its Content-Length"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [ ("content-length", "5") ])
        ^ data ~stream "ok"));
  case ~h2:true ~meth:`HEAD "HEAD: a Content-Length without a body, allowed"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~end_stream:true ~stream
           (block 200 [ ("content-length", "5") ])));
  case ~h2:true "garbage instead of SETTINGS"
    ~greet:"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok"
    (fun _ ~conn:_ ~stream:_ ~n:_ -> ());
  case ~h2:true "an invalid setting (ENABLE_PUSH = 2)"
    ~greet:(frame ~typ:4 ~flags:0 ~stream:0 "\x00\x02\x00\x00\x00\x02")
    (fun s ~conn:_ ~stream ~n:_ -> Server.send s (ok2 ~stream));
  case ~h2:true "no streams allowed (MAX_CONCURRENT_STREAMS = 0)"
    ~greet:
      (frame ~typ:4 ~flags:0 ~stream:0 "\x00\x03\x00\x00\x00\x00" ^ settings_ack)
    (fun s ~conn:_ ~stream ~n:_ -> Server.send s (ok2 ~stream));
  case ~h2:true "no streams allowed, with a limit on the wait"
    ~config:(fun c -> { c with queue_timeout = 1. })
    ~greet:
      (frame ~typ:4 ~flags:0 ~stream:0 "\x00\x03\x00\x00\x00\x00" ^ settings_ack)
    (fun s ~conn:_ ~stream ~n:_ -> Server.send s (ok2 ~stream));
  let no_window =
    frame ~typ:4 ~flags:0 ~stream:0 "\x00\x04\x00\x00\x00\x00" ^ settings_ack
  in
  case ~h2:true "no window for a POST's body (INITIAL_WINDOW_SIZE = 0)"
    ~greet:no_window ~meth:`POST ~body:(String "hello") ~timeout:1.
    (fun _ ~conn:_ ~stream:_ ~n:_ -> ());
  case ~h2:true "no window for a POST's body, and an answer at once"
    ~greet:no_window ~meth:`POST ~body:(String "hello")
    (fun s ~conn:_ ~stream ~n:_ -> Server.send s (ok2 ~stream));
  let unknown ~stream = frame ~typ:0xfa ~flags:0 ~stream "whatever" in
  case ~h2:true "frames of an unknown type"
    ~greet:(settings ^ unknown ~stream:0 ^ settings_ack)
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (unknown ~stream
        ^ headers ~stream (block 200 [ ("content-length", "2") ])
        ^ unknown ~stream ^ data ~stream "ok"));
  case ~h2:true "a frame of an unknown type inside a header block"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~end_headers:false ~stream (block 200 [])
        ^ unknown ~stream
        ^ continuation ~end_headers:true ~stream ""));
  (* An index that overflows to a negative number: h2's decoder used to raise
     out of [read]. *)
  case ~h2:true "an HPACK integer too long" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~end_stream:true ~stream
           ("\xff" ^ String.make 8 '\xff' ^ "\x40")));
  case ~h2:true "CONTINUATION frames, for ever" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s (headers ~end_headers:false ~stream (block 200 []));
      endless s
        (String.concat ""
           (List.init 16 (fun _ ->
                continuation ~stream (block 200 [ ("x-a", String.make 64 'b') ])))));
  case ~h2:true "a header block larger than a frame"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream
           (block 200
              (List.init 400 (fun i ->
                   (Printf.sprintf "x-%d" i, String.make 100 'b'))))));
  case ~h2:true "a header of 4 KiB, then 16,000 references to it"
    (fun s ~conn:_ ~stream ~n:_ ->
      (* A literal header added to the table, then indexed references to
         it: the table's first entry is index 62. *)
      let v = String.make 4000 'b' in
      let block =
        "\x88\x40\x03x-a"
        ^ String.make 1 (Char.chr 0x7f)
        (* 4000 - 127 = 3873, as an HPACK integer *)
        ^ "\xa1\x1e"
        ^ v ^ String.make 16000 '\xbe'
      in
      let rec frames off =
        if off >= String.length block then ""
        else
          let k = min 16000 (String.length block - off) in
          let chunk = String.sub block off k in
          let last = off + k >= String.length block in
          (if off = 0 then
             headers ~end_headers:last ~end_stream:true ~stream chunk
           else continuation ~end_headers:last ~stream chunk)
          ^ frames (off + k)
      in
      Server.send s (frames 0));
  case ~h2:true "100 Continue and 103 Early Hints, then the response"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream "\x08\x03100"
        ^ headers ~stream "\x08\x03103"
        ^ ok2 ~stream));
  case ~h2:true "PINGs, for ever" (fun s ~conn:_ ~stream:_ ~n:_ ->
      endless s
        (String.concat ""
           (List.init 64 (fun _ -> frame ~typ:6 ~flags:0 ~stream:0 "12345678"))));
  case ~h2:true "SETTINGS, for ever" (fun s ~conn:_ ~stream:_ ~n:_ ->
      endless s (String.concat "" (List.init 64 (fun _ -> settings))));
  case ~h2:true "empty DATA frames, for ever" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s (headers ~stream (block 200 []));
      endless s
        (String.concat ""
           (List.init 64 (fun _ -> data ~end_stream:false ~stream ""))));
  case ~h2:true "a window that overflows" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (frame ~typ:8 ~flags:0 ~stream:0 "\x7f\xff\xff\xff"
        ^ frame ~typ:8 ~flags:0 ~stream:0 "\x7f\xff\xff\xff"
        ^ ok2 ~stream));
  case ~h2:true "DATA for a stream not opened" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s (data ~stream:(stream + 2) "xx" ^ ok2 ~stream));
  case ~h2:true "DATA beyond the window" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s (headers ~stream (block 200 []));
      (* 16 KiB frames, beyond the 4 MiB stream window. *)
      endless s (data ~end_stream:false ~stream (String.make 16384 'x')));
  case ~h2:true "PUSH_PROMISE" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (frame ~typ:5 ~flags:4 ~stream ("\x00\x00\x00\x02" ^ block 200 [])
        ^ ok2 ~stream));
  case ~h2:true "a response without :status" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~end_stream:true ~stream
           (block 200 [] |> fun _ -> "\x00\x03x-a\x01b")));
  case ~h2:true "an upper-case header name" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~end_stream:true ~stream (block 200 [ ("X-Upper", "a") ])))

(* Trailers, over HTTP/2: a HEADERS frame with END_STREAM after the
   response's headers, and its DATA if any. *)
let () =
  let trailers ?(end_headers = true) ~stream fields =
    headers ~end_stream:true ~end_headers ~stream (tblock fields)
  in
  let status = [ ("grpc-status", "0"); ("grpc-message", "fine") ] in
  case ~h2:true "trailers after DATA" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [])
        ^ data ~end_stream:false ~stream "ok"
        ^ trailers ~stream status));
  case ~h2:true "trailers without DATA" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s (headers ~stream (block 200 []) ^ trailers ~stream status));
  case ~h2:true "trailers in a HEADERS frame and a CONTINUATION frame"
    (fun s ~conn:_ ~stream ~n:_ ->
      let b = tblock status in
      Server.send s
        (headers ~stream (block 200 [])
        ^ data ~end_stream:false ~stream "ok"
        ^ headers ~end_stream:true ~end_headers:false ~stream (String.sub b 0 7)
        ^ continuation ~end_headers:true ~stream
            (String.sub b 7 (String.length b - 7))));
  case ~h2:true ~requests:2 "trailers, then RST_STREAM with NO_ERROR"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [])
        ^ data ~end_stream:false ~stream "ok"
        ^ trailers ~stream status
        ^ Server.rst_stream ~stream ~code:0));
  case ~h2:true ~requests:2 "trailers with a pseudo-header"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [])
        ^ data ~end_stream:false ~stream "ok"
        ^ trailers ~stream [ (":status", "200") ]));
  case ~h2:true ~requests:2 "trailers with an upper-case name"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [])
        ^ data ~end_stream:false ~stream "ok"
        ^ trailers ~stream [ ("Grpc-Status", "0") ]));
  case ~h2:true ~requests:2 "trailers with a name that is not a token"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [])
        ^ data ~end_stream:false ~stream "ok"
        ^ trailers ~stream [ ("x-{", "0") ]));
  case ~h2:true ~requests:2 "trailers with CR and LF in a value"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [])
        ^ data ~end_stream:false ~stream "ok"
        ^ trailers ~stream [ ("x-a", "b\r\nx-b: c") ]));
  (* h2 takes it, as a field; httpc checks it as a header. *)
  case ~h2:true ~requests:2 "trailers with a Content-Length in hexadecimal"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [])
        ^ data ~end_stream:false ~stream "ok"
        ^ trailers ~stream [ ("content-length", "0x2") ]));
  case ~h2:true ~requests:2 "trailers without END_STREAM"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [])
        ^ data ~end_stream:false ~stream "ok"
        ^ headers ~stream (tblock status)));
  case ~h2:true ~requests:2 "trailers, the body shorter than its Content-Length"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [ ("content-length", "5") ])
        ^ data ~end_stream:false ~stream "ok"
        ^ trailers ~stream status));
  (* In 16000-byte frames, under the server's largest frame. *)
  let in_frames ~stream b =
    let rec frames off =
      if off >= String.length b then ""
      else
        let k = min 16000 (String.length b - off) in
        let chunk = String.sub b off k in
        let last = off + k >= String.length b in
        (if off = 0 then
           headers ~end_headers:last ~end_stream:true ~stream chunk
         else continuation ~end_headers:last ~stream chunk)
        ^ frames (off + k)
    in
    frames 0
  in
  case ~h2:true "trailers larger than 256 KiB" (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [])
        ^ data ~end_stream:false ~stream "ok"
        ^ in_frames ~stream
            (tblock
               (List.init 3000 (fun i ->
                    (Printf.sprintf "x-%d" i, String.make 100 'b'))))));
  case ~h2:true ~requests:2 "trailers: a field of 4 KiB, then 16,000 references"
    (fun s ~conn:_ ~stream ~n:_ ->
      (* As for the headers, above: small on the wire, large decoded. *)
      let v = String.make 4000 'b' in
      Server.send s
        (headers ~stream (block 200 [])
        ^ data ~end_stream:false ~stream "ok"
        ^ in_frames ~stream
            ("\x40\x03x-a"
            ^ String.make 1 (Char.chr 0x7f)
            ^ "\xa1\x1e" ^ v ^ String.make 16000 '\xbe')));
  case ~h2:true
    "trailers whose block never ends, then the end of the connection"
    (fun s ~conn:_ ~stream ~n:_ ->
      Server.send s
        (headers ~stream (block 200 [])
        ^ data ~end_stream:false ~stream "ok"
        ^ trailers ~end_headers:false ~stream status);
      Server.close s);
  case ~h2:true "a DATA frame with END_STREAM cut short, then the end"
    (fun s ~conn:_ ~stream ~n:_ ->
      let d = data ~stream "okay" in
      Server.send s
        (headers ~stream (block 200 []) ^ String.sub d 0 (String.length d - 2));
      Server.close s);
  (* The last DATA frame cut short, and the connection then fails, here
     because the server answers no PING: the body did not come in full. *)
  case ~h2:true "a DATA frame with END_STREAM cut short, then silence"
    ~deadline:30.
    ~config:(fun c ->
      {
        c with
        http2_busy_ping = 10.;
        ping_timeout = 1.;
        read_timeout = Float.infinity;
      })
    (fun s ~conn:_ ~stream ~n:_ ->
      let d = data ~stream (String.make 100 'a') in
      Server.send s
        (headers ~stream (block 200 [])
        ^ data ~end_stream:false ~stream "hello"
        ^ String.sub d 0 50));
  (* Over HTTP/1.1, httpun drops the trailers of a chunked body: the body
     comes, without them. *)
  case "trailers after a chunked body" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\n\
         Transfer-Encoding: chunked\r\n\
         \r\n\
         2\r\n\
         ok\r\n\
         0\r\n\
         Grpc-Status: 0\r\n\
         \r\n")

(* A body that the caller does not read: how much the client takes from a
   server that sends without end, in 5 s. Over HTTP/1.1, what the client
   holds stops it; this HTTP/2 server ignores the stream's window, and the
   stream is reset once it goes beyond (the bytes that follow are read
   and dropped). *)
(* The end of a run: everything settles, and nothing is left. *)
let settle_and_check () =
  (match Vrun.settle ~d:100. () with
  | () -> ()
  | exception e ->
      check (Printf.sprintf "settling failed: %s" (Printexc.to_string e)) false);
  check "connections closed once idle"
    (List.for_all (fun s -> s.Vrun.closed) !Vrun.sockets);
  check "no timer left" (!Vrun.timers = [])

let unread ~h2 =
  print "== a body without end, not read (%s)"
    (if h2 then "HTTP/2" else "HTTP/1.1");
  Vrun.reset ();
  let client = Client.create ~tls:(if h2 then Runner_tls else No_tls) () in
  host ~h2
    ~greet:(if h2 then settings ^ settings_ack else "")
    (fun s ~conn:_ ~stream ~n:_ ->
      if h2 then (
        Server.send s (headers ~stream (block 200 []));
        endless s (data ~end_stream:false ~stream (String.make 16384 'x')))
      else (
        Server.send s "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n";
        endless s ("10000\r\n" ^ String.make 65536 'x' ^ "\r\n")));
  let url = (if h2 then "https" else "http") ^ "://example.test/" in
  (match
     Vrun.run ~max_time:3600. (fun () ->
         let* r =
           Client.send client { meth = `GET; url; headers = []; body = Empty }
         in
         match r with
         | Error e ->
             print "  error: %s" (C.error_to_string e);
             Vrun.return ()
         | Ok resp ->
             let* () = Vrun.wait (fun k -> Vrun.timer () 5. (fun () -> k ())) in
             let took =
               List.fold_left
                 (fun n s -> n + s.Vrun.server.Server.sent)
                 0 !Vrun.sockets
             in
             print "  %d, the client took %d KiB in 5 s" resp.status
               (took / 1024);
             (* Then reading: the next 64 KiB, or how the body ended. *)
             let got = ref 0 in
             let rec drain () =
               let* c = Client.Body.next resp.body in
               match c with
               | Ok (Some c) ->
                   got := !got + String.length c;
                   if !got >= 65536 then Vrun.return "it flows" else drain ()
               | Ok None -> Vrun.return "the end"
               | Error e -> Vrun.return (C.error_to_string e)
             in
             let p = drain () in
             let stop = Vrun.timer () 0.01 (fun () -> Vrun.cancel p) in
             let* how =
               Vrun.catch
                 (fun () -> p)
                 (function
                   | Vrun.Cancelled -> Vrun.return "still going"
                   | e -> Vrun.fail e)
             in
             stop ();
             print "  then: %s" how;
             Client.Body.abort resp.body;
             Vrun.return ())
   with
  | () -> ()
  | exception e ->
      check (Printf.sprintf "the run failed: %s" (Printexc.to_string e)) false);
  settle_and_check ()

let () =
  unread ~h2:false;
  unread ~h2:true

(* Bodies under a limit on reads: one that stops, one that is slow but
   within the limit. *)
let () =
  let read_limit (c : C.config) = { c with read_timeout = 1. } in
  List.iter
    (fun h2 ->
      case ~h2 "a body that stops, with a limit on reads" ~config:read_limit
        (fun s ~conn:_ ~stream ~n:_ ->
          if h2 then
            Server.send s
              (headers ~stream (block 200 [])
              ^ data ~end_stream:false ~stream "part")
          else Server.send s "HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\npart");
      case ~h2 "a slow body, within the limit on reads" ~config:read_limit
        (fun s ~conn:_ ~stream ~n:_ ->
          Server.send s
            (if h2 then headers ~stream (block 200 [])
             else "HTTP/1.1 200 OK\r\nContent-Length: 8\r\n\r\n");
          List.iteri
            (fun i c ->
              Vrun.after
                (0.5 *. float (i + 1))
                (fun () ->
                  Server.send s
                    (if h2 then data ~end_stream:(i = 3) ~stream c else c)))
            [ "ab"; "cd"; "ef"; "gh" ]))
    [ false; true ]

(* Two requests on one HTTP/2 connection: the first one's body stops, and
   the second one's response comes after 8 s. The first one's read timeout
   makes the client send a PING: with an answer, the connection carries on;
   without, it fails after [ping_timeout]. *)
let stalled_beside ~pong =
  print "== a body that stops, beside a slow response (HTTP/2, PING %s)"
    (if pong then "answered" else "not answered");
  Vrun.reset ();
  let config = { C.default_config with read_timeout = 1. } in
  let client = Client.create ~tls:Runner_tls ~config () in
  host ~pong ~h2:true ~greet:(settings ^ settings_ack)
    (fun s ~conn:_ ~stream ~n ->
      if n = 1 then
        Server.send s
          (headers ~stream (block 200 [])
          ^ data ~end_stream:false ~stream "part")
      else Vrun.after 8. (fun () -> Server.send s (ok2 ~stream)));
  let get () =
    let* r =
      Client.send client
        {
          meth = `GET;
          url = "https://example.test/";
          headers = [];
          body = Empty;
        }
    in
    match r with
    | Error e -> Vrun.return ("error: " ^ C.error_to_string e)
    | Ok resp -> (
        let* b = Client.Body.to_string resp.body in
        match b with
        | Ok b ->
            Vrun.return
              (Printf.sprintf "%d %S, at %gs" resp.status b (Vrun.now ()))
        | Error e ->
            Vrun.return
              (Printf.sprintf "%d, body: %s, at %gs" resp.status
                 (C.error_to_string e) (Vrun.now ())))
  in
  (match
     Vrun.run ~max_time:3600. (fun () ->
         let p1 = get () in
         let p2 = get () in
         let* a = p1 in
         let* b = p2 in
         print "  %s" a;
         print "  %s" b;
         print "  connections: %d" (List.length !Vrun.sockets);
         Vrun.return ())
   with
  | () -> ()
  | exception e ->
      check (Printf.sprintf "the run failed: %s" (Printexc.to_string e)) false);
  settle_and_check ()

let () =
  stalled_beside ~pong:true;
  stalled_beside ~pong:false

(* A PUT with [Expect: 100-continue] and a body of 1000 bytes, over
   HTTP/1.1: whether the body reached the server. *)
let expect name respond =
  print "== Expect: 100-continue, %s" name;
  Vrun.reset ();
  let client = Client.create ~tls:No_tls () in
  host ~h2:false ~greet:"" respond;
  (match
     Vrun.run ~max_time:3600. (fun () ->
         let* r =
           Client.send client
             {
               meth = `PUT;
               url = "http://example.test/";
               headers = [ ("Expect", "100-continue") ];
               body = String (String.make 1000 'x');
             }
         in
         let* o =
           match r with
           | Error e -> Vrun.return ("error: " ^ C.error_to_string e)
           | Ok resp -> (
               let* b = Client.Body.to_string resp.body in
               match b with
               | Ok b ->
                   Vrun.return
                     (Printf.sprintf "%d %S, at %gs" resp.status b (Vrun.now ()))
               | Error e ->
                   Vrun.return
                     (Printf.sprintf "%d, body: %s" resp.status
                        (C.error_to_string e)))
         in
         let got =
           List.fold_left
             (fun n s -> n + s.Vrun.server.Server.received)
             0 !Vrun.sockets
         in
         print "  %s" o;
         print "  the body %s"
           (if got >= 1000 then "was sent" else "was not sent");
         Vrun.return ())
   with
  | () -> ()
  | exception e ->
      check (Printf.sprintf "the run failed: %s" (Printexc.to_string e)) false);
  settle_and_check ()

let () =
  expect "a 100, then the response" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s "HTTP/1.1 100 Continue\r\n\r\n";
      Vrun.after 0.5 (fun () -> Server.send s ok1));
  expect "a 413 at once" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 413 Content Too Large\r\nContent-Length: 0\r\n\r\n");
  expect "no answer for 2 s" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Vrun.after 2. (fun () -> Server.send s ok1))

(* The frames of a request over HTTP/2: one without a body ends its stream
   with its HEADERS frame, one with a body with its last DATA frame. *)
let () =
  List.iter
    (fun (meth, body) ->
      let log = Buffer.create 64 in
      frame_log := Some log;
      case ~h2:true ~meth ?body
        (C.meth_to_string meth ^ ": the frames sent")
        (fun s ~conn:_ ~stream ~n:_ -> Server.send s (ok2 ~stream));
      frame_log := None;
      print "  sent:%s" (Buffer.contents log))
    [ (`GET, None); (`POST, Some (Client.String "hello")) ]

(* HPACK: a header indexed the first time goes as a reference the second,
   while a credential goes in full each time, never indexed, so that its
   compression tells nothing about it. *)
let () =
  let secret = String.make 40 'a' in
  List.iter
    (fun (name, config) ->
      let sizes = ref [] in
      headers_sizes := Some sizes;
      case ~h2:true ~requests:2 ?config
        ~headers:[ (name, secret) ]
        (name ^ ": the sizes of two HEADERS frames")
        (fun s ~conn:_ ~stream ~n:_ -> Server.send s (ok2 ~stream));
      headers_sizes := None;
      print "  %s" (String.concat ", " (List.rev_map string_of_int !sizes)))
    [
      ("x-plain", None);
      ("authorization", None);
      ("cookie", None);
      ("x-api-key", None);
      ("x-shopify-access-token", None);
      ( "x-plain",
        Some
          (fun (c : C.config) ->
            { c with sensitive_headers = "plain" :: c.sensitive_headers }) );
    ]

(* PINGs and SETTINGS, each of which h2 acknowledges: a server that sends
   many and reads nothing fails the connection, rather than make h2's queue
   grow; one that reads the acknowledgements may send as many as it likes. *)
let () =
  let pings n =
    String.concat ""
      (List.init n (fun _ -> frame ~typ:6 ~flags:0 ~stream:0 "12345678"))
  in
  case ~h2:true "PINGs, 4,000 at a time, and the acknowledgements never read"
    (fun s ~conn:_ ~stream:_ ~n:_ ->
      Vrun.stall_writes := true;
      let rec go k =
        if k > 0 then (
          Server.send s (pings 4_000);
          Vrun.after 0.1 (fun () -> go (k - 1)))
      in
      go 5);
  case ~h2:true "10,001 SETTINGS, and the acknowledgements never read"
    (fun s ~conn:_ ~stream:_ ~n:_ ->
      Vrun.stall_writes := true;
      Server.send s
        (String.concat ""
           (List.init 10_001 (fun _ -> frame ~typ:4 ~flags:0 ~stream:0 ""))));
  case ~h2:true "30,000 PINGs, the acknowledgements read along the way"
    (fun s ~conn:_ ~stream ~n:_ ->
      let rec go k =
        if k = 0 then Server.send s (ok2 ~stream)
        else (
          Server.send s (pings 6_000);
          Vrun.after 0.1 (fun () -> go (k - 1)))
      in
      go 5)

(* TLS with ocaml-tls, against a server that never answers the client's
   hello, or answers with garbage. *)
let () =
  Mirage_crypto_rng_unix.use_default ();
  let tls = C.Ocaml_tls (fun ?ip:_ ~host:_ _ -> Ok None) in
  let config (c : C.config) = { c with connect_timeout = 2. } in
  case "a TLS handshake that never ends" ~https:true ~tls ~config
    (fun _ ~conn:_ ~stream:_ ~n:_ -> ());
  case "a TLS handshake, answered with garbage" ~https:true ~tls ~config
    ~greet:"\x00\xff garbage\r\n\r\n" (fun _ ~conn:_ ~stream:_ ~n:_ -> ())

(* Valid responses, damaged at random: a byte changed, removed or added,
   or the response cut. *)
let () =
  let damage rng s =
    let n = String.length s in
    let i = Random.State.int rng (max 1 n) in
    match Random.State.int rng 4 with
    | 0 ->
        String.mapi
          (fun j c -> if j = i then Char.chr (Random.State.int rng 256) else c)
          s
    | 1 -> String.sub s 0 i ^ String.sub s (min n (i + 1)) (n - min n (i + 1))
    | 2 ->
        String.sub s 0 i
        ^ String.make 1 (Char.chr (Random.State.int rng 256))
        ^ String.sub s i (n - i)
    | _ -> String.sub s 0 i
  in
  let responses_h1 =
    [
      ok1;
      "HTTP/1.1 200 OK\r\n\
       Transfer-Encoding: chunked\r\n\
       \r\n\
       2\r\n\
       ok\r\n\
       0\r\n\
       \r\n";
      "HTTP/1.1 100 Continue\r\n\r\n" ^ ok1;
    ]
  in
  let only =
    match Sys.argv with [| _; n |] -> Some (int_of_string n) | _ -> None
  in
  let seeds = 2000 in
  let before = !failed in
  for seed = 1 to seeds do
    let at_seed = !failed in
    if only = None || only = Some seed then
      let rng = Random.State.make [| seed |] in
      let h2 = Random.State.bool rng in
      let response ~stream =
        if h2 then ok2 ~stream
        else List.nth responses_h1 (Random.State.int rng 3)
      in
      let times = 1 + Random.State.int rng 3 in
      let _ =
        run_case ~quiet:(only = None) ~h2 ~requests:2 ~timeout:2.
          (Printf.sprintf "damaged %d" seed) (fun s ~conn:_ ~stream ~n:_ ->
            let r = ref (response ~stream) in
            for _ = 1 to times do
              r := damage rng !r
            done;
            if only <> None then print "  sends %S" !r;
            Server.send s !r;
            if Random.State.bool rng then Server.close s)
      in
      if !failed > at_seed then print "  (seed %d, HTTP/2 %b)" seed h2
  done;
  print "== damaged responses: %d seeds, %d failed checks" seeds
    (!failed - before)

(* A header of random bytes, over both protocols: whatever comes, what the
   caller gets is well formed (checked in [run_case]). *)
let () =
  let alphabet = "aZ09-_:;, \t\r\n\x00\x01\x7f\x80\xff\"(@" in
  let random rng =
    String.init (Random.State.int rng 6) (fun _ ->
        alphabet.[Random.State.int rng (String.length alphabet)])
  in
  let seeds = 1000 in
  let before = !failed in
  for seed = 1 to seeds do
    let rng = Random.State.make [| seed |] in
    let h2 = Random.State.bool rng in
    let name = "x" ^ random rng and value = random rng in
    let at_seed = !failed in
    let _ =
      run_case ~quiet:true ~h2 ~timeout:2. (Printf.sprintf "header %d" seed)
        (fun s ~conn:_ ~stream ~n:_ ->
          Server.send s
            (if h2 then
               headers ~stream
                 (block 200 [ (name, value); ("content-length", "2") ])
               ^ data ~stream "ok"
             else
               Printf.sprintf
                 "HTTP/1.1 200 OK\r\n%s: %s\r\nContent-Length: 2\r\n\r\nok" name
                 value))
    in
    if !failed > at_seed then
      print "  (seed %d, HTTP/2 %b, %S: %S)" seed h2 name value
  done;
  print "== random header bytes: %d seeds, %d failed checks" seeds
    (!failed - before)

(* The same in trailers, over HTTP/2. *)
let () =
  let alphabet = "aZ09-_:;, \t\r\n\x00\x01\x7f\x80\xff\"(@" in
  let random rng =
    String.init (Random.State.int rng 6) (fun _ ->
        alphabet.[Random.State.int rng (String.length alphabet)])
  in
  let seeds = 500 in
  let before = !failed in
  for seed = 1 to seeds do
    let rng = Random.State.make [| seed |] in
    let name = random rng and value = random rng in
    let at_seed = !failed in
    let _ =
      run_case ~quiet:true ~h2:true ~timeout:2.
        (Printf.sprintf "trailer %d" seed) (fun s ~conn:_ ~stream ~n:_ ->
          Server.send s
            (headers ~stream (block 200 [])
            ^ data ~end_stream:false ~stream "ok"
            ^ headers ~end_stream:true ~stream (tblock [ (name, value) ])))
    in
    if !failed > at_seed then print "  (seed %d, %S: %S)" seed name value
  done;
  print "== random trailer bytes: %d seeds, %d failed checks" seeds
    (!failed - before)

let () = print "== %d failed checks in all" !failed
