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

let continuation ?(end_headers = false) ~stream b =
  frame ~typ:9 ~flags:(if end_headers then 4 else 0) ~stream b

let ok2 ~stream =
  headers ~stream (block 200 [ ("content-length", "2") ]) ^ data ~stream "ok"

(* The requests seen in what the client sent, HTTP/1.1 heads or HTTP/2
   HEADERS frames with their stream, and how many bytes were looked at:
   the rest is incomplete. *)
let requests_in ~h2 input =
  if not h2 then
    let rec heads i acc =
      match Str.search_forward (Str.regexp_string "\r\n\r\n") input i with
      | j -> heads (j + 4) (0 :: acc)
      | exception Not_found -> (List.rev acc, i)
    in
    heads 0 []
  else
    let rec frames off acc =
      if off + 9 > String.length input then (List.rev acc, off)
      else
        let len =
          (Char.code input.[off] lsl 16)
          lor (Char.code input.[off + 1] lsl 8)
          lor Char.code input.[off + 2]
        in
        if off + 9 + len > String.length input then (List.rev acc, off)
        else
          let typ = Char.code input.[off + 3] in
          let stream =
            Int32.to_int (String.get_int32_be input (off + 5)) land 0x7FFFFFFF
          in
          let acc = if typ = 1 then stream :: acc else acc in
          frames (off + 9 + len) acc
    in
    frames 0 []

(* Each request on a connection calls [respond server ~stream ~n], [n]
   counting the requests from 1. *)
let host ~h2 ~greet respond =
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
                   let reqs, used = requests_in ~h2 !input in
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

(* Sends [requests] GETs one after the other, and prints what came. *)
let run_case ?(h2 = false) ?greet ?(requests = 1) ?(timeout = 5.)
    ?(quiet = false) name respond =
  if not quiet then print "== %s%s" name (if h2 then " (HTTP/2)" else "");
  Vrun.reset ();
  let config =
    { C.default_config with tls = (if h2 then Runner_tls else No_tls) }
  in
  let client = Client.create ~config () in
  let greet =
    match greet with
    | Some g -> g
    | None -> if h2 then settings ^ settings_ack else ""
  in
  host ~h2 ~greet respond;
  let url = (if h2 then "https" else "http") ^ "://example.test/" in
  let outcomes = ref [] in
  let one () =
    let* r =
      Client.send client ~timeout
        { meth = "GET"; url; headers = []; body = Empty }
    in
    match r with
    | Error e -> Vrun.return ("error: " ^ C.error_to_string e)
    | Ok resp -> (
        let* b = Client.Body.to_string resp.body in
        match b with
        | Ok b ->
            Vrun.return
              (Printf.sprintf "%d, %d bytes%s" resp.status (String.length b)
                 (if String.length b <= 16 then Printf.sprintf " %S" b else ""))
        | Error e ->
            Vrun.return
              (Printf.sprintf "%d, body: %s" resp.status (C.error_to_string e)))
  in
  (* A body may last until the connection closes, which these servers may
     never do: the caller's deadline, 3 s, ends it. *)
  let one () =
    let p = one () in
    let stop = Vrun.timer () 3. (fun () -> Vrun.cancel p) in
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

let case ?h2 ?greet ?requests ?timeout name respond =
  ignore (run_case ?h2 ?greet ?requests ?timeout name respond : string list)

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
  case "two Content-Lengths that differ" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nContent-Length: 5\r\n\r\nok");
  case "a chunk size too large for an integer" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\n\
         Transfer-Encoding: chunked\r\n\
         \r\n\
         fffffffffffffffffffffff\r\n\
         ok");
  case "a chunk extension that never ends" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n2;x=";
      endless s (String.make 1024 'a'));
  case "trailers that never end" (fun s ~conn:_ ~stream:_ ~n:_ ->
      Server.send s
        "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n2\r\nok\r\n0\r\n";
      endless s "X-a: b\r\n");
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

(* A body that the caller does not read: how much the client takes from a
   server that sends without end, in 5 s. Over HTTP/1.1, what the client
   holds stops it; this HTTP/2 server ignores the stream's window, and the
   stream is reset once it goes beyond (the bytes that follow are read
   and dropped). *)
let unread ~h2 =
  print "== a body without end, not read (%s)"
    (if h2 then "HTTP/2" else "HTTP/1.1");
  Vrun.reset ();
  let config =
    { C.default_config with tls = (if h2 then Runner_tls else No_tls) }
  in
  let client = Client.create ~config () in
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
           Client.send client { meth = "GET"; url; headers = []; body = Empty }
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
  (match Vrun.settle ~d:100. () with
  | () -> ()
  | exception e ->
      check (Printf.sprintf "settling failed: %s" (Printexc.to_string e)) false);
  check "connections closed once idle"
    (List.for_all (fun s -> s.Vrun.closed) !Vrun.sockets);
  check "no timer left" (!Vrun.timers = [])

let () =
  unread ~h2:false;
  unread ~h2:true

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

let () = print "== %d failed checks in all" !failed
