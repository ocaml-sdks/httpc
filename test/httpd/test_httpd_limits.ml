(* What a client can make the server hold, for how long, and what it can hide
   from the handlers: each case is an attack, or a client that leaves midway,
   as bytes written to a pipe of Vrun. *)

open Httpc_test_support
open Frames

(* A runner whose [catch], as those of the drivers, lets a cancellation
   through. *)
module S = Httpd.Server.Make (struct
  include Vrun

  let catch f h =
    Vrun.catch f (function
      | Vrun.Cancelled -> Vrun.fail Vrun.Cancelled
      | e -> h e)
end)

let ( let* ) = Vrun.bind
let return = Vrun.return
let print fmt = Printf.printf (fmt ^^ "\n%!")

let sleep d =
  Vrun.wait (fun k ->
      Vrun.after d k;
      ignore)

type client = { up : Vrun.pipe; down : Vrun.pipe; server : S.t }

(* Fewer resets than by default: the floods below go over it. *)
let config = { Httpd.Server.default_config with max_resets = 200 }

let run name ?(config = config) handler f =
  print "== %s" name;
  Vrun.reset ();
  let on_error _ e _ = print "on_error: %s" (Printexc.to_string e) in
  let server = S.create ~config ~on_error () handler in
  let pipe () : Vrun.pipe =
    { data = Buffer.create 256; eof = false; gone = false }
  in
  let up = pipe () and down = pipe () in
  Vrun.spawn () (fun () ->
      S.serve server
        { server = Server.raw ignore; closed = false; link = Some (up, down) });
  try
    Vrun.run ~max_time:1e6 (fun () ->
        let* () = f { up; down; server } in
        (* Nothing is left, once the client has gone. *)
        up.eof <- true;
        down.gone <- true;
        let* () = sleep 100. in
        if S.connections server > 0 then print "a connection is left";
        if List.length !Vrun.timers > 0 then print "a timer is left";
        return ())
  with e -> print "failed: %s" (Printexc.to_string e)

let send c s = Buffer.add_string c.up.data s

let received c =
  let s = Buffer.contents c.down.data in
  Buffer.clear c.down.data;
  s

let connections c = S.connections c.server
let ok (_ : S.request) = return (S.response 200 (String "ok"))

let ok_after d r =
  let* () = sleep d in
  ok r

let read_all (r : S.request) =
  let* b = S.Body.to_string r.body in
  (match b with
  | Ok s -> print "handler: the whole body, %S" s
  | Error e -> print "handler: %s" (Httpd.Server.error_to_string e));
  ok r

(* The frames in [s], from the server, one per line, without the settings and
   the windows. *)
let print_frames s =
  let rec go pos =
    if pos + 9 <= String.length s then (
      let len =
        (Int32.to_int (String.get_int32_be s pos) lsr 8) land 0xffffff
      in
      let typ = Char.code s.[pos + 3] in
      let flags = Char.code s.[pos + 4] in
      let stream = Int32.to_int (String.get_int32_be s (pos + 5)) in
      let code at =
        error_code_name (Int32.to_int (String.get_int32_be s (pos + 9 + at)))
      in
      let fin = if flags land 1 = 1 then ", the end" else "" in
      (match typ with
      | 0 -> print "  DATA %d: %d bytes%s" stream len fin
      | 1 ->
          let status =
            match s.[pos + 9] with
            | '\x88' -> "200"
            | '\x8c' -> "400"
            | '\x8e' -> "500"
            | '\x08' -> String.sub s (pos + 11) 3
            | _ -> "other"
          in
          print "  HEADERS %d: %s%s" stream status fin
      | 3 -> print "  RST_STREAM %d: %s" stream (code 0)
      | 7 -> print "  GOAWAY: %s" (code 4)
      | _ -> ());
      go (pos + 9 + len))
  in
  go 0

let get path = "GET " ^ path ^ " HTTP/1.1\r\nHost: a\r\n\r\n"
let h2_get ?extra ?path () = hpack_block (std_get ?extra ?path ())
let h2_post () = hpack_block (std_post ())
let start ?(settings = []) () = preface ^ settings_frame settings
let get_frame stream = headers_frame ~end_stream:true ~stream (h2_get ())

let rec repeat n f =
  if n = 0 then return ()
  else
    let* () = f () in
    repeat (n - 1) f

(* {1 1: HPACK} *)

let () =
  let one = "\x40" ^ hpack_str "x-a" ^ hpack_str (String.make 4000 'a') in
  let bomb = h2_get () ^ one ^ String.make 12000 '\xbe' in
  run "a small header block that decodes to 48 MB"
    (fun r ->
      print "handler: %d headers" (List.length r.headers);
      ok r)
    (fun c ->
      send c (start ());
      let* () = sleep 0.1 in
      print "SETTINGS_MAX_HEADER_LIST_SIZE = 256 KiB: %b"
        (let s = received c in
         let sub = "\x00\x06\x00\x04\x00\x00" in
         let n = String.length sub in
         List.exists
           (fun i -> String.sub s i n = sub)
           (List.init (String.length s - n) Fun.id));
      send c (headers_frame ~end_stream:true ~stream:1 bomb);
      (* The table is right after it: a header of the bomb's. *)
      send c (headers_frame ~end_stream:true ~stream:3 (h2_get () ^ "\xbe"));
      let* () = sleep 0.1 in
      print_frames (received c);
      return ())

(* {1 2: resets that the server makes} *)

let () =
  let flood name trigger =
    let active = ref 0 and peak = ref 0 and total = ref 0 in
    run
      ("requests reset at once, " ^ name)
      (fun r ->
        incr active;
        incr total;
        peak := max !peak !active;
        let* () = sleep 5. in
        decr active;
        ok r)
      (fun c ->
        send c (start ());
        let i = ref 0 in
        let* () =
          repeat 1000 (fun () ->
              let stream = (2 * !i) + 1 in
              incr i;
              send c (get_frame stream ^ trigger stream);
              if !i mod 50 = 0 then sleep 0.001 else return ())
        in
        let* () = sleep 1. in
        print "at most 100 handlers at once: %b, 200 in all: %b" (!peak <= 100)
          (!total <= 200);
        let all = received c in
        print "GOAWAY(ENHANCE_YOUR_CALM): %b, connections: %d"
          (let sub = goaway_frame 11 in
           (* Its code, whatever its last stream. *)
           let sub = String.sub sub 13 4 in
           let n = String.length all in
           List.exists
             (fun i -> String.sub all i 4 = sub)
             (List.init (max 0 (n - 4)) Fun.id))
          (connections c);
        return ())
  in
  flood "by a WINDOW_UPDATE of 0" (fun stream -> window_update_frame ~stream 0l);
  flood "by a window that overflows" (fun stream ->
      window_update_frame ~stream 0x7fffffffl);
  flood "by DATA after the end" (fun stream -> data_frame ~stream "x");
  flood "by RST_STREAM" (fun stream -> rst_stream_frame ~stream 8)

(* Below what the charge for resets allows, the cap holds alone; the requests
   that wait for a handler then get theirs. *)
let () =
  let active = ref 0 and peak = ref 0 in
  run "handlers that outlive their streams"
    ~config:{ config with max_concurrent_streams = 5 }
    (fun r ->
      incr active;
      peak := max !peak !active;
      let* () = sleep 5. in
      decr active;
      ok r)
    (fun c ->
      send c (start ());
      for i = 0 to 24 do
        let stream = (2 * i) + 1 in
        send c (get_frame stream);
        if i < 20 then send c (rst_stream_frame ~stream 8)
      done;
      let* () = sleep 20. in
      print "peak: %d" !peak;
      print_frames (received c);
      return ())

(* {1 3: windows that never open} *)

let () =
  let zero name body =
    let ended = ref 0 in
    run
      ("no window for the response, " ^ name)
      (fun _ -> return (S.response 200 (body ~on_end:(fun () -> incr ended))))
      (fun c ->
        send c (start ~settings:[ (4, 0l) ] () ^ get_frame 1 ^ get_frame 3);
        let* () = sleep 29. in
        print "after 29 s:";
        print_frames (received c);
        (* The first one gets a few bytes. *)
        send c (window_update_frame ~stream:1 10l);
        let* () = sleep 2. in
        print "after 31 s:";
        print_frames (received c);
        let* () = sleep 29. in
        print "after 60 s:";
        print_frames (received c);
        print "connections: %d" (connections c);
        let* () = sleep 60. in
        print "after 120 s: connections: %d" (connections c);
        return ())
  in
  zero "a string" (fun ~on_end:_ -> S.String (String.make 1000 'x'));
  zero "a stream" (fun ~on_end:_ ->
      let next () = return (Some (String.make 1000 'x')) in
      S.stream next)

(* The same with trailers, which are computed once the body has left. *)
let () =
  run "no window for the response, a string and trailers"
    (fun _ ->
      return
        (S.response
           ~trailers:(fun () ->
             print "the trailers are computed";
             return [ ("x-sum", "1") ])
           200
           (String (String.make 1000 'x'))))
    (fun c ->
      send c (start ~settings:[ (4, 0l) ] () ^ get_frame 1 ^ get_frame 3);
      let* () = sleep 1. in
      print "a window for the second one:";
      send c (window_update_frame ~stream:3 1000l);
      let* () = sleep 28. in
      print "after 29 s:";
      print_frames (received c);
      let* () = sleep 2. in
      print "after 31 s:";
      print_frames (received c);
      return ())

(* A client that reads slowly, but reads, has all the time. *)
let () =
  run "a window that opens slowly"
    (fun _ -> return (S.response 200 (String (String.make 1000 'x'))))
    (fun c ->
      send c (start ~settings:[ (4, 0l) ] () ^ get_frame 1);
      let* () =
        repeat 10 (fun () ->
            let* () = sleep 20. in
            send c (window_update_frame ~stream:1 100l);
            return ())
      in
      let* () = sleep 1. in
      print_frames (received c);
      return ())

(* {1 4: streams that the server resets} *)

let () =
  let truncated name frame =
    run ("a body cut by " ^ name) read_all (fun c ->
        send c
          (start ()
          ^ headers_frame ~stream:1 (h2_post ())
          ^ data_frame ~end_stream:false ~stream:1 "partial");
        let* () = sleep 0.1 in
        send c frame;
        let* () = sleep 0.1 in
        print_frames (received c);
        return ())
  in
  truncated "a WINDOW_UPDATE of 0" (window_update_frame ~stream:1 0l);
  truncated "a window that overflows"
    (window_update_frame ~stream:1 0x7fffffffl);
  truncated "HEADERS that depend on themselves"
    (frame ~typ:1 ~flags:0x25 ~stream:1 "\x00\x00\x00\x01\x10");
  truncated "RST_STREAM(NO_ERROR)" (rst_stream_frame ~stream:1 0)

let () =
  let next = ref 0 in
  run "a stream reset while the response waits for its window"
    (fun _ ->
      S.response 200
        (S.stream (fun () ->
             incr next;
             return (Some (String.make 1000 'x'))))
      |> return)
    (fun c ->
      send c (start ~settings:[ (4, 0l) ] () ^ get_frame 1);
      let* () = sleep 0.1 in
      send c (window_update_frame ~stream:1 0l);
      let* () = sleep 0.1 in
      print_frames (received c);
      print "pieces: %d" !next;
      let* () = sleep 65. in
      print "idle: connections: %d" (connections c);
      return ())

(* A CONNECT opens a tunnel, for which httpun waits, but not one it refuses:
   the server must not wait for its end, nor ask for it again and again. *)
let () =
  let refused name ?(config = config) f =
    run ("a CONNECT without a Host, " ^ name) ~config ok (fun c ->
        send c "CONNECT a:80 HTTP/1.1\r\n\r\n";
        let* () = sleep 0.1 in
        print "%s" (List.hd (String.split_on_char '\r' (received c)));
        let* () = f c in
        print "connections: %d" (connections c);
        return ())
  in
  refused "then nothing" (fun _ -> sleep 65.);
  refused "then more" (fun c ->
      send c (get "/");
      let* () = sleep 65. in
      print "%S" (received c);
      return ());
  refused "then the client's end" (fun c ->
      c.up.eof <- true;
      sleep 1.);
  refused "then the server closes" (fun c ->
      S.close c.server;
      sleep 2.)

(* {1 5: the client's GOAWAY} *)

let () =
  run "GOAWAY(NO_ERROR) from the client with a request in progress"
    (fun r ->
      let* () = sleep 0.5 in
      read_all r)
    (fun c ->
      send c (start () ^ headers_frame ~stream:1 (h2_post ()));
      let* () = sleep 0.1 in
      send c (goaway_frame 0);
      let* () = sleep 0.1 in
      send c (data_frame ~stream:1 "after it");
      let* () = sleep 2. in
      print_frames (received c);
      print "connections: %d" (connections c);
      return ())

(* {1 6: HTTP/1.0} *)

let stream_of ?length pieces =
  let pieces = ref pieces in
  let next () =
    match !pieces with
    | [] -> return None
    | p :: l ->
        pieces := l;
        return (Some p)
  in
  S.stream ?length next

let h1 name ?config ?(wait = 1.) handler input =
  run name ?config handler (fun c ->
      send c input;
      let* () = sleep wait in
      print "%S" (received c);
      print "connections: %d" (connections c);
      return ())

let () =
  let handler _ = return (S.response 200 (stream_of [ "hel"; "lo" ])) in
  h1 "HTTP/1.0, a stream without a length" handler
    "GET / HTTP/1.0\r\nHost: a\r\nConnection: keep-alive\r\n\r\n";
  h1 "HTTP/1.0, a stream with a length"
    (fun _ -> return (S.response 200 (stream_of ~length:5L [ "hel"; "lo" ])))
    "GET / HTTP/1.0\r\nHost: a\r\nConnection: keep-alive\r\n\r\n";
  (* The connection stays open only if the client asked, and the response says
     so. *)
  let string _ = return (S.response 200 (String "hello")) in
  h1 "HTTP/1.0, keep-alive, twice" string
    "GET / HTTP/1.0\r\n\
     Connection: Keep-Alive\r\n\
     \r\n\
     GET / HTTP/1.0\r\n\
     Connection: Keep-Alive\r\n\
     \r\n";
  h1 "HTTP/1.0, without keep-alive" string "GET / HTTP/1.0\r\n\r\n";
  h1 "HTTP/1.0, keep-alive, and a handler that closes"
    (fun _ ->
      return
        (S.response ~headers:[ ("Connection", "close") ] 200 (String "hello")))
    "GET / HTTP/1.0\r\nConnection: keep-alive\r\n\r\n";
  h1 "HTTP/1.1, keep-alive" string
    "GET / HTTP/1.1\r\nHost: a\r\nConnection: keep-alive\r\n\r\n";
  (* HTTP/1.0 has no upgrade: the handler does not see the field. *)
  h1 "HTTP/1.0, an upgrade"
    (fun r ->
      return
        (match Navette_kit.Headers.get r.headers "upgrade" with
        | Some p -> S.upgrade ~protocol:p (fun _ -> return ())
        | None -> S.response 426 (String "no upgrade")))
    "GET / HTTP/1.0\r\n\
     Host: a\r\n\
     Connection: Upgrade\r\n\
     Upgrade: websocket\r\n\
     \r\n"

(* {1 7: a client that sends and does not read} *)

let () =
  run "requests without end, and nothing read" ok (fun c ->
      send c (start ());
      let sent = ref 0 in
      let* () =
        repeat 1000 (fun () ->
            (* As a socket does, the pipe takes only so much. *)
            while Buffer.length c.up.data < 4096 do
              send c (get_frame ((2 * !sent) + 1));
              incr sent
            done;
            sleep 0.001)
      in
      print "the server stopped reading: %b" (!sent < 50_000);
      (* The client reads at last: all goes on. Each request has a response,
         or REFUSED_STREAM. *)
      let ends = ref 0 in
      let b = Buffer.create 1000 in
      let rec count () =
        if Buffer.length b >= 9 then
          let s = Buffer.contents b in
          let len = Int32.to_int (String.get_int32_be s 0) lsr 8 in
          if String.length s >= 9 + len then (
            if s.[3] = '\x03' || (s.[3] = '\x00' && s.[4] = '\x01') then
              incr ends;
            Buffer.clear b;
            Buffer.add_substring b s (9 + len) (String.length s - 9 - len);
            count ())
      in
      let* () =
        repeat 100 (fun () ->
            Buffer.add_string b (received c);
            count ();
            sleep 0.001)
      in
      print "every request has an answer: %b" (!ends = !sent);
      return ())

(* {1 8: what the client still sends when the connection closes} *)

let () =
  let early name ?(chunk = String.make 10_000 'x') ~head ~n () =
    run
      ("a response before the end of the request, " ^ name)
      (fun _ -> return (S.response 413 (String "too large")))
      (fun c ->
        send c head;
        let lost = ref false in
        let* () =
          repeat n (fun () ->
              (* The server's TCP would reset the connection, and the client
                 lose what it has not read. *)
              if c.up.gone then lost := true;
              send c chunk;
              sleep 0.01)
        in
        print "reset: %b, %S, connections: %d" !lost (received c)
          (connections c);
        print "the end of the output: %b" c.down.eof;
        c.up.eof <- true;
        let* () = sleep 0.01 in
        print "after the client's end, connections: %d" (connections c);
        return ())
  in
  early "a body past what is thrown away" ~n:200
    ~head:"POST / HTTP/1.1\r\nHost: a\r\nContent-Length: 2000000\r\n\r\n" ();
  early "Connection: close" ~n:10
    ~head:
      "POST / HTTP/1.1\r\n\
       Host: a\r\n\
       Connection: close\r\n\
       Content-Length: 100000\r\n\
       \r\n"
    ();
  early "a bad request" ~n:10 ~head:"POST / HTTP/1.1\r\nHost a\r\n\r\n" ();
  let linger name every =
    run
      ("a client that never ends, " ^ name)
      (fun _ -> return (S.response 413 (String "too large")))
      (fun c ->
        let t0 = Vrun.now () in
        send c
          "POST / HTTP/1.1\r\n\
           Host: a\r\n\
           Connection: close\r\n\
           Content-Length: 100000\r\n\
           \r\n";
        let* () =
          repeat 60 (fun () ->
              if connections c > 0 && every > 0. then send c "x";
              sleep 1.)
        in
        print "connections: %d after %.0f s" (connections c) (Vrun.now () -. t0);
        return ())
  in
  linger "silent" 0.;
  linger "a byte at a time" 1.

let () =
  let trickle name length =
    run ("a body that nobody reads, a byte at a time, " ^ name) ok (fun c ->
        send c
          (Printf.sprintf
             "POST / HTTP/1.1\r\nHost: a\r\nContent-Length: %d\r\n\r\n" length);
        let ended = ref None in
        let* () =
          repeat 100 (fun () ->
              if connections c > 0 then send c "x"
              else if !ended = None then ended := Some (Vrun.now ());
              sleep 1.)
        in
        (match !ended with
        | Some t -> print "closed within 40 s: %b" (t < 40.)
        | None -> print "not closed");
        return ())
  in
  trickle "100000 bytes" 100_000

(* {1 [Host] and [:authority]} *)

let () =
  run "Host and :authority"
    (fun r ->
      print "handler: %s, host %s" r.target
        (String.concat "+" (Navette_kit.Headers.get_all r.headers "host"));
      ok r)
    (fun c ->
      let request i (path, extra) =
        headers_frame ~end_stream:true
          ~stream:((2 * i) + 1)
          (h2_get ~path ~extra ())
      in
      send c
        (start ()
        ^ String.concat ""
            (List.mapi request
               [
                 ("/authority", [ (":authority", "a.test") ]);
                 ("/host", [ ("host", "a.test") ]);
                 ("/same", [ (":authority", "a.test"); ("host", "a.test") ]);
                 ("/case", [ (":authority", "a.test"); ("host", "A.Test") ]);
                 ("/port", [ (":authority", "a.test:80"); ("host", "a.test") ]);
                 ("/other", [ (":authority", "a.test"); ("host", "b.test") ]);
                 ( "/other-port",
                   [ (":authority", "a.test"); ("host", "a.test:81") ] );
                 ( "/second",
                   [
                     (":authority", "a.test");
                     ("host", "a.test");
                     ("host", "b.test");
                   ] );
                 ("/two-hosts", [ ("host", "a.test"); ("host", "b.test") ]);
               ]));
      let* () = sleep 0.1 in
      (* One with a body, which nobody reads: its stream ends too. *)
      send c
        (headers_frame ~end_stream:false ~stream:101
           (h2_get ~path:"/body"
              ~extra:[ (":authority", "a.test"); ("host", "b.test") ]
              ()));
      let* () = sleep 0.1 in
      print_frames (received c);
      return ())

(* {1 9: cookies} *)

let () =
  run "cookies in several fields"
    (fun r ->
      List.iter (fun (n, v) -> print "handler: %s: %s" n v) r.headers;
      ok r)
    (fun c ->
      let extra =
        [
          ("cookie", "a=1"); ("x-a", "1"); ("cookie", "b=2"); ("cookie", "c=3");
        ]
      in
      send c
        (start () ^ headers_frame ~end_stream:true ~stream:1 (h2_get ~extra ()));
      sleep 0.1)

(* {1 10: a head that follows a body} *)

let () =
  let slow name first =
    run
      ("a head a byte at a time, after " ^ name)
      (fun r ->
        let* _ = S.Body.to_string r.body in
        ok r)
      (fun c ->
        send c (first ^ "GET /b HTTP/1.1\r\nHost: ");
        let ended = ref None in
        let* () =
          repeat 60 (fun () ->
              if connections c > 0 then send c "x"
              else if !ended = None then ended := Some (Vrun.now ());
              sleep 1.)
        in
        (match !ended with
        | Some t -> print "closed after %.0f s" t
        | None -> print "not closed");
        return ())
  in
  slow "a GET" (get "/");
  slow "a body" "POST / HTTP/1.1\r\nHost: a\r\nContent-Length: 5\r\n\r\nhello";
  slow "chunks"
    "POST / HTTP/1.1\r\n\
     Host: a\r\n\
     Transfer-Encoding: chunked\r\n\
     \r\n\
     5\r\n\
     hello\r\n\
     0\r\n\
     \r\n";
  run "a head too large after a body"
    (fun r ->
      let* _ = S.Body.to_string r.body in
      print "handler: %s" r.target;
      ok r)
    (fun c ->
      send c
        ("POST /a HTTP/1.1\r\nHost: a\r\nContent-Length: 5\r\n\r\nhello"
       ^ "GET /b HTTP/1.1\r\nHost: a\r\n");
      let line = "x-a: " ^ String.make 100 'a' ^ "\r\n" in
      let* () =
        repeat 200 (fun () ->
            for _ = 1 to 100 do
              if connections c > 0 then send c line
            done;
            sleep 0.001)
      in
      (* 431, after the first response. *)
      let* () = sleep 40. in
      print "connections: %d" (connections c);
      return ())

(* {1 Bytes that wait for a handler} *)

let () =
  let post =
    "POST / HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: chunked\r\n\r\n"
  in
  h1 "a request after a body that nobody read" ~wait:3.
    (fun r ->
      let* () = sleep 1. in
      print "handler: %s" (Navette_kit.Method.to_string r.meth);
      ok r)
    (post ^ "5\r\nhello\r\n0\r\n\r\n" ^ get "/");
  h1 "a body that came with one that nobody read" ~wait:3.
    (fun r -> if r.target = "/unread" then ok_after 1. r else read_all r)
    ("POST /unread HTTP/1.1\r\n\
      Host: a\r\n\
      Transfer-Encoding: chunked\r\n\
      \r\n\
      0\r\n\
      \r\n" ^ post ^ "5\r\nhello\r\n0\r\n\r\n");
  h1 "a body that came while another handler ran" ~wait:3.
    (fun r ->
      let* () = sleep 1. in
      read_all r)
    (get "/" ^ post ^ "5\r\nhello\r\n0\r\n\r\n")

(* {1 The end of a graceful shutdown} *)

let () =
  run "the client's frames at the end of a graceful shutdown" (ok_after 0.5)
    (fun c ->
      send c (start () ^ get_frame 1);
      let* () = sleep 0.1 in
      let drained = ref false in
      Vrun.spawn () (fun () ->
          let* () = S.drain c.server in
          drained := true;
          return ());
      let* () = sleep 0.5 in
      print "the end of the output: %b, reset: %b" c.down.eof c.up.gone;
      send c (window_update_frame ~stream:0 2l);
      let* () = sleep 0.1 in
      print_frames (received c);
      print "drained: %b" !drained;
      Vrun.after 0.1 (fun () -> c.up.eof <- true);
      let* () = sleep 0.2 in
      print "after the client's end: %b" !drained;
      return ())

(* {1 11, 12, 14: framing} *)

let () =
  h1 "Transfer-Encoding and Content-Length" read_all
    ("POST / HTTP/1.1\r\n\
      Host: a\r\n\
      Content-Length: 5\r\n\
      Transfer-Encoding: chunked\r\n\
      \r\n\
      5\r\n\
      hello\r\n\
      0\r\n\
      \r\n" ^ get "/smuggled");
  let connect = "CONNECT a:1 HTTP/1.1\r\nHost: a:1\r\n\r\n" in
  (* Longer than the client is waited for, but less than the idle timeout. *)
  h1 "CONNECT, refused" ~wait:8.
    (fun _ -> return (S.response 405 Empty))
    (connect ^ get "/next");
  h1 "CONNECT, refused with a stream" ~wait:8.
    (fun _ -> return (S.response 405 (stream_of [ "no" ])))
    (connect ^ get "/next");
  h1 "an empty line before a request" ok ("\r\n" ^ get "/");
  h1 "an empty line after a body" read_all
    ("POST / HTTP/1.1\r\nHost: a\r\nContent-Length: 2\r\n\r\nhi\r\n" ^ get "/");
  h1 "two empty lines" ok ("\r\n\r\n" ^ get "/")

(* {1 Cancellations}

   Such as that of a promise that the handler shared with others: it is a
   failure of the handler as any other. *)

let () =
  let cancelled () = Vrun.fail Vrun.Cancelled in
  h1 "a handler cancelled" (fun _ -> cancelled ()) (get "/" ^ get "/");
  h1 "a stream cancelled"
    (fun _ -> return (S.response 200 (S.stream cancelled)))
    (get "/");
  h1 "a stream cancelled, compressed"
    (fun r ->
      S.response 200 (S.stream cancelled) |> S.compress_response r |> return)
    "GET / HTTP/1.1\r\nHost: a\r\nAccept-Encoding: gzip\r\n\r\n";
  h1 "a stream that fails after its first piece, compressed"
    (fun r ->
      let n = ref 0 in
      let next () =
        incr n;
        if !n = 1 then return (Some "hello") else failwith "midway"
      in
      S.response 200 (S.stream next) |> S.compress_response r |> return)
    "GET / HTTP/1.1\r\nHost: a\r\nAccept-Encoding: deflate\r\n\r\n";
  h1 "trailers cancelled"
    (fun _ -> return (S.response 200 ~trailers:cancelled (String "ok")))
    (get "/");
  h1 "an upgrade cancelled"
    (fun _ -> return (S.upgrade ~protocol:"echo" (fun _ -> cancelled ())))
    "GET / HTTP/1.1\r\nHost: a\r\nConnection: upgrade\r\nUpgrade: echo\r\n\r\n"

(* {1 13: compression} *)

let () =
  let request headers : S.request =
    let got = ref None in
    Vrun.reset ();
    let server =
      S.create () (fun r ->
          got := Some r;
          ok r)
    in
    let pipe s : Vrun.pipe =
      let data = Buffer.create 256 in
      Buffer.add_string data s;
      { data; eof = false; gone = false }
    in
    let link =
      Some (pipe ("GET / HTTP/1.1\r\nHost: a\r\n" ^ headers ^ "\r\n"), pipe "")
    in
    Vrun.spawn () (fun () ->
        S.serve server { server = Server.raw ignore; closed = false; link });
    Vrun.settle ();
    Option.get !got
  in
  let r = request "Accept-Encoding: deflate\r\n" in
  print "== compression, 206";
  let resp =
    S.response 206
      ~headers:[ ("content-type", "multipart/byteranges; boundary=b") ]
      (String (String.make 1000 'x'))
  in
  let resp' = S.compress_response r resp in
  print "changed: %b" (resp'.headers <> resp.headers || resp'.body <> resp.body);
  print "== compression, an encoder for *";
  (match
     S.compress
       ~encoders:
         [
           {
             encoding = "*";
             compress_string = Fun.id;
             create_stream = (fun () -> assert false);
           };
         ]
       ok
   with
  | (_ : S.handler) -> print "accepted"
  | exception Invalid_argument m -> print "%s" m);
  print "== compression, each piece of a stream can be read at once";
  let random n =
    let rng = Random.State.make [| n |] in
    String.init n (fun _ -> Char.chr (Random.State.int rng 256))
  in
  (* Some that fill the encoder's output exactly, or nearly. *)
  let sizes = [ 5; 5; 1; 16384; 40000 ] @ List.init 40 (fun i -> 16350 + i) in
  let pieces = List.map random sizes in
  let resp = S.compress_response r (S.response 200 (stream_of pieces)) in
  match resp.body with
  | Stream { next; _ } ->
      let z = Zlib.inflate_init true in
      let out = Bytes.create 100_000 in
      let decompress s =
        let _, used, n =
          Zlib.inflate_string z s 0 (String.length s) out 0 (Bytes.length out)
            Zlib.Z_SYNC_FLUSH
        in
        assert (used = String.length s);
        Bytes.sub_string out 0 n
      in
      Vrun.run (fun () ->
          let rec go late = function
            | [] ->
                let* last = next () in
                let* none = next () in
                print "late: %d, the end: %b" late (last <> None && none = None);
                return ()
            | p :: l ->
                let* s = next () in
                let same = decompress (Option.get s) = p in
                go (if same then late else late + 1) l
          in
          go 0 pieces)
  | _ -> print "not a stream"

(* {1 The release of a response's stream}

   Called once, however the stream ends, and only then. *)

let counted ?(fail_at = 0) ?(raise_on_release = false) pieces =
  let asked = ref 0 and released = ref 0 in
  let pieces = ref pieces in
  let next () =
    incr asked;
    if !asked = fail_at then failwith "the stream failed"
    else
      match !pieces with
      | [] -> return None
      | [ "..." ] -> return (Some (String.make 1000 'x'))
      | p :: l ->
          pieces := l;
          return (Some p)
  in
  let release () =
    incr released;
    if raise_on_release then failwith "the release failed"
  in
  let report () = print "next: %d, released: %d" !asked !released in
  (S.stream ~release next, report)

let () =
  let case name ?(status = 200) ?fail_at ?raise_on_release ?(pieces = [])
      ?(compress = false) input =
    let body, report = counted ?fail_at ?raise_on_release pieces in
    run name
      (fun r ->
        let resp = S.response status body in
        return (if compress then S.compress_response r resp else resp))
      (fun c ->
        send c input;
        let* () = sleep 1. in
        ignore (received c);
        report ();
        return ())
  in
  case "release: a stream to its end" ~pieces:[ "a"; "b" ] (get "/");
  case "release: HEAD" ~pieces:[ "a" ] "HEAD / HTTP/1.1\r\nHost: a\r\n\r\n";
  case "release: a 204" ~status:204 ~pieces:[ "a" ] (get "/");
  case "release: a stream that fails" ~fail_at:2 ~pieces:[ "a"; "b" ] (get "/");
  case "release: a release that fails" ~raise_on_release:true ~pieces:[ "a" ]
    (get "/");
  case "release: compressed, to its end" ~compress:true ~pieces:[ "a"; "b" ]
    "GET / HTTP/1.1\r\nHost: a\r\nAccept-Encoding: gzip\r\n\r\n";
  case "release: over HTTP/2" ~pieces:[ "a"; "b" ] (start () ^ get_frame 1)

(* The client leaves while the stream goes on: the writes fail. *)
let () =
  let closed = ref 0 in
  let encoder =
    {
      Httpd.Server.encoding = "x";
      compress_string = Fun.id;
      create_stream =
        (fun () ->
          {
            feed = Option.some;
            finish = (fun () -> None);
            close = (fun () -> incr closed);
          });
    }
  in
  let leave name ?(compress = false) () =
    let body, report = counted [ "..." ] in
    closed := 0;
    run name
      (fun r ->
        let resp = S.response 200 body in
        return
          (if compress then S.compress_response ~encoders:[ encoder ] r resp
           else resp))
      (fun c ->
        send c "GET / HTTP/1.1\r\nHost: a\r\nAccept-Encoding: x\r\n\r\n";
        let* () = sleep 0.1 in
        c.down.gone <- true;
        c.up.eof <- true;
        let* () = sleep 1. in
        report ();
        if compress then print "encoder closed: %d" !closed;
        return ())
  in
  leave "release: the client leaves" ();
  leave "release: the client leaves, compressed" ~compress:true ()

(* {1 A client that leaves while the response's stream is quiet}

   The server cannot tell a client that has left from one that has only ended
   its side, short of writing to it: it takes the end of the client's side
   for its leaving, once the stream gives nothing for a second. *)

let count_events s =
  let rec go i n =
    match String.index_from_opt s i 'd' with
    | Some j when j + 5 <= String.length s && String.sub s j 5 = "data:" ->
        go (j + 5) (n + 1)
    | Some j -> go (j + 1) n
    | None -> n
  in
  go 0 0

(* A stream of events: [first], then one every [every] seconds, [count] of
   them, then nothing for ever. *)
let events ?(first = 1) ?(every = 0.) ?(count = 0) released =
  let n = ref 0 in
  let next () =
    incr n;
    if !n <= first then return (Some "data: x\n\n")
    else if !n <= first + count then
      let* () = sleep every in
      return (Some "data: y\n\n")
    else Vrun.wait (fun _ -> ignore)
  in
  S.stream ~release:(fun () -> incr released) next

let () =
  let quiet name ?(h2 = false) ?(gone = false) ?(at = 1.) ?every ?count () =
    let released = ref 0 in
    run name
      (fun _ -> return (S.response 200 (events ?every ?count released)))
      (fun c ->
        send c (if h2 then start () ^ get_frame 1 else get "/");
        let* () = sleep at in
        c.up.eof <- true;
        if gone then c.down.gone <- true;
        let since = Vrun.now () in
        let at d =
          let* () = sleep (since +. d -. Vrun.now ()) in
          print "  %g s after the end: connections %d, released %d" d
            (connections c) !released;
          return ()
        in
        let* () = at 0.5 in
        let* () = at 1.5 in
        let* () = at 3.5 in
        let* () = at 3600. in
        print "  events: %d" (count_events (received c));
        return ())
  in
  quiet "a quiet stream, HTTP/1.1, the client ends its side" ();
  quiet "a quiet stream, HTTP/1.1, the client is gone" ~gone:true ();
  quiet "a quiet stream, HTTP/2, the client ends its side" ~h2:true ();
  (* The end comes while the stream gives its pieces, then it is quiet. *)
  quiet "events, then quiet, HTTP/1.1, the end in between" ~at:0.5 ~every:0.2
    ~count:10 ();
  quiet "events, then quiet, HTTP/2, the end in between" ~h2:true ~at:0.5
    ~every:0.2 ~count:10 ()

(* What the client may still read once it has ended its side: a stream that
   gives its pieces, even slowly, as long as each comes within the second. *)
let () =
  let released = ref 0 in
  let slow =
    let n = ref 0 in
    fun () ->
      incr n;
      if !n > 4 then return None
      else
        let* () = sleep 0.5 in
        return (Some "data: y\n\n")
  in
  run "a slow stream, to a client that ended its side"
    (fun _ ->
      return (S.response 200 (S.stream ~release:(fun () -> incr released) slow)))
    (fun c ->
      send c (get "/");
      c.up.eof <- true;
      let* () = sleep 5. in
      let s = received c in
      print "events: %d, the end: %b, released: %d" (count_events s)
        (String.ends_with ~suffix:"0\r\n\r\n" s)
        !released;
      print "connections: %d" (connections c);
      return ())

(* The wait for a quiet stream's piece ends with its request, however that
   ends. *)
let () =
  let released = ref 0 in
  run "a quiet stream, HTTP/2, the client resets it"
    (fun _ -> return (S.response 200 (events released)))
    (fun c ->
      send c (start () ^ get_frame 1);
      let* () = sleep 1. in
      send c (rst_stream_frame ~stream:1 8);
      let* () = sleep 0.1 in
      print "released: %d" !released;
      return ());
  let released = ref 0 in
  run "a quiet stream, the server closes"
    (fun _ -> return (S.response 200 (events released)))
    (fun c ->
      send c (get "/");
      let* () = sleep 1. in
      S.close c.server;
      let* () = sleep 2. in
      print "released: %d, connections: %d" !released (connections c);
      return ())

(* {1 Interim statuses}

   The client would wait for a final response: the handler's mistake is a
   500. *)

let () =
  let released = ref 0 in
  h1 "a handler that answers 103"
    (fun _ -> return (S.response 103 (String "early")))
    (get "/" ^ get "/");
  h1 "a handler that answers 101 without an upgrade"
    (fun _ -> return (S.response 101 Empty))
    (get "/");
  h1 "a handler that answers 199 with a stream"
    (fun _ ->
      return
        (S.response 199
           (S.stream ~release:(fun () -> incr released) (fun () -> return None))))
    (get "/");
  print "released: %d" !released;
  run "a handler that answers 103, over HTTP/2"
    (fun _ -> return (S.response 103 Empty))
    (fun c ->
      send c (start () ^ get_frame 1);
      let* () = sleep 0.1 in
      print_frames (received c);
      return ())

(* {1 The TLS handshake of a driver, and the first head}

   They share [header_timeout]: the driver tells when the handshake
   started. *)

let () =
  let case name ?started () =
    print "== %s" name;
    Vrun.reset ();
    let server = S.create () ok in
    let pipe () : Vrun.pipe =
      { data = Buffer.create 256; eof = false; gone = false }
    in
    let up = pipe () and down = pipe () in
    let started = Option.map (fun d -> Vrun.now () -. d) started in
    Vrun.spawn () (fun () ->
        let socket : Vrun.socket =
          { server = Server.raw ignore; closed = false; link = Some (up, down) }
        in
        S.accept server
          ~close:(fun () -> Vrun.close socket)
          (fun place ->
            S.serve_tls ?started ~place server ~protocol:`Http1 socket));
    Vrun.run ~max_time:1e6 (fun () ->
        Buffer.add_string up.data "GET / HTTP/1.1\r\n";
        let* () = sleep 1.9 in
        print "at 1.9 s: connections %d" (S.connections server);
        let* () = sleep 0.2 in
        print "at 2.1 s: connections %d" (S.connections server);
        let* () = sleep 8. in
        print "at 10.1 s: connections %d" (S.connections server);
        up.eof <- true;
        down.gone <- true;
        sleep 10.)
  in
  case "a handshake of 8 s, then a head that does not end" ~started:8. ();
  case "a head that does not end, the handshake's time unknown" ()

(* {1 DATA on its way when the server reset the stream}

   The handler answers without reading the upload: the server resets the
   stream, and the client cannot take back what it sent meanwhile. That is
   not its error, within the stream's window. *)

(* The server's frames in [s], counted: RST_STREAM and GOAWAY by code. *)
let summary s =
  let counts = Hashtbl.create 8 in
  let order = ref [] in
  let add k =
    match Hashtbl.find_opt counts k with
    | Some n -> Hashtbl.replace counts k (n + 1)
    | None ->
        Hashtbl.add counts k 1;
        order := k :: !order
  in
  let rec go pos =
    if pos + 9 <= String.length s then (
      let len =
        (Int32.to_int (String.get_int32_be s pos) lsr 8) land 0xffffff
      in
      let code at =
        error_code_name (Int32.to_int (String.get_int32_be s (pos + 9 + at)))
      in
      (match Char.code s.[pos + 3] with
      | 3 -> add ("RST_STREAM(" ^ code 0 ^ ")")
      | 7 -> add ("GOAWAY(" ^ code 4 ^ ")")
      | _ -> ());
      go (pos + 9 + len))
  in
  go 0;
  List.iter
    (fun k -> print "  %s x %d" k (Hashtbl.find counts k))
    (List.rev !order)

let () =
  let refused name ?(uploads = 1) ?(past = 0) frame_size =
    let calls = ref [] in
    run name
      (fun r ->
        calls :=
          (Navette_kit.Method.to_string r.meth ^ " " ^ r.target) :: !calls;
        if r.meth = `POST then return (S.response 413 Empty) else ok r)
      (fun c ->
        send c (start ());
        let window = 1024 * 1024 in
        for i = 0 to uploads - 1 do
          let stream = (2 * i) + 1 in
          send c
            (headers_frame ~stream (hpack_block (std_post ~path:"/upload" ())));
          for _ = 1 to window / frame_size do
            send c
              (data_frame ~end_stream:false ~stream
                 (String.make frame_size 'x'))
          done;
          (* Past the stream's window: the client's error. *)
          for _ = 1 to past do
            send c (data_frame ~end_stream:false ~stream "x")
          done
        done;
        let* () = sleep 2. in
        send c
          (headers_frame ~end_stream:true
             ~stream:((2 * uploads) + 1)
             (hpack_block (std_get ~path:"/other" ())));
        let* () = sleep 3. in
        print "  handler calls: %s" (String.concat ", " (List.rev !calls));
        summary (received c);
        print "  connections after 5 s: %d" (connections c);
        return ())
  in
  refused "one refused upload, 1 MiB in flight in frames of 16 KiB" 16384;
  refused "one refused upload, 1 MiB in flight in frames of 4 KiB" 4096;
  refused "four refused uploads, 1 MiB each in flight in frames of 16 KiB"
    ~uploads:4 16384;
  refused "one refused upload, then 300 frames past its window" ~past:300 16384

(* Streams that the client skipped are closed: DATA on them is its error. *)
let () =
  run "DATA on streams that were never opened" ok (fun c ->
      send c (start () ^ get_frame 601);
      for i = 0 to 299 do
        send c (data_frame ~end_stream:false ~stream:((2 * i) + 1) "x")
      done;
      let* () = sleep 1. in
      summary (received c);
      print "  connections: %d" (connections c);
      return ())

(* {1 The connection's window}

   What a client may send of all its bodies together, before handlers read
   them: [connection_window], 4 MiB by default, past which it breaks flow
   control. *)

let () =
  let started = ref 0 in
  run "bodies that nobody reads, 1 MiB on each of 100 streams"
    (fun _ ->
      incr started;
      (* Like an event stream that has nothing to say yet. *)
      Vrun.wait (fun _ -> ignore))
    (fun c ->
      send c (start ());
      let* () = sleep 0.1 in
      let s = received c in
      (* The window that the server gives the connection: HTTP/2's initial
         one, and its WINDOW_UPDATE frames. *)
      let rec granted pos acc =
        if pos + 9 > String.length s then acc
        else
          let len =
            (Int32.to_int (String.get_int32_be s pos) lsr 8) land 0xffffff
          in
          let stream = Int32.to_int (String.get_int32_be s (pos + 5)) in
          let acc =
            if Char.code s.[pos + 3] = 8 && stream = 0 then
              acc + Int32.to_int (String.get_int32_be s (pos + 9))
            else acc
          in
          granted (pos + 9 + len) acc
      in
      print "  the connection's window: %d bytes" (granted 0 65535);
      (* One stream at a time, which the server takes before the next. *)
      let out = Buffer.create 1024 in
      let rec streams i =
        if i = 100 then return ()
        else
          let stream = (2 * i) + 1 in
          send c (headers_frame ~stream (h2_post ()));
          for _ = 1 to 64 do
            send c
              (data_frame ~end_stream:false ~stream (String.make 16384 'x'))
          done;
          let* () = sleep 0.01 in
          Buffer.add_string out (received c);
          streams (i + 1)
      in
      let* () = streams 0 in
      let* () = sleep 1. in
      print "  handlers started: %d, bytes left unread by the server: %d"
        !started (Buffer.length c.up.data);
      Buffer.add_string out (received c);
      summary (Buffer.contents out);
      print "  connections: %d" (connections c);
      return ())

(* {1 What [on_response] says of streams that are reset} *)

let () =
  print "== on_response, and streams reset";
  Vrun.reset ();
  (* Room for all that the window lets through: only the window holds it back. *)
  let capacity = !Vrun.pipe_capacity in
  Vrun.pipe_capacity := 200_000;
  let server =
    S.create ()
      ~on_response:(fun r sent ->
        print "%s: %d, %d bytes, complete: %b" r.target sent.status sent.bytes
          sent.complete)
      (fun r ->
        return
          (S.response 200
             (String
                (String.make (if r.target = "/large" then 100_000 else 5) 'x'))))
  in
  let pipe () : Vrun.pipe =
    { data = Buffer.create 256; eof = false; gone = false }
  in
  let up = pipe () and down = pipe () in
  Vrun.spawn () (fun () ->
      S.serve server
        { server = Server.raw ignore; closed = false; link = Some (up, down) });
  let c = { up; down; server } in
  Vrun.run ~max_time:1e6 (fun () ->
      send c
        (start ()
        ^ headers_frame ~end_stream:true ~stream:1 (h2_get ~path:"/large" ()));
      let* () = sleep 0.1 in
      ignore (received c : string);
      print "the client resets the stream, which waits for its window";
      send c (rst_stream_frame ~stream:1 8);
      let* () = sleep 0.1 in
      print "a response before the end of an upload";
      send c (window_update_frame ~stream:0 100_000l);
      send c
        (headers_frame ~end_stream:false ~stream:3 (h2_get ~path:"/early" ()));
      let* () = sleep 0.1 in
      print_frames (received c);
      up.eof <- true;
      sleep 10.);
  Vrun.pipe_capacity := capacity
