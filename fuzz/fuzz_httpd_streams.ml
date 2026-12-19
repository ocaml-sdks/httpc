(* Stateful multi-stream, multi-connection fuzzer for Httpd.Server over Vrun —
   the server counterpart to fuzz_streams.ml.

   Byte 0 sets the scene:
   - bit 0: protocol mode (0 = HTTP/2, 1 = HTTP/1.1)
   - bit 1: serve_tls (https = true) vs cleartext serve (https = false)
   - bit 2: short timeouts (header/idle/read/write)
   - bits 3..4: max_concurrent_streams (1, 2, 8, 16)
   - bit 5: max_connections (1 vs 3)
   - bit 6: small pipe_capacity (4096 vs 1 MiB) for backpressure
   - bit 7: shutdown via S.drain vs S.close

   Then each 3 bytes are a scripted step (op, target, arg), up to 160 steps:
   - Open/close/drop client connections (up to 3 concurrent connections)
   - Pause/resume client reading from the server (backpressure)
   - Over HTTP/2: open streams (HEADERS + optional CONTINUATION) targeting
     /echo, /large, /stream, /early, /abort, /fail, /small, with optional
     Expect: 100-continue / Expect: unknown; send DATA chunks (with
     deterministic payload or padding), trailing HEADERS, RST_STREAM,
     WINDOW_UPDATE, SETTINGS, PING, GOAWAY, or malformed/rate-limit frames
   - Over HTTP/1.1: send GET/POST/HEAD requests (Content-Length, chunked +
     trailers, Expect: 100-continue, Expect: unknown, pipelined requests,
     101 Upgrade + post-101 bytes), stream request body chunks, send
     upgraded raw payloads, or send malformed bytes
   - Drive server-side handlers: read next request-body chunk (Body.next /
     Body.next_slice), push /stream response chunks (or end / raise), abort
     request body, trigger S.drain or S.close mid-run
   - Advance virtual time to exercise header/idle/read/write/drain timeouts

   Invariants checked on every run:
   - No unhandled exception escapes; the run finishes and settles cleanly.
   - S.connections server = 0 and no timers remain after settling.
   - Every delivered request obeys config.protocols and req.https.
   - Over HTTP/2: server frames are well-formed; HPACK response headers &
     trailers decode and contain valid names/values with no forbidden H2
     headers (connection, transfer-encoding, keep-alive, upgrade); server
     DATA frames obey client flow-control windows; completed /echo and
     /large responses match the exact expected bytes.
   - Over HTTP/1.1: upgraded /upgrade echo sessions return a prefix of the
     sent upgraded bytes (and the exact bytes once closed cleanly). *)

open Httpc_test_support
module S = Httpd.Server.Make (Vrun)

let current = ref ""
let show = Sys.getenv_opt "SHOW" <> None
let say fmt = Printf.ksprintf (fun m -> if show then prerr_endline m) fmt

let abort fmt =
  Printf.ksprintf
    (fun m ->
      prerr_endline m;
      if !current <> "" then prerr_endline ("in " ^ !current);
      flush stderr;
      Unix.kill (Unix.getpid ()) Sys.sigabrt;
      exit 3)
    fmt

let ( let* ) = Vrun.bind
let return = Vrun.return
let pause d = Vrun.wait (fun k -> Vrun.timer () d (fun () -> k ()))

let u32 n =
  let b = Bytes.create 4 in
  Bytes.set_int32_be b 0 (Int32.of_int n);
  Bytes.to_string b

let u16 n =
  let b = Bytes.create 2 in
  Bytes.set_uint16_be b 0 n;
  Bytes.to_string b

let preface = "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"

(* Deterministic request/response byte patterns to detect corruption or
   cross-stream mixing. *)
let req_byte id j = Char.chr (33 + (((id * 11) + (j * 5)) mod 90))
let large_len = 32_768
let large_payload = String.init large_len (fun j -> Char.chr (65 + (j mod 26)))

let valid_h2_name n =
  n <> ""
  && String.for_all
       (function
         | 'a' .. 'z' | '0' .. '9' -> true
         | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^'
         | '_' | '`' | '|' | '~' ->
             true
         | _ -> false)
       n

let valid_h2_value v =
  String.for_all (function '\000' | '\r' | '\n' -> false | _ -> true) v

let forbidden_h2_header = function
  | "connection" | "keep-alive" | "proxy-connection" | "transfer-encoding"
  | "upgrade" ->
      true
  | _ -> false

let check_h2_headers ~what hs =
  List.iter
    (fun (n, v) ->
      let name_ok = valid_h2_name n || (what = "response" && n = ":status") in
      if not (name_ok && valid_h2_value v) then
        abort "server sent invalid H2 %s header %S: %S" what n v;
      if forbidden_h2_header n then
        abort "server sent forbidden H2 %s header %S" what n)
    hs

(* {1 Server-side scripted state} *)

type stream_ctrl = {
  chunks : [ `Chunk of string | `End | `Raise ] Queue.t;
  mutable waiter : ([ `Chunk of string | `End | `Raise ] -> unit) option;
  mutable ended : bool;
}

let push_stream_ctrl sc item =
  if not sc.ended then (
    (match item with `End | `Raise -> sc.ended <- true | `Chunk _ -> ());
    match sc.waiter with
    | Some k ->
        sc.waiter <- None;
        k item
    | None -> Queue.push item sc.chunks)

let next_stream_ctrl sc () =
  let handle = function
    | `Chunk s -> return (Some s)
    | `End -> return None
    | `Raise -> Vrun.fail (Failure "stream boom")
  in
  match Queue.take_opt sc.chunks with
  | Some item -> handle item
  | None ->
      let* item =
        Vrun.wait (fun k ->
            sc.waiter <- Some k;
            fun () -> sc.waiter <- None)
      in
      handle item

type srv_req = {
  body : S.Body.t;
  mutable aborted : bool;
  mutable step_waiter : (bool -> unit) option;
  steps : bool Queue.t;
  mutable auto_drain : bool;
}

let advance_srv_req sr ~use_slice =
  match sr.step_waiter with
  | Some k ->
      sr.step_waiter <- None;
      k use_slice
  | None -> Queue.push use_slice sr.steps

let wait_srv_step sr =
  if sr.auto_drain then return false
  else
    match Queue.take_opt sr.steps with
    | Some b -> return b
    | None ->
        Vrun.wait (fun k ->
            sr.step_waiter <- Some k;
            fun () -> sr.step_waiter <- None)

(* {1 Client-side connection & protocol oracles} *)

type h2_stream = {
  sid : int;
  kind : string;
  head : bool;
  sent_data : Buffer.t;
  mutable c_ended : bool;
  mutable s_ended : bool;
  mutable status : int option;
  got_data : Buffer.t;
  mutable sent_window_updates : int;
  mutable received_data : int;
  mutable reset : bool;
}

type h1_state = {
  raw_got : Buffer.t;
  mutable upgraded : bool;
  upgrade_sent : Buffer.t;
  mutable pending_fixed : int;
  mutable in_chunked : bool;
}

type client_conn = {
  cid : int;
  up : Vrun.pipe;
  down : Vrun.pipe;
  cli_sock : Vrun.socket;
  mutable closed_up : bool;
  mutable dropped : bool;
  mutable paused : bool;
  mutable resume_waiter : (unit -> unit) option;
  (* HTTP/2 client state *)
  enc : Hpack.Encoder.t;
  dec : Hpack.Decoder.t;
  mutable next_sid : int;
  mutable h2_streams : h2_stream list;
  mutable h2_buf : string;
  mutable h2_block : (int * int * Buffer.t) option;
  mutable h2_conn_recv_window : int;
  mutable h2_acked_init_window : int;
  h2_pending_init_windows : int Queue.t;
  (* HTTP/1.1 client state *)
  h1 : h1_state;
}

let encode_h2 c hs =
  let f = Faraday.create 128 in
  Hpack.Encoder.start_block c.enc f;
  List.iter
    (fun (name, value) ->
      Hpack.Encoder.encode_header c.enc f
        { Hpack.name; value; sensitive = false })
    hs;
  Faraday.serialize_to_string f

let send_raw c s =
  if (not c.closed_up) && not c.dropped then Buffer.add_string c.up.data s

let close_up c =
  if not c.closed_up then (
    c.closed_up <- true;
    c.up.eof <- true)

let drop_conn c =
  if not c.dropped then (
    c.dropped <- true;
    c.up.eof <- true;
    c.down.gone <- true;
    c.cli_sock.closed <- true;
    match c.resume_waiter with
    | Some k ->
        c.resume_waiter <- None;
        k ()
    | None -> ())

let set_paused c p =
  c.paused <- p;
  if not p then
    match c.resume_waiter with
    | Some k ->
        c.resume_waiter <- None;
        k ()
    | None -> ()

let find_stream c sid = List.find_opt (fun s -> s.sid = sid) c.h2_streams

(* The largest initial stream window the server may currently be using: the
   last acknowledged SETTINGS value or any unacknowledged SETTINGS still in
   flight. *)
let eff_stream_init_window c =
  Queue.fold max c.h2_acked_init_window c.h2_pending_init_windows

let finish_h2_header_block c sid flags block =
  let hs =
    match
      Angstrom.parse_string ~consume:All
        (Hpack.Decoder.decode_headers c.dec)
        block
    with
    | Ok (Ok hs) -> List.map (fun { Hpack.name; value; _ } -> (name, value)) hs
    | _ -> abort "conn %d: server sent invalid HPACK on stream %d" c.cid sid
  in
  let is_status = List.mem_assoc ":status" hs in
  let what = if is_status then "response" else "trailers" in
  check_h2_headers ~what hs;
  match find_stream c sid with
  | None -> ()
  | Some st ->
      if st.s_ended then
        abort "conn %d stream %d: server sent HEADERS after END_STREAM" c.cid
          sid;
      (match List.assoc_opt ":status" hs with
      | Some code_s -> (
          match int_of_string_opt code_s with
          | Some code -> if code >= 200 then st.status <- Some code
          | None -> abort "conn %d: non-numeric :status %S" c.cid code_s)
      | None -> ());
      if flags land 1 <> 0 then (
        st.s_ended <- true;
        (* Verify exact response body for deterministic completed streams. *)
        if (not st.reset) && st.c_ended then
          if st.head then (
            if Buffer.length st.got_data <> 0 then
              abort "conn %d stream %d HEAD response had %d bytes" c.cid sid
                (Buffer.length st.got_data))
          else
            match (st.kind, st.status) with
            | "/echo", Some 200 ->
                let got = Buffer.contents st.got_data
                and exp = Buffer.contents st.sent_data in
                if got <> exp then
                  abort
                    "conn %d stream %d /echo mismatch: got %d B, expected %d B"
                    c.cid sid (String.length got) (String.length exp)
            | "/large", Some 200 ->
                let got = Buffer.contents st.got_data in
                if got <> large_payload then
                  abort
                    "conn %d stream %d /large mismatch: got %d B, expected %d B"
                    c.cid sid (String.length got) large_len
            | _ -> ())

let process_h2_frame c typ flags sid payload =
  let len = String.length payload in
  (* Enforce CONTINUATION ordering: while a header block is open, only
     CONTINUATION for that same stream is allowed. *)
  (match c.h2_block with
  | Some (bsid, _, _) when typ <> 9 || sid <> bsid ->
      abort
        "conn %d: server interleaved frame %d (stream %d) during CONTINUATION \
         on stream %d"
        c.cid typ sid bsid
  | _ -> ());
  match typ with
  | 0 -> (
      (* DATA *)
      if sid = 0 then abort "conn %d: server sent DATA on stream 0" c.cid;
      c.h2_conn_recv_window <- c.h2_conn_recv_window - len;
      if c.h2_conn_recv_window < 0 then
        abort "conn %d: server exceeded connection flow-control window (%d)"
          c.cid c.h2_conn_recv_window;
      let data =
        if flags land 8 <> 0 then (
          if len = 0 then abort "conn %d: server sent padded DATA len 0" c.cid;
          let pad = Char.code payload.[0] in
          if pad >= len then abort "conn %d: server sent invalid DATA pad" c.cid;
          String.sub payload 1 (len - 1 - pad))
        else payload
      in
      match find_stream c sid with
      | None -> ()
      | Some st ->
          if st.s_ended then
            abort "conn %d stream %d: server sent DATA after END_STREAM" c.cid
              sid;
          st.received_data <- st.received_data + len;
          let max_window = eff_stream_init_window c + st.sent_window_updates in
          if len > 0 && st.received_data > max_window then
            abort
              "conn %d stream %d: server exceeded stream window (received %d > \
               window %d)"
              c.cid sid st.received_data max_window;
          Buffer.add_string st.got_data data;
          if flags land 1 <> 0 then (
            st.s_ended <- true;
            if (not st.reset) && st.c_ended then
              if st.head then (
                if Buffer.length st.got_data <> 0 then
                  abort "conn %d stream %d HEAD response had %d bytes" c.cid sid
                    (Buffer.length st.got_data))
              else
                match (st.kind, st.status) with
                | "/echo", Some 200 ->
                    let got = Buffer.contents st.got_data
                    and exp = Buffer.contents st.sent_data in
                    if got <> exp then
                      abort
                        "conn %d stream %d /echo mismatch: got %d B, expected \
                         %d B"
                        c.cid sid (String.length got) (String.length exp)
                | "/large", Some 200 ->
                    let got = Buffer.contents st.got_data in
                    if got <> large_payload then
                      abort
                        "conn %d stream %d /large mismatch: got %d B, expected \
                         %d B"
                        c.cid sid (String.length got) large_len
                | _ -> ()))
  | 1 ->
      (* HEADERS *)
      if sid = 0 then abort "conn %d: server sent HEADERS on stream 0" c.cid;
      let off = ref 0 and end_off = ref len in
      if flags land 8 <> 0 then (
        if !off >= !end_off then
          abort "conn %d: server sent padded HEADERS len 0" c.cid;
        let pad = Char.code payload.[!off] in
        incr off;
        end_off := !end_off - pad);
      if flags land 32 <> 0 then off := !off + 5;
      if !off > !end_off then
        abort "conn %d: server sent malformed HEADERS framing" c.cid;
      let frag = String.sub payload !off (!end_off - !off) in
      if flags land 4 <> 0 then finish_h2_header_block c sid flags frag
      else
        let b = Buffer.create (String.length frag) in
        Buffer.add_string b frag;
        c.h2_block <- Some (sid, flags, b)
  | 9 -> (
      (* CONTINUATION *)
      match c.h2_block with
      | None -> abort "conn %d: unexpected CONTINUATION from server" c.cid
      | Some (bsid, hflags, b) ->
          Buffer.add_string b payload;
          if flags land 4 <> 0 then (
            c.h2_block <- None;
            finish_h2_header_block c bsid hflags (Buffer.contents b)))
  | 3 -> (
      (* RST_STREAM *)
      if len <> 4 || sid = 0 then
        abort "conn %d: malformed RST_STREAM from server" c.cid;
      match find_stream c sid with
      | Some st ->
          st.reset <- true;
          st.s_ended <- true
      | None -> ())
  | 4 ->
      (* SETTINGS *)
      if sid <> 0 || len mod 6 <> 0 then
        abort "conn %d: malformed SETTINGS from server" c.cid;
      if flags land 1 = 0 then
        (* Acknowledge server SETTINGS. *)
        send_raw c (Server.frame ~typ:4 ~flags:1 ~stream:0 "")
      else if not (Queue.is_empty c.h2_pending_init_windows) then
        c.h2_acked_init_window <- Queue.take c.h2_pending_init_windows
  | 6 ->
      (* PING *)
      if sid <> 0 || len <> 8 then
        abort "conn %d: malformed PING from server" c.cid;
      if flags land 1 = 0 then
        send_raw c (Server.frame ~typ:6 ~flags:1 ~stream:0 payload)
  | 7 ->
      (* GOAWAY *)
      if sid <> 0 || len < 8 then
        abort "conn %d: malformed GOAWAY from server" c.cid
  | 8 ->
      (* WINDOW_UPDATE *)
      if len <> 4 then
        abort "conn %d: malformed WINDOW_UPDATE from server" c.cid
  | _ -> ()

let feed_h2_server_bytes c chunk =
  c.h2_buf <- c.h2_buf ^ chunk;
  let rec loop () =
    let n = String.length c.h2_buf in
    if n >= 9 then
      let flen =
        (Char.code c.h2_buf.[0] lsl 16)
        lor (Char.code c.h2_buf.[1] lsl 8)
        lor Char.code c.h2_buf.[2]
      in
      if n >= 9 + flen then (
        let typ = Char.code c.h2_buf.[3] in
        let flags = Char.code c.h2_buf.[4] in
        let sid =
          Int32.to_int (String.get_int32_be c.h2_buf 5) land 0x7fffffff
        in
        let payload = String.sub c.h2_buf 9 flen in
        c.h2_buf <- String.sub c.h2_buf (9 + flen) (n - 9 - flen);
        process_h2_frame c typ flags sid payload;
        loop ())
  in
  loop ()

let start_client_reader ~h2 c =
  let buf = Bigstringaf.create 4096 in
  Vrun.spawn () (fun () ->
      let rec loop () =
        if c.dropped then return ()
        else if c.paused then
          let* () =
            Vrun.wait (fun k ->
                c.resume_waiter <- Some k;
                fun () -> c.resume_waiter <- None)
          in
          loop ()
        else
          let* r =
            Vrun.catch
              (fun () ->
                let* n = Vrun.read c.cli_sock buf ~off:0 ~len:4096 in
                return (Ok n))
              (fun _ -> return (Error ()))
          in
          match r with
          | Ok 0 | Error () -> return ()
          | Ok n ->
              let s = Bigstringaf.substring buf ~off:0 ~len:n in
              if h2 then feed_h2_server_bytes c s
              else Buffer.add_string c.h1.raw_got s;
              loop ()
      in
      loop ())

let check_h1_upgrade_echo c =
  if c.h1.upgraded then
    let raw = Buffer.contents c.h1.raw_got in
    let marker = "\r\n\r\n" in
    let n = String.length raw in
    let rec find i =
      if i + 4 > n then None
      else if String.sub raw i 4 = marker then Some (i + 4)
      else find (i + 1)
    in
    match find 0 with
    | Some body_off when String.starts_with ~prefix:"HTTP/1.1 101 " raw ->
        let echoed = String.sub raw body_off (n - body_off) in
        let sent = Buffer.contents c.h1.upgrade_sent in
        let el = String.length echoed and sl = String.length sent in
        if el > sl || String.sub sent 0 el <> echoed then
          abort "conn %d: upgraded echo mismatch: got %S, sent prefix %S" c.cid
            echoed sent
    | _ -> ()

let nth_mod l k =
  match l with [] -> None | _ -> Some (List.nth l (k mod List.length l))

let targets =
  [| "/echo"; "/large"; "/stream"; "/early"; "/abort"; "/fail"; "/small" |]

let h1_targets =
  [|
    "/echo";
    "/large";
    "/stream";
    "/early";
    "/abort";
    "/fail";
    "/small";
    "/upgrade";
  |]

let run input =
  let flags = Char.code input.[0] in
  let h1_mode = flags land 1 <> 0 in
  let h2 = not h1_mode in
  let use_serve_tls = flags land 2 <> 0 in
  let short = flags land 4 <> 0 in
  let max_concurrent_streams = [| 1; 2; 8; 16 |].((flags lsr 3) land 3) in
  let max_connections = if flags land 32 <> 0 then 3 else 1 in
  let small_pipe = flags land 64 <> 0 in
  let use_drain = flags land 128 <> 0 in
  let protocols =
    if use_serve_tls then if h2 then [ `Http2 ] else [ `Http1 ]
    else [ `Http1; `Http2 ]
  in
  let config : Httpd.Server.config =
    let c =
      {
        Httpd.Server.default_config with
        protocols;
        max_concurrent_streams;
        max_connections;
        stream_window = 65535;
      }
    in
    if short then
      {
        c with
        header_timeout = 1.;
        idle_timeout = 2.;
        read_timeout = 1.;
        write_timeout = 1.;
      }
    else c
  in
  Vrun.reset ();
  Vrun.pipe_capacity := if small_pipe then 4096 else 1024 * 1024;
  let conns : client_conn list ref = ref [] in
  let srv_reqs : srv_req list ref = ref [] in
  let stream_ctrls : stream_ctrl list ref = ref [] in
  let active_serves = ref 0 in
  let errors = ref 0 in
  let draining = ref false in
  let next_cid = ref 0 in
  let handler (req : S.request) =
    if req.https <> use_serve_tls then
      abort "req.https=%b, expected %b" req.https use_serve_tls;
    if not (List.mem req.protocol protocols) then
      abort "req.protocol not allowed by config";
    if h2 && req.protocol <> `Http2 then abort "expected Http2 request";
    if h1_mode && req.protocol <> `Http1 then abort "expected Http1 request";
    let read_scripted () =
      let sr =
        {
          body = req.body;
          aborted = false;
          step_waiter = None;
          steps = Queue.create ();
          auto_drain = false;
        }
      in
      srv_reqs := sr :: !srv_reqs;
      let buf = Buffer.create 64 in
      let rec loop () =
        let* use_slice = wait_srv_step sr in
        if sr.aborted then return (Error (`Ended "aborted"))
        else if use_slice then
          let* r = S.Body.next_slice req.body in
          match r with
          | Ok (Some { buf = b; off; len }) ->
              Buffer.add_string buf (Bigstringaf.substring b ~off ~len);
              loop ()
          | Ok None -> return (Ok (Buffer.contents buf))
          | Error e -> return (Error e)
        else
          let* r = S.Body.next req.body in
          match r with
          | Ok (Some s) ->
              Buffer.add_string buf s;
              loop ()
          | Ok None -> return (Ok (Buffer.contents buf))
          | Error e -> return (Error e)
      in
      loop ()
    in
    match req.target with
    | "/echo" -> (
        let* r = read_scripted () in
        match r with
        | Ok s ->
            let trailers () =
              return [ ("x-echo-len", string_of_int (String.length s)) ]
            in
            return (S.response ~trailers 200 (String s))
        | Error `Too_large -> return (S.response 413 Empty)
        | Error (`Ended _) -> return (S.response 400 Empty))
    | "/large" ->
        let* _ = S.Body.to_string ~max:65536 req.body in
        return (S.response 200 (String large_payload))
    | "/stream" ->
        let sc = { chunks = Queue.create (); waiter = None; ended = false } in
        stream_ctrls := sc :: !stream_ctrls;
        let trailers () = return [ ("x-tr", "ok") ] in
        return
          (S.response ~trailers 200
             (Stream { length = None; next = next_stream_ctrl sc }))
    | "/early" -> return (S.response 200 (String "early"))
    | "/abort" ->
        S.Body.abort req.body;
        return (S.response 200 Empty)
    | "/fail" -> failwith "handler boom"
    | "/small" -> (
        let* b = S.Body.to_string ~max:16 req.body in
        match b with
        | Ok s -> return (S.response 200 (String s))
        | Error `Too_large -> return (S.response 413 (String "too large"))
        | Error (`Ended _) -> return (S.response 400 Empty))
    | "/upgrade" when req.protocol = `Http1 ->
        let* _ = S.Body.to_string ~max:1024 req.body in
        return
          (S.upgrade ~protocol:"echo" (fun u ->
               let rec echo_loop i =
                 let* r =
                   if i mod 2 = 0 then
                     let* x = S.Upgraded.read u in
                     return x
                   else
                     let* x = S.Upgraded.read_slice u in
                     match x with
                     | Ok (Some { buf; off; len }) ->
                         return
                           (Ok (Some (Bigstringaf.substring buf ~off ~len)))
                     | Ok None -> return (Ok None)
                     | Error e -> return (Error e)
                 in
                 match r with
                 | Ok (Some s) -> (
                     let* w = S.Upgraded.write u s in
                     match w with
                     | Ok () -> echo_loop (i + 1)
                     | Error _ -> return ())
                 | Ok None | Error _ ->
                     S.Upgraded.close u;
                     return ()
               in
               echo_loop 0))
    | _ -> (
        let* b = S.Body.to_string ~max:65536 req.body in
        match b with
        | Ok s -> return (S.response 200 (String s))
        | Error `Too_large -> return (S.response 413 Empty)
        | Error (`Ended _) -> return (S.response 400 Empty))
  in
  let server = S.create ~config ~on_error:(fun _ -> incr errors) () handler in
  let open_conn () =
    if List.length !conns < 3 then (
      incr next_cid;
      let cid = !next_cid in
      let up : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      in
      let placeholder = Server.raw ignore in
      let srv_sock : Vrun.socket =
        { server = placeholder; closed = false; link = Some (up, down) }
      and cli_sock : Vrun.socket =
        { server = placeholder; closed = false; link = Some (down, up) }
      in
      let c =
        {
          cid;
          up;
          down;
          cli_sock;
          closed_up = false;
          dropped = false;
          paused = false;
          resume_waiter = None;
          enc = Hpack.Encoder.create 4096;
          dec = Hpack.Decoder.create 4096;
          next_sid = 1;
          h2_streams = [];
          h2_buf = "";
          h2_block = None;
          h2_conn_recv_window = 65535;
          h2_acked_init_window = 65535;
          h2_pending_init_windows = Queue.create ();
          h1 =
            {
              raw_got = Buffer.create 128;
              upgraded = false;
              upgrade_sent = Buffer.create 64;
              pending_fixed = 0;
              in_chunked = false;
            };
        }
      in
      conns := c :: !conns;
      if h2 then (
        Queue.push 65535 c.h2_pending_init_windows;
        send_raw c (preface ^ Server.frame ~typ:4 ~flags:0 ~stream:0 ""));
      start_client_reader ~h2 c;
      incr active_serves;
      Vrun.spawn () (fun () ->
          let* () =
            if use_serve_tls then
              S.serve_tls server
                ~protocol:(if h2 then `Http2 else `Http1)
                srv_sock
            else S.serve server srv_sock
          in
          decr active_serves;
          return ()))
  in
  let op_h2_headers c ~target ~arg =
    if (not c.closed_up) && not c.dropped then (
      let sid = c.next_sid in
      c.next_sid <- sid + 2;
      let path = targets.(target mod Array.length targets) in
      let meth =
        match arg land 3 with
        | 0 -> "GET"
        | 1 -> "POST"
        | 2 -> "HEAD"
        | _ -> "PUT"
      in
      let end_stream = arg land 4 <> 0 in
      let expect_hdr =
        match (arg lsr 3) land 3 with
        | 1 -> [ ("expect", "100-continue") ]
        | 2 -> [ ("expect", "unknown-token") ]
        | _ -> []
      in
      let split_cont = arg land 32 <> 0 in
      let hs =
        [
          (":method", meth);
          (":scheme", if use_serve_tls then "https" else "http");
          (":authority", "example.test");
          (":path", path);
        ]
        @ expect_hdr
      in
      let block = encode_h2 c hs in
      let flags_es = if end_stream then 1 else 0 in
      if split_cont && String.length block > 1 then (
        let cut = String.length block / 2 in
        let b1 = String.sub block 0 cut
        and b2 = String.sub block cut (String.length block - cut) in
        send_raw c (Server.frame ~typ:1 ~flags:flags_es ~stream:sid b1);
        send_raw c (Server.frame ~typ:9 ~flags:4 ~stream:sid b2))
      else
        send_raw c
          (Server.frame ~typ:1 ~flags:(flags_es lor 4) ~stream:sid block);
      let st =
        {
          sid;
          kind = path;
          head = meth = "HEAD";
          sent_data = Buffer.create 32;
          c_ended = end_stream;
          s_ended = false;
          status = None;
          got_data = Buffer.create 32;
          sent_window_updates = 0;
          received_data = 0;
          reset = false;
        }
      in
      c.h2_streams <- st :: c.h2_streams)
  in
  let op_h2_data c ~target ~arg =
    if (not c.closed_up) && not c.dropped then
      match nth_mod (List.rev c.h2_streams) target with
      | None -> ()
      | Some st when st.c_ended -> ()
      | Some st ->
          let n = arg land 63 in
          let off = Buffer.length st.sent_data in
          let payload = String.init n (fun j -> req_byte st.sid (off + j)) in
          Buffer.add_string st.sent_data payload;
          let end_stream = arg land 64 <> 0 in
          let padded = arg land 128 <> 0 in
          let f_flags =
            (if end_stream then 1 else 0) lor if padded then 8 else 0
          in
          let wire_payload =
            if padded then "\002" ^ payload ^ "\000\000" else payload
          in
          if end_stream then st.c_ended <- true;
          send_raw c
            (Server.frame ~typ:0 ~flags:f_flags ~stream:st.sid wire_payload)
  in
  let op_h2_trailers c ~target =
    if (not c.closed_up) && not c.dropped then
      match nth_mod (List.rev c.h2_streams) target with
      | None -> ()
      | Some st when st.c_ended -> ()
      | Some st ->
          st.c_ended <- true;
          let block = encode_h2 c [ ("x-client-trailer", "yes") ] in
          send_raw c (Server.frame ~typ:1 ~flags:5 ~stream:st.sid block)
  in
  let op_h2_rst c ~target ~arg =
    if (not c.closed_up) && not c.dropped then
      match nth_mod (List.rev c.h2_streams) target with
      | None -> ()
      | Some st ->
          st.reset <- true;
          st.c_ended <- true;
          send_raw c (Server.rst_stream ~stream:st.sid ~code:(arg land 15))
  in
  let op_h2_window c ~target ~arg =
    if (not c.closed_up) && not c.dropped then
      let inc = 1 + (arg land 63 * 1024) in
      if arg land 64 = 0 then (
        c.h2_conn_recv_window <- c.h2_conn_recv_window + inc;
        send_raw c (Server.frame ~typ:8 ~flags:0 ~stream:0 (u32 inc)))
      else
        match nth_mod (List.rev c.h2_streams) target with
        | None -> ()
        | Some st ->
            st.sent_window_updates <- st.sent_window_updates + inc;
            send_raw c (Server.frame ~typ:8 ~flags:0 ~stream:st.sid (u32 inc))
  in
  let op_h2_settings c ~arg =
    if (not c.closed_up) && not c.dropped then (
      let new_w = [| 0; 1024; 16384; 65535; 131072 |].(arg mod 5) in
      Queue.push new_w c.h2_pending_init_windows;
      send_raw c (Server.frame ~typ:4 ~flags:0 ~stream:0 (u16 4 ^ u32 new_w)))
  in
  let op_h2_malformed c ~arg =
    let sid = max 1 (c.next_sid - 2) in
    let f =
      match arg mod 10 with
      | 0 -> Server.frame ~typ:6 ~flags:0 ~stream:0 "12345678" (* PING *)
      | 1 -> Server.frame ~typ:0 ~flags:0 ~stream:sid "" (* 0-len non-ES DATA *)
      | 2 -> Server.frame ~typ:7 ~flags:0 ~stream:0 (u32 0 ^ u32 0) (* GOAWAY *)
      | 3 ->
          Server.frame ~typ:2 ~flags:0 ~stream:sid (u32 0 ^ "\010")
          (* PRIORITY *)
      | 4 -> Server.frame ~typ:0xfe ~flags:0 ~stream:0 "unknown"
      | 5 ->
          Server.frame ~typ:1 ~flags:5 ~stream:sid
            "\xff\xff\xff" (* bad HPACK *)
      | 6 ->
          Server.frame ~typ:8 ~flags:0 ~stream:0 (u32 0) (* 0 WINDOW_UPDATE *)
      | 7 ->
          Server.frame ~typ:4 ~flags:0 ~stream:0
            "\000\004\000" (* bad SETTINGS len *)
      | 8 -> Server.frame ~typ:6 ~flags:0 ~stream:0 "short" (* bad PING len *)
      | _ ->
          (* Burst of 12 PINGs to exercise control-frame rate limiting. *)
          String.concat ""
            (List.init 12 (fun _ ->
                 Server.frame ~typ:6 ~flags:0 ~stream:0 "burstpng"))
    in
    send_raw c f
  in
  let op_h1_request c ~target ~arg =
    if (not c.closed_up) && not c.dropped then
      if c.h1.upgraded then (
        let chunk =
          String.init (1 + (arg land 31)) (fun j -> req_byte c.cid j)
        in
        Buffer.add_string c.h1.upgrade_sent chunk;
        send_raw c chunk)
      else if c.h1.pending_fixed > 0 then (
        let take = min c.h1.pending_fixed (1 + (arg land 31)) in
        c.h1.pending_fixed <- c.h1.pending_fixed - take;
        send_raw c (String.make take 'b'))
      else if c.h1.in_chunked then
        if arg land 1 = 0 then
          let n = 1 + (arg land 15) in
          send_raw c (Printf.sprintf "%x\r\n%s\r\n" n (String.make n 'c'))
        else (
          c.h1.in_chunked <- false;
          send_raw c "0\r\nX-Trailer: 1\r\n\r\n")
      else
        let path = h1_targets.(target mod Array.length h1_targets) in
        if path = "/upgrade" then (
          c.h1.upgraded <- true;
          let leftover =
            if arg land 1 <> 0 then (
              let s = "pipelined-ws-bytes" in
              Buffer.add_string c.h1.upgrade_sent s;
              s)
            else ""
          in
          send_raw c
            ("GET /upgrade HTTP/1.1\r\n\
              Host: example.test\r\n\
              Connection: Upgrade\r\n\
              Upgrade: echo\r\n\
              \r\n" ^ leftover))
        else
          match arg mod 6 with
          | 0 ->
              send_raw c
                (Printf.sprintf "GET %s HTTP/1.1\r\nHost: example.test\r\n\r\n"
                   path)
          | 1 ->
              let len = 1 + (arg land 31) in
              let partial = arg land 64 <> 0 in
              let body =
                if partial then (
                  let first = len / 2 in
                  c.h1.pending_fixed <- len - first;
                  String.make first 'a')
                else String.make len 'a'
              in
              send_raw c
                (Printf.sprintf
                   "POST %s HTTP/1.1\r\n\
                    Host: example.test\r\n\
                    Content-Length: %d\r\n\
                    \r\n\
                    %s"
                   path len body)
          | 2 ->
              c.h1.in_chunked <- true;
              send_raw c
                (Printf.sprintf
                   "POST %s HTTP/1.1\r\n\
                    Host: example.test\r\n\
                    Transfer-Encoding: chunked\r\n\
                    \r\n"
                   path)
          | 3 ->
              let len = 8 in
              let send_now = arg land 64 <> 0 in
              if not send_now then c.h1.pending_fixed <- len;
              send_raw c
                (Printf.sprintf
                   "POST %s HTTP/1.1\r\n\
                    Host: example.test\r\n\
                    Expect: 100-continue\r\n\
                    Content-Length: %d\r\n\
                    \r\n\
                    %s"
                   path len
                   (if send_now then String.make len 'e' else ""))
          | 4 ->
              send_raw c
                (Printf.sprintf
                   "POST %s HTTP/1.1\r\n\
                    Host: example.test\r\n\
                    Expect: bogus\r\n\
                    Content-Length: 3\r\n\
                    \r\n\
                    abc"
                   path)
          | _ ->
              send_raw c
                (Printf.sprintf "HEAD %s HTTP/1.1\r\nHost: example.test\r\n\r\n"
                   path)
  in
  let steps = min 160 ((String.length input - 1) / 3) in
  let step k =
    let b j = Char.code input.[1 + (3 * k) + j] in
    let op = b 0 mod 18 and target = b 1 and arg = b 2 in
    say "step %d: op=%d target=%d arg=%d t=%g" k op target arg (Vrun.now ());
    let c = nth_mod (List.rev !conns) target in
    match op with
    | 0 ->
        open_conn ();
        return ()
    | 1 | 2 ->
        Option.iter
          (fun c ->
            if h2 then op_h2_headers c ~target ~arg
            else op_h1_request c ~target ~arg)
          c;
        return ()
    | 3 | 4 ->
        Option.iter
          (fun c ->
            if h2 then op_h2_data c ~target ~arg
            else op_h1_request c ~target ~arg)
          c;
        return ()
    | 5 ->
        Option.iter
          (fun c ->
            if h2 then op_h2_trailers c ~target
            else if not c.h1.upgraded then send_raw c "GARBAGE\r\n\r\n")
          c;
        return ()
    | 6 ->
        Option.iter (fun c -> if h2 then op_h2_rst c ~target ~arg) c;
        return ()
    | 7 ->
        Option.iter (fun c -> if h2 then op_h2_window c ~target ~arg) c;
        return ()
    | 8 ->
        Option.iter (fun c -> if h2 then op_h2_settings c ~arg) c;
        return ()
    | 9 ->
        Option.iter (fun c -> if h2 then op_h2_malformed c ~arg) c;
        return ()
    | 10 ->
        Option.iter (fun c -> set_paused c (arg land 1 <> 0)) c;
        return ()
    | 11 ->
        Option.iter close_up c;
        return ()
    | 12 ->
        Option.iter drop_conn c;
        return ()
    | 13 ->
        Option.iter
          (fun sr -> advance_srv_req sr ~use_slice:(arg land 1 <> 0))
          (nth_mod (List.rev !srv_reqs) target);
        return ()
    | 14 ->
        Option.iter
          (fun sc ->
            let item =
              match arg mod 4 with
              | 0 -> `Chunk (String.make (1 + (arg land 31)) 's')
              | 1 -> `Chunk ""
              | 2 -> `End
              | _ -> `Raise
            in
            push_stream_ctrl sc item)
          (nth_mod (List.rev !stream_ctrls) target);
        return ()
    | 15 ->
        Option.iter
          (fun sr ->
            sr.aborted <- true;
            S.Body.abort sr.body;
            advance_srv_req sr ~use_slice:false)
          (nth_mod (List.rev !srv_reqs) target);
        return ()
    | 16 ->
        if not !draining then (
          draining := true;
          if use_drain then Vrun.spawn () (fun () -> S.drain ~timeout:2. server)
          else S.close server);
        return ()
    | _ -> pause (float_of_int arg /. 64.)
  in
  let main () =
    (* Always open at least one connection first so early steps have a target. *)
    open_conn ();
    let rec go k =
      if k >= steps then return ()
      else
        let* () = step k in
        let* () = pause 0.005 in
        go (k + 1)
    in
    let* () = go 0 in
    (* Unblock everything for clean teardown. *)
    List.iter (fun c -> set_paused c false) !conns;
    List.iter
      (fun sr ->
        sr.auto_drain <- true;
        advance_srv_req sr ~use_slice:false)
      !srv_reqs;
    List.iter (fun sc -> push_stream_ctrl sc `End) !stream_ctrls;
    let* () = pause 0.05 in
    List.iter close_up !conns;
    let* () = pause 0.1 in
    let* () =
      if not !draining then (
        draining := true;
        if use_drain then S.drain ~timeout:3. server
        else (
          S.close server;
          return ()))
      else return ()
    in
    (* Ensure drain (if spawned earlier) finishes too. *)
    let rec wait_done n =
      if !active_serves = 0 && S.connections server = 0 then return ()
      else if n > 200 then (
        S.close server;
        pause 0.1)
      else
        let* () = pause 0.05 in
        wait_done (n + 1)
    in
    wait_done 0
  in
  (match Vrun.run ~max_time:600. main with
  | () -> ()
  | exception e ->
      abort "run failed at %gs: %s" (Vrun.now ()) (Printexc.to_string e));
  List.iter drop_conn !conns;
  (match Vrun.settle ~d:100. () with
  | () -> ()
  | exception e -> abort "settle failed: %s" (Printexc.to_string e));
  if S.connections server <> 0 then
    abort "connections left open: %d" (S.connections server);
  if !active_serves <> 0 then
    abort "serve fibers left running: %d" !active_serves;
  if !Vrun.timers <> [] then abort "timers left after settle";
  if h1_mode then List.iter check_h1_upgrade_echo !conns

let check input =
  if input <> "" then
    try run input with e -> abort "exception %s" (Printexc.to_string e)

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [] -> check (In_channel.input_all stdin)
  | paths ->
      let files p =
        if Sys.is_directory p then
          List.map (Filename.concat p)
            (List.sort compare (Array.to_list (Sys.readdir p)))
        else [ p ]
      in
      List.iter
        (fun f ->
          current := f;
          check (In_channel.with_open_bin f In_channel.input_all))
        (List.concat_map files paths)
