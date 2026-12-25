open Httpc_test_support
(* An HTTP/2 conformance corpus for Httpc.Client (RFC 9113 & RFC 9110):
   what the caller gets from a server's exact HTTP/2 frames, and whether
   the connection stays usable for a follow-up request.

   Each case sends a request (GET / unless specified) over HTTP/2 cleartext,
   feeds exact raw frames from the server, and follows up with GET /next to
   verify connection reuse vs clean teardown. Every case runs with the
   server's bytes sent at once, cut in two pieces at each boundary (sampled
   for long inputs), and one byte at a time: the traces must match across
   all chunkings. *)

module C = Httpc.Client
module Client = C.Make (Vrun)

let ( let* ) = Vrun.bind

type verdict = Conforms | Choice of string | Deviation of string
[@@warning "-37"]

type action = Send of string | Close | Pause of float [@@warning "-37"]

type case = {
  name : string;
  rule : string;
  verdict : verdict;
  meth : C.meth;
  follow_up : bool;
  greet : string option;
      (** On connection 1, bytes sent right after the client preface instead of
          empty SETTINGS. *)
  script : (int -> action list) list;
      (** Per-request response scripts, given the client's stream ID; after
          the script list is exhausted, defaults to a clean 200 "next". *)
  check_ping_ack : string option;
      (** If [Some payload], assert client echoed PING ACK with [payload]. *)
}

(* HTTP/2 frame builders *)

let frame ~typ ~flags ~stream payload =
  let len = String.length payload in
  let b = Bytes.create (9 + len) in
  Bytes.set b 0 (Char.chr ((len lsr 16) land 0xff));
  Bytes.set b 1 (Char.chr ((len lsr 8) land 0xff));
  Bytes.set b 2 (Char.chr (len land 0xff));
  Bytes.set b 3 (Char.chr typ);
  Bytes.set b 4 (Char.chr flags);
  Bytes.set_int32_be b 5 (Int32.of_int (stream land 0x7fffffff));
  Bytes.blit_string payload 0 b 9 len;
  Bytes.unsafe_to_string b

let settings_frame ?(ack = false) pairs =
  let b = Bytes.create (6 * List.length pairs) in
  List.iteri
    (fun i (id, v) ->
      Bytes.set_uint16_be b (6 * i) id;
      Bytes.set_int32_be b ((6 * i) + 2) v)
    pairs;
  frame ~typ:4
    ~flags:(if ack then 1 else 0)
    ~stream:0 (Bytes.unsafe_to_string b)

let empty_settings = settings_frame []

let ping_frame ?(ack = false) ?(stream = 0) payload =
  frame ~typ:6 ~flags:(if ack then 1 else 0) ~stream payload

let window_update_frame ~stream inc =
  let b = Bytes.create 4 in
  Bytes.set_int32_be b 0 inc;
  frame ~typ:8 ~flags:0 ~stream (Bytes.unsafe_to_string b)

let rst_stream_frame ~stream code =
  let b = Bytes.create 4 in
  Bytes.set_int32_be b 0 (Int32.of_int code);
  frame ~typ:3 ~flags:0 ~stream (Bytes.unsafe_to_string b)

let goaway_frame ~last_stream code =
  let b = Bytes.create 8 in
  Bytes.set_int32_be b 0 (Int32.of_int (last_stream land 0x7fffffff));
  Bytes.set_int32_be b 4 (Int32.of_int code);
  frame ~typ:7 ~flags:0 ~stream:0 (Bytes.unsafe_to_string b)

let priority_frame ~stream ~dep ~weight =
  let b = Bytes.create 5 in
  Bytes.set_int32_be b 0 (Int32.of_int (dep land 0x7fffffff));
  Bytes.set b 4 (Char.chr weight);
  frame ~typ:2 ~flags:0 ~stream (Bytes.unsafe_to_string b)

let push_promise_frame ~stream ~promised block =
  let b = Bytes.create (4 + String.length block) in
  Bytes.set_int32_be b 0 (Int32.of_int (promised land 0x7fffffff));
  Bytes.blit_string block 0 b 4 (String.length block);
  frame ~typ:5 ~flags:4 ~stream (Bytes.unsafe_to_string b)

(* Literal HPACK without indexing so malformed/arbitrary header names and
   values can be emitted verbatim. *)
let hpack_int prefix_bits first_byte n =
  let mask = (1 lsl prefix_bits) - 1 in
  if n < mask then String.make 1 (Char.chr (first_byte lor n))
  else
    let buf = Buffer.create 4 in
    Buffer.add_char buf (Char.chr (first_byte lor mask));
    let rec go v =
      if v >= 128 then (
        Buffer.add_char buf (Char.chr (v land 0x7f lor 0x80));
        go (v lsr 7))
      else Buffer.add_char buf (Char.chr v)
    in
    go (n - mask);
    Buffer.contents buf

let hpack_str s = hpack_int 7 0x00 (String.length s) ^ s

let hpack_block fields =
  String.concat ""
    (List.map (fun (k, v) -> "\x00" ^ hpack_str k ^ hpack_str v) fields)

let headers_frame ?(end_stream = false) ?(end_headers = true) ?(padded = None)
    ~stream block =
  let flags =
    (if end_stream then 1 else 0)
    lor (if end_headers then 4 else 0)
    lor match padded with Some _ -> 8 | None -> 0
  in
  let payload =
    match padded with
    | None -> block
    | Some pad_len ->
        String.make 1 (Char.chr pad_len) ^ block ^ String.make pad_len '\x00'
  in
  frame ~typ:1 ~flags ~stream payload

let continuation_frame ?(end_headers = false) ~stream block =
  frame ~typ:9 ~flags:(if end_headers then 4 else 0) ~stream block

let data_frame ?(end_stream = true) ?(padded = None) ~stream body =
  let flags =
    (if end_stream then 1 else 0)
    lor match padded with Some _ -> 8 | None -> 0
  in
  let payload =
    match padded with
    | None -> body
    | Some pad_len ->
        String.make 1 (Char.chr pad_len) ^ body ^ String.make pad_len '\x00'
  in
  frame ~typ:0 ~flags ~stream payload

let ok_resp ~stream body =
  headers_frame ~end_stream:false ~stream
    (hpack_block
       [
         (":status", "200");
         ("content-length", string_of_int (String.length body));
       ])
  ^ data_frame ~end_stream:true ~stream body

let resp_case ?(verdict = Conforms) ?(meth = `GET) ?(follow_up = true)
    ?(greet = None) ?(check_ping_ack = None) ~rule name f =
  {
    name;
    rule;
    verdict;
    meth;
    follow_up;
    greet;
    script = [ (fun s -> [ Send (f s) ]) ];
    check_ping_ack;
  }

let script_case ?(verdict = Conforms) ?(meth = `GET) ?(follow_up = true)
    ?(greet = None) ?(check_ping_ack = None) ~rule name script =
  { name; rule; verdict; meth; follow_up; greet; script; check_ping_ack }

type mode = Whole | Cut of int | Bytes

let pieces mode s =
  match mode with
  | Whole -> [ s ]
  | Cut k when k > 0 && k < String.length s ->
      [ String.sub s 0 k; String.sub s k (String.length s - k) ]
  | Cut _ -> [ s ]
  | Bytes -> List.init (String.length s) (fun i -> String.make 1 s.[i])

let dt = 1e-6
let client_preface = "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"

type run = {
  mutable conns : int;
  mutable received : int;
  mutable running : int;
  mutable idle : (unit -> unit) list;
  mutable ping_acks : string list;
  log : Buffer.t;
}

let add run fmt = Printf.bprintf run.log (fmt ^^ "\n")

let script_ended run =
  run.running <- run.running - 1;
  if run.running = 0 then (
    let ks = run.idle in
    run.idle <- [];
    List.iter (fun k -> k ()) ks)

let server_done run =
  Vrun.wait (fun k ->
      if run.running = 0 then k () else run.idle <- k :: run.idle;
      ignore)

let client_closed server =
  List.exists
    (fun so -> so.Vrun.server == server && so.Vrun.closed)
    !Vrun.sockets

let play run mode server actions =
  run.running <- run.running + 1;
  let rec go = function
    | [] -> script_ended run
    | Close :: rest ->
        Server.close server;
        go rest
    | Pause d :: rest -> Vrun.after d (fun () -> go rest)
    | Send s :: rest ->
        let rec send = function
          | [] -> go rest
          | p :: ps ->
              if client_closed server then go rest
              else (
                Server.send server p;
                if ps = [] then go rest else Vrun.after dt (fun () -> send ps))
        in
        send (pieces mode s)
  in
  go actions

(* Parse client HTTP/2 frames: extract new request stream IDs (HEADERS) and
   PING ACKs. *)
let parse_client_input ~preface_done input =
  let len = String.length input in
  let off =
    if !preface_done then 0
    else if len >= String.length client_preface then (
      preface_done := true;
      String.length client_preface)
    else len
  in
  let rec go off reqs ping_acks =
    if off + 9 > len then (List.rev reqs, List.rev ping_acks, off)
    else
      let flen =
        (Char.code input.[off] lsl 16)
        lor (Char.code input.[off + 1] lsl 8)
        lor Char.code input.[off + 2]
      in
      if off + 9 + flen > len then (List.rev reqs, List.rev ping_acks, off)
      else
        let typ = Char.code input.[off + 3] in
        let flags = Char.code input.[off + 4] in
        let stream =
          Int32.to_int (String.get_int32_be input (off + 5)) land 0x7fffffff
        in
        let next = off + 9 + flen in
        let reqs = if typ = 1 && stream > 0 then stream :: reqs else reqs in
        let ping_acks =
          if typ = 6 && flags land 1 <> 0 then
            String.sub input (off + 9) flen :: ping_acks
          else ping_acks
        in
        go next reqs ping_acks
  in
  if not !preface_done then ([], [], 0) else go off [] []

let serve run mode c =
  Vrun.hosts :=
    fun _ ->
      run.conns <- run.conns + 1;
      let conn = run.conns in
      Vrun.Serve
        (fun () ->
          let input = ref "" in
          let preface_done = ref false in
          let settings_sent = ref false in
          let rec server =
            lazy
              (Server.raw (fun s ->
                   input := !input ^ s;
                   let reqs, acks, used =
                     parse_client_input ~preface_done !input
                   in
                   if used > 0 then
                     input :=
                       String.sub !input used (String.length !input - used);
                   if !preface_done && not !settings_sent then (
                     settings_sent := true;
                     match (conn, c.greet) with
                     | 1, Some g -> play run mode (Lazy.force server) [ Send g ]
                     | _ -> Server.send (Lazy.force server) empty_settings);
                   run.ping_acks <- run.ping_acks @ acks;
                   List.iter
                     (fun stream ->
                       run.received <- run.received + 1;
                       let actions =
                         match List.nth_opt c.script (run.received - 1) with
                         | Some f -> f stream
                         | None -> [ Send (ok_resp ~stream "next") ]
                       in
                       play run mode (Lazy.force server) actions)
                     reqs))
          in
          Lazy.force server)

let short_error (e : C.error) =
  match e.reason with
  | `Malformed_response _ -> "malformed response"
  | `Closed_before_response -> "closed before response"
  | `Refused -> "refused"
  | `Client_closed -> "client closed"
  | `Aborted -> "aborted"
  | `Timeout _ -> "timeout"
  | `Connect _ -> "connect"
  | `Failed m -> "failed:" ^ m
  | `Reset code -> Printf.sprintf "reset:0x%x" code
  | `Too_large _ -> "too large"
  | `Decompression _ -> "decompression"
  | `Body _ -> "body failed"
  | `Invalid_request _ -> "invalid request"
  | `Url _ -> "invalid url"

let run_once c mode =
  Vrun.reset ();
  let run =
    {
      conns = 0;
      received = 0;
      running = 0;
      idle = [];
      ping_acks = [];
      log = Buffer.create 256;
    }
  in
  serve run mode c;
  let config =
    {
      C.default_config with
      protocols = [ `Http2_cleartext ];
      idle_timeout = 30.;
      response_timeout = 1.;
      read_timeout = 1.;
    }
  in
  let client =
    Client.create ~config ~tls:(C.Ocaml_tls (fun ?ip:_ ~host:_ _ -> Ok None)) ()
  in
  let do_req label meth path =
    let* res = Client.send client meth ("http://example.test" ^ path) in
    match res with
    | Error e ->
        add run "  %s: error(%s sent=%b reused=%b)" label (short_error e) e.sent
          e.reused;
        Vrun.return ()
    | Ok resp -> (
        let* b = Client.Body.to_string resp.body in
        match b with
        | Ok body ->
            let tr = Client.Body.trailers resp.body in
            let tr_s =
              if tr = [] then ""
              else
                " trailers=["
                ^ String.concat ", " (List.map (fun (k, v) -> k ^ "=" ^ v) tr)
                ^ "]"
            in
            add run "  %s: %d %S%s" label resp.status body tr_s;
            Vrun.return ()
        | Error e ->
            add run "  %s: %d body-error(%s)" label resp.status (short_error e);
            Vrun.return ())
  in
  let done_ = ref false in
  Vrun.spawn () (fun () ->
      let* () = do_req "1" c.meth "/" in
      let* () = server_done run in
      let* () =
        if c.follow_up then do_req "2" `GET "/next" else Vrun.return ()
      in
      let* () = server_done run in
      done_ := true;
      Vrun.return ());
  Vrun.settle ~d:5. ();
  let stats = Client.stats client in
  (match c.check_ping_ack with
  | Some expected ->
      add run "  ping_ack_matched: %b" (List.mem expected run.ping_acks)
  | None -> ());
  add run "  opened=%d reused=%d retried=%d" stats.opened stats.reused
    stats.sent_again;
  Client.close client;
  Vrun.settle ~d:2. ();
  if not !done_ then add run "  STILL RUNNING";
  Buffer.contents run.log

let first_payload c =
  match c.greet with
  | Some g -> g
  | None -> (
      match c.script with
      | f :: _ ->
          let buf = Buffer.create 64 in
          List.iter
            (function
              | Send s -> Buffer.add_string buf s | Close | Pause _ -> ())
            (f 1);
          Buffer.contents buf
      | [] -> "")

let cut_points s =
  let n = String.length s in
  if n <= 1 then []
  else if n <= 140 then List.init (n - 1) (fun i -> i + 1)
  else
    let pts = ref [] in
    for i = 1 to min 20 (n - 1) do
      pts := i :: !pts
    done;
    for i = max 21 (n - 20) to n - 1 do
      pts := i :: !pts
    done;
    let step = max 1 (n / 30) in
    let i = ref 21 in
    while !i < n - 20 do
      pts := !i :: !pts;
      i := !i + step
    done;
    List.sort_uniq compare !pts

let run_case c =
  let whole = run_once c Whole in
  let verdict_s =
    match c.verdict with
    | Conforms -> "CONFORMS"
    | Choice why -> "CHOICE: " ^ why
    | Deviation why -> "DEVIATION: " ^ why
  in
  Printf.printf "== %s\n  %s\n  %s\n%s" c.name c.rule verdict_s whole;
  let sample = first_payload c in
  List.iter
    (fun k ->
      let got = run_once c (Cut k) in
      if got <> whole then Printf.printf "  MISMATCH at cut %d:\n%s" k got)
    (cut_points sample);
  if String.length sample <= 200 then
    let by_byte = run_once c Bytes in
    if by_byte <> whole then
      Printf.printf "  MISMATCH one-byte-at-a-time:\n%s" by_byte

let cases =
  [
    (* --- Connection preface & SETTINGS (RFC 9113 §3.4, §6.5) --- *)
    resp_case
      ~rule:"RFC 9113 §3.4: valid SETTINGS + 200 OK and connection reuse"
      "basic GET and connection reuse" (fun stream -> ok_resp ~stream "hello");
    script_case ~greet:(Some "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok")
      ~rule:"RFC 9113 §3.4: non-SETTINGS server preface MUST fail connection"
      "HTTP/1.1 response instead of SETTINGS preface" [];
    resp_case
      ~rule:
        "RFC 9113 §6.5: SETTINGS on non-zero stream ID MUST be PROTOCOL_ERROR"
      "SETTINGS on stream 1" (fun _ -> frame ~typ:4 ~flags:0 ~stream:1 "");
    resp_case
      ~rule:
        "RFC 9113 §6.5: SETTINGS with length not multiple of 6 MUST be \
         FRAME_SIZE_ERROR" "SETTINGS with 5-byte payload" (fun _ ->
        frame ~typ:4 ~flags:0 ~stream:0 "12345");
    resp_case
      ~rule:"RFC 9113 §6.5.2: SETTINGS_ENABLE_PUSH=2 MUST be PROTOCOL_ERROR"
      "SETTINGS_ENABLE_PUSH=2" (fun _ -> settings_frame [ (2, 2l) ]);
    resp_case
      ~rule:
        "RFC 9113 §6.5.2: SETTINGS_MAX_FRAME_SIZE < 16384 MUST be \
         PROTOCOL_ERROR"
      "SETTINGS_MAX_FRAME_SIZE=16383" (fun _ -> settings_frame [ (5, 16383l) ]);
    (* --- Response header validation (RFC 9113 §8.2, §8.3) --- *)
    resp_case ~rule:"RFC 9113 §8.3.2: missing :status MUST be malformed"
      "missing :status" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ ("content-length", "0") ]));
    resp_case ~rule:"RFC 9113 §8.3.2: duplicate :status MUST be malformed"
      "duplicate :status" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "200"); (":status", "200") ]));
    resp_case ~rule:"RFC 9113 §8.3.2: non-3-digit :status MUST be malformed"
      "2-digit :status" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "20") ]));
    resp_case
      ~rule:"RFC 9113 §8.3: request :method in response MUST be malformed"
      ":method pseudo-header in response" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "200"); (":method", "GET") ]));
    resp_case ~rule:"RFC 9113 §8.3: unknown pseudo-header MUST be malformed"
      "unknown pseudo-header :foo in response" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "200"); (":foo", "bar") ]));
    resp_case
      ~rule:
        "RFC 9113 §8.3: pseudo-header after regular header MUST be malformed"
      "pseudo-header after regular header" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ ("x-a", "1"); (":status", "200") ]));
    resp_case ~rule:"RFC 9113 §8.2.1: uppercase header name MUST be malformed"
      "uppercase header name" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "200"); ("X-Upper", "1") ]));
    resp_case ~rule:"RFC 9113 §8.2.1: empty header name MUST be malformed"
      "empty header name" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "200"); ("", "val") ]));
    resp_case ~rule:"RFC 9113 §8.2.1: non-token header name MUST be malformed"
      "non-token header name X{a}" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "200"); ("x{a}", "val") ]));
    resp_case ~rule:"RFC 9113 §8.2.1: CR/LF in header value MUST be malformed"
      "CR/LF in header value" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "200"); ("x-a", "a\r\nb") ]));
    resp_case ~rule:"RFC 9113 §8.2.1: NUL in header value MUST be malformed"
      "NUL in header value" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "200"); ("x-a", "a\x00b") ]));
    resp_case
      ~rule:
        "RFC 9113 §8.2.2: Connection header in HTTP/2 response MUST be \
         malformed"
      "Connection header in response" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "200"); ("connection", "close") ]));
    resp_case
      ~rule:
        "RFC 9113 §8.2.2: Transfer-Encoding header in HTTP/2 response MUST be \
         malformed" "Transfer-Encoding header in response" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "200"); ("transfer-encoding", "chunked") ]));
    resp_case
      ~rule:
        "RFC 9113 §8.2.2: Upgrade header in HTTP/2 response MUST be malformed"
      "Upgrade header in response" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "200"); ("upgrade", "h2c") ]));
    (* --- Interim responses & bodiless framing --- *)
    resp_case
      ~rule:"RFC 9113 §8.1: 100 Continue + 103 Early Hints dropped before 200"
      "100 and 103 interim responses before 200" (fun stream ->
        headers_frame ~end_stream:false ~stream
          (hpack_block [ (":status", "100") ])
        ^ headers_frame ~end_stream:false ~stream
            (hpack_block
               [ (":status", "103"); ("link", "</a.css>; rel=preload") ])
        ^ ok_resp ~stream "final");
    resp_case ~meth:`HEAD
      ~rule:
        "RFC 9113 §8.1.1: HEAD response with non-zero Content-Length and no \
         DATA"
      "HEAD with Content-Length and END_STREAM on HEADERS" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "200"); ("content-length", "42") ]));
    resp_case
      ~rule:
        "RFC 9113 §8.1.1: 204 No Content with non-zero Content-Length and no \
         DATA"
      "204 with END_STREAM on HEADERS" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "204"); ("content-length", "42") ]));
    resp_case
      ~rule:
        "RFC 9113 §8.1.1: 304 Not Modified with non-zero Content-Length and no \
         DATA" "304 with END_STREAM on HEADERS" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "304"); ("content-length", "42") ]));
    (* --- Content-Length validation (RFC 9113 §8.1.1) --- *)
    resp_case
      ~rule:"RFC 9113 §8.1.1: DATA exceeding Content-Length MUST be malformed"
      "DATA exceeds Content-Length" (fun stream ->
        headers_frame ~end_stream:false ~stream
          (hpack_block [ (":status", "200"); ("content-length", "2") ])
        ^ data_frame ~end_stream:true ~stream "12345");
    resp_case
      ~rule:
        "RFC 9113 §8.1.1: DATA shorter than Content-Length at END_STREAM MUST \
         be malformed" "DATA shorter than Content-Length at END_STREAM"
      (fun stream ->
        headers_frame ~end_stream:false ~stream
          (hpack_block [ (":status", "200"); ("content-length", "10") ])
        ^ data_frame ~end_stream:true ~stream "hi");
    resp_case
      ~rule:
        "RFC 9113 §8.1.1: 200 GET with non-zero Content-Length and END_STREAM \
         on HEADERS MUST be malformed"
      "200 with non-zero Content-Length and no DATA" (fun stream ->
        headers_frame ~end_stream:true ~stream
          (hpack_block [ (":status", "200"); ("content-length", "5") ]));
    resp_case
      ~rule:
        "RFC 9113 §8.1.1: conflicting Content-Length headers MUST be malformed"
      "conflicting Content-Length headers" (fun stream ->
        headers_frame ~end_stream:false ~stream
          (hpack_block
             [
               (":status", "200");
               ("content-length", "2");
               ("content-length", "5");
             ])
        ^ data_frame ~end_stream:true ~stream "12");
    resp_case
      ~rule:"RFC 9113 §8.1.1: non-decimal Content-Length (+2) MUST be malformed"
      "signed Content-Length +2" (fun stream ->
        headers_frame ~end_stream:false ~stream
          (hpack_block [ (":status", "200"); ("content-length", "+2") ])
        ^ data_frame ~end_stream:true ~stream "12");
    (* --- Trailers & CONTINUATION (RFC 9113 §6.2, §6.10, §8.1) --- *)
    resp_case ~rule:"RFC 9113 §8.1: valid response trailers after DATA"
      "trailers after DATA" (fun stream ->
        headers_frame ~end_stream:false ~stream
          (hpack_block [ (":status", "200") ])
        ^ data_frame ~end_stream:false ~stream "hi"
        ^ headers_frame ~end_stream:true ~stream
            (hpack_block [ ("grpc-status", "0") ]));
    resp_case
      ~rule:"RFC 9113 §6.10: response trailers split across CONTINUATION"
      "trailers split across CONTINUATION" (fun stream ->
        let blk = hpack_block [ ("grpc-status", "0") ] in
        let half = String.length blk / 2 in
        headers_frame ~end_stream:false ~stream
          (hpack_block [ (":status", "200") ])
        ^ data_frame ~end_stream:false ~stream "hi"
        ^ headers_frame ~end_stream:true ~end_headers:false ~stream
            (String.sub blk 0 half)
        ^ continuation_frame ~end_headers:true ~stream
            (String.sub blk half (String.length blk - half)));
    resp_case
      ~rule:
        "RFC 9113 §8.1: pseudo-header in response trailers MUST be malformed"
      "pseudo-header in trailers" (fun stream ->
        headers_frame ~end_stream:false ~stream
          (hpack_block [ (":status", "200") ])
        ^ data_frame ~end_stream:false ~stream "hi"
        ^ headers_frame ~end_stream:true ~stream
            (hpack_block [ (":status", "200") ]));
    resp_case
      ~rule:"RFC 9113 §8.1: response trailers without END_STREAM MUST be error"
      "trailers without END_STREAM" (fun stream ->
        headers_frame ~end_stream:false ~stream
          (hpack_block [ (":status", "200") ])
        ^ data_frame ~end_stream:false ~stream "hi"
        ^ headers_frame ~end_stream:false ~stream (hpack_block [ ("x-t", "1") ]));
    resp_case
      ~rule:
        "RFC 9113 §6.10: PING interleaved inside HEADERS/CONTINUATION MUST be \
         PROTOCOL_ERROR" "PING interleaved in HEADERS/CONTINUATION"
      (fun stream ->
        let blk = hpack_block [ (":status", "200") ] in
        headers_frame ~end_stream:true ~end_headers:false ~stream
          (String.sub blk 0 2)
        ^ ping_frame "12345678"
        ^ continuation_frame ~end_headers:true ~stream
            (String.sub blk 2 (String.length blk - 2)));
    (* --- Frame & stream state errors (RFC 9113 §5.1, §6.1-6.9) --- *)
    resp_case ~check_ping_ack:(Some "12345678")
      ~rule:"RFC 9113 §6.7: valid PING receives PING ACK with identical payload"
      "PING echoed with ACK" (fun stream ->
        ping_frame "12345678" ^ ok_resp ~stream "ok");
    resp_case
      ~rule:"RFC 9113 §6.7: PING on non-zero stream ID MUST be PROTOCOL_ERROR"
      "PING on stream 1" (fun stream -> ping_frame ~stream "12345678");
    resp_case
      ~rule:"RFC 9113 §6.7: PING with length <> 8 MUST be FRAME_SIZE_ERROR"
      "PING with 4-byte payload" (fun _ -> ping_frame "1234");
    resp_case
      ~rule:"RFC 9113 §6.9: WINDOW_UPDATE 0 on stream 0 MUST be PROTOCOL_ERROR"
      "WINDOW_UPDATE 0 on connection" (fun _ ->
        window_update_frame ~stream:0 0l);
    resp_case
      ~rule:
        "RFC 9113 §6.9: WINDOW_UPDATE 0 on open stream MUST be PROTOCOL_ERROR"
      "WINDOW_UPDATE 0 on open stream" (fun stream ->
        window_update_frame ~stream 0l);
    resp_case
      ~rule:
        "RFC 9113 §6.9.1: WINDOW_UPDATE overflowing 2^31-1 MUST be \
         FLOW_CONTROL_ERROR" "WINDOW_UPDATE overflows connection window"
      (fun _ -> window_update_frame ~stream:0 0x7fffffffl);
    script_case
      ~rule:
        "RFC 9113 §8.1.4: RST_STREAM(REFUSED_STREAM) allows automatic retry on \
         same connection"
      "RST_STREAM REFUSED_STREAM retries cleanly"
      [
        (fun stream -> [ Send (rst_stream_frame ~stream 7) ]);
        (fun stream -> [ Send (ok_resp ~stream "retried") ]);
      ];
    resp_case
      ~rule:
        "RFC 9113 §6.4: RST_STREAM(CANCEL) mid-body fails stream, keeps \
         connection"
      "RST_STREAM CANCEL mid-body" (fun stream ->
        headers_frame ~end_stream:false ~stream
          (hpack_block [ (":status", "200") ])
        ^ data_frame ~end_stream:false ~stream "part"
        ^ rst_stream_frame ~stream 8);
    resp_case
      ~rule:"RFC 9113 §6.4: RST_STREAM on idle stream MUST be PROTOCOL_ERROR"
      "RST_STREAM on idle stream 99" (fun _ -> rst_stream_frame ~stream:99 8);
    resp_case
      ~rule:
        "RFC 9113 §6.4: RST_STREAM with length <> 4 MUST be FRAME_SIZE_ERROR"
      "RST_STREAM with 2-byte payload" (fun stream ->
        frame ~typ:3 ~flags:0 ~stream "12");
    resp_case
      ~rule:
        "RFC 9113 §6.4: RST_STREAM with length <> 4 MUST be FRAME_SIZE_ERROR"
      "RST_STREAM larger than SETTINGS_MAX_FRAME_SIZE" (fun stream ->
        frame ~typ:3 ~flags:0 ~stream (String.make 70_000 'a'));
    resp_case
      ~rule:
        "RFC 9113 §4.2: a frame over SETTINGS_MAX_FRAME_SIZE that alters the \
         connection MUST be FRAME_SIZE_ERROR, for the connection"
      "DATA larger than SETTINGS_MAX_FRAME_SIZE" (fun stream ->
        headers_frame ~end_stream:false ~stream
          (hpack_block [ (":status", "200") ])
        ^ data_frame ~end_stream:true ~stream (String.make 70_000 'a'));
    resp_case
      ~rule:
        "RFC 9113 §6.8: GOAWAY(NO_ERROR) lets in-flight stream finish, opens \
         new connection for next" "GOAWAY NO_ERROR drains in-flight stream"
      (fun stream ->
        goaway_frame ~last_stream:stream 0 ^ ok_resp ~stream "drained");
    script_case
      ~rule:
        "RFC 9113 §6.8: GOAWAY(last_stream=0, NO_ERROR) retries refused stream \
         on new connection"
      "GOAWAY last_stream=0 retries on new connection"
      [
        (fun _ -> [ Send (goaway_frame ~last_stream:0 0) ]);
        (fun stream -> [ Send (ok_resp ~stream "on-new-conn") ]);
      ];
    resp_case
      ~rule:
        "RFC 9113 §6.8: GOAWAY(PROTOCOL_ERROR) fails open stream and closes \
         connection" "GOAWAY PROTOCOL_ERROR" (fun stream ->
        goaway_frame ~last_stream:stream 1);
    resp_case
      ~rule:
        "RFC 9113 §6.6: PUSH_PROMISE when SETTINGS_ENABLE_PUSH=0 MUST be \
         PROTOCOL_ERROR" "unsolicited PUSH_PROMISE" (fun stream ->
        push_promise_frame ~stream ~promised:2
          (hpack_block
             [
               (":method", "GET");
               (":scheme", "http");
               (":path", "/pushed");
               (":authority", "example.test");
             ]));
    resp_case ~rule:"RFC 9113 §6.1: padded DATA frame strips padding cleanly"
      "valid padded DATA frame" (fun stream ->
        headers_frame ~end_stream:false ~stream
          (hpack_block [ (":status", "200"); ("content-length", "5") ])
        ^ data_frame ~end_stream:true ~padded:(Some 10) ~stream "hello");
    resp_case
      ~rule:
        "RFC 9113 §6.1: DATA with pad length >= payload length MUST be \
         PROTOCOL_ERROR" "DATA with pad length >= payload length" (fun stream ->
        headers_frame ~end_stream:false ~stream
          (hpack_block [ (":status", "200") ])
        ^ frame ~typ:0 ~flags:8 ~stream "\x05abc");
    resp_case ~rule:"RFC 9113 §6.1: DATA on stream 0 MUST be PROTOCOL_ERROR"
      "DATA on stream 0" (fun _ -> data_frame ~end_stream:true ~stream:0 "bad");
    resp_case ~rule:"RFC 9113 §5.1: DATA on idle stream MUST be PROTOCOL_ERROR"
      "DATA on idle stream 99" (fun _ ->
        data_frame ~end_stream:true ~stream:99 "bad");
    resp_case
      ~rule:"RFC 9113 §5.3.1: PRIORITY self-dependency MUST be PROTOCOL_ERROR"
      "PRIORITY self-dependency on stream 1" (fun stream ->
        priority_frame ~stream ~dep:stream ~weight:16);
    script_case
      ~rule:
        "RFC 9113 §8.1: TCP EOF mid-body fails body read and closes connection"
      "TCP EOF mid-body"
      [
        (fun stream ->
          [
            Send
              (headers_frame ~end_stream:false ~stream
                 (hpack_block [ (":status", "200") ])
              ^ data_frame ~end_stream:false ~stream "partial");
            Close;
          ]);
      ];
  ]

let () = List.iter run_case cases
