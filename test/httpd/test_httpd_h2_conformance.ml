(* An HTTP/2 conformance corpus for Httpd.Server (RFC 9113 & RFC 9110):
   what frames the server sends back for exact client wire bytes, and
   whether the connection stays usable for a follow-up stream.

   Every case runs with the client's bytes sent at once, cut in two pieces
   at each boundary (sampled for long inputs), and one byte at a time: the
   parsed server frames and handler trace must match across all chunkings. *)

module S = Httpd.Server.Make (Vrun)

let ( let* ) = Vrun.bind

type verdict = Conforms | Choice of string | Deviation of string
[@@warning "-37"]

type handler_kind =
  | Echo
  | No_read_204
  | Head_or_204_with_trailers
  | Strip_hop_by_hop
  | Hold  (** Reads body until closed; used for concurrency/order tests. *)
  | Delayed  (** Delays response by 0.01s so stream stays half-closed. *)

type case = {
  name : string;
  rule : string;
  verdict : verdict;
  config : Httpd.Server.config;
  with_preface : bool;
  input : string;
  follow_up_stream : int option;
      (** If [Some id], send a clean GET /next on stream [id] if open. *)
  handler : handler_kind;
}

let preface = "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"

(* Frame builders *)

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

let priority_frame ~stream ~dep ~weight =
  let b = Bytes.create 5 in
  Bytes.set_int32_be b 0 (Int32.of_int (dep land 0x7fffffff));
  Bytes.set b 4 (Char.chr weight);
  frame ~typ:2 ~flags:0 ~stream (Bytes.unsafe_to_string b)

(* Literal HPACK encoding without indexing (RFC 7541 §6.2.2) so any arbitrary
   or malformed header names/values can be encoded verbatim. *)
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

let std_get ?(path = "/") ?(extra = []) () =
  [ (":method", "GET"); (":scheme", "http"); (":path", path) ] @ extra

let std_post ?(path = "/") ?(extra = []) () =
  [ (":method", "POST"); (":scheme", "http"); (":path", path) ] @ extra

let client_settings = settings_frame []

let case ?(verdict = Conforms) ?(config = Httpd.Server.default_config)
    ?(with_preface = true) ?(follow_up_stream = Some 9) ?(handler = Echo) ~rule
    name input =
  {
    name;
    rule;
    verdict;
    config;
    with_preface;
    input;
    follow_up_stream;
    handler;
  }

type mode = Whole | Cut of int | Bytes

let pieces mode s =
  match mode with
  | Whole -> [ s ]
  | Cut k when k > 0 && k < String.length s ->
      [ String.sub s 0 k; String.sub s k (String.length s - k) ]
  | Cut _ -> [ s ]
  | Bytes -> List.init (String.length s) (fun i -> String.make 1 s.[i])

let dt = 1e-6

let error_code_name = function
  | 0 -> "NO_ERROR"
  | 1 -> "PROTOCOL_ERROR"
  | 2 -> "INTERNAL_ERROR"
  | 3 -> "FLOW_CONTROL_ERROR"
  | 4 -> "SETTINGS_TIMEOUT"
  | 5 -> "STREAM_CLOSED"
  | 6 -> "FRAME_SIZE_ERROR"
  | 7 -> "REFUSED_STREAM"
  | 8 -> "CANCEL"
  | 9 -> "COMPRESSION_ERROR"
  | 10 -> "CONNECT_ERROR"
  | 11 -> "ENHANCE_YOUR_CALM"
  | 12 -> "INADEQUATE_SECURITY"
  | 13 -> "HTTP_1_1_REQUIRED"
  | n -> Printf.sprintf "ERR(%d)" n

(* Parse all HTTP/2 frames written by the server, skipping only the fixed
   initial server SETTINGS (non-ACK) + initial connection WINDOW_UPDATE so
   test traces stay focused on the test case's actual output. *)
let parse_server_frames raw =
  let len = String.length raw in
  let dec = Hpack.Decoder.create 4096 in
  let decode_block b =
    match
      Angstrom.parse_string ~consume:All (Hpack.Decoder.decode_headers dec) b
    with
    | Ok (Ok hdrs) ->
        String.concat ", "
          (List.map (fun { Hpack.name; value; _ } -> name ^ "=" ^ value) hdrs)
    | Ok (Error _) -> "<hpack-error>"
    | Error m -> "<parse-error:" ^ m ^ ">"
  in
  let rec go pos acc seen_init_settings seen_init_wu =
    if pos >= len then List.rev acc
    else if pos + 9 > len then
      List.rev (Printf.sprintf "TRUNCATED_HEADER(%d bytes)" (len - pos) :: acc)
    else
      let flen =
        (Char.code raw.[pos] lsl 16)
        lor (Char.code raw.[pos + 1] lsl 8)
        lor Char.code raw.[pos + 2]
      in
      if pos + 9 + flen > len then
        List.rev
          (Printf.sprintf "TRUNCATED_PAYLOAD(%d/%d)" (len - pos - 9) flen :: acc)
      else
        let typ = Char.code raw.[pos + 3] in
        let flags = Char.code raw.[pos + 4] in
        let stream =
          Int32.to_int (String.get_int32_be raw (pos + 5)) land 0x7fffffff
        in
        let payload = String.sub raw (pos + 9) flen in
        let next = pos + 9 + flen in
        match typ with
        | 4 when stream = 0 && flags land 1 = 0 && not seen_init_settings ->
            go next acc true seen_init_wu
        | 4 when stream = 0 && flags land 1 = 1 ->
            (* SETTINGS ACK: ignore noise from the client's empty SETTINGS *)
            go next acc seen_init_settings seen_init_wu
        | 8 when stream = 0 && not seen_init_wu ->
            (* Initial connection WINDOW_UPDATE from server startup *)
            go next acc seen_init_settings true
        | 0 ->
            let es = if flags land 1 <> 0 then " END_STREAM" else "" in
            let s = Printf.sprintf "DATA(s=%d%s %S)" stream es payload in
            go next (s :: acc) seen_init_settings seen_init_wu
        | 1 ->
            let es = if flags land 1 <> 0 then " END_STREAM" else "" in
            let eh = if flags land 4 <> 0 then "" else " !END_HEADERS" in
            let s =
              Printf.sprintf "HEADERS(s=%d%s%s [%s])" stream es eh
                (decode_block payload)
            in
            go next (s :: acc) seen_init_settings seen_init_wu
        | 3 ->
            let code =
              if flen = 4 then Int32.to_int (String.get_int32_be payload 0)
              else -1
            in
            let s =
              Printf.sprintf "RST_STREAM(s=%d %s)" stream (error_code_name code)
            in
            go next (s :: acc) seen_init_settings seen_init_wu
        | 6 ->
            let ack = if flags land 1 <> 0 then " ACK" else "" in
            let s = Printf.sprintf "PING(s=%d%s %S)" stream ack payload in
            go next (s :: acc) seen_init_settings seen_init_wu
        | 7 ->
            let last_s, code =
              if flen >= 8 then
                ( Int32.to_int (String.get_int32_be payload 0) land 0x7fffffff,
                  Int32.to_int (String.get_int32_be payload 4) )
              else (-1, -1)
            in
            let s =
              Printf.sprintf "GOAWAY(last=%d %s)" last_s (error_code_name code)
            in
            go next (s :: acc) seen_init_settings seen_init_wu
        | 8 ->
            let inc =
              if flen = 4 then Int32.to_int (String.get_int32_be payload 0)
              else -1
            in
            let s = Printf.sprintf "WINDOW_UPDATE(s=%d +%d)" stream inc in
            go next (s :: acc) seen_init_settings seen_init_wu
        | _ ->
            let s =
              Printf.sprintf "FRAME(typ=%d s=%d flags=%d len=%d)" typ stream
                flags flen
            in
            go next (s :: acc) seen_init_settings seen_init_wu
  in
  go 0 [] false false

let make_handler calls = function
  | Echo ->
      fun (r : S.request) ->
        let* body = S.Body.to_string r.body in
        let bstr =
          match body with
          | Ok s -> Printf.sprintf "ok(%d:%S)" (String.length s) s
          | Error e -> "err(" ^ Httpd.Server.error_to_string e ^ ")"
        in
        let host =
          match
            List.find_opt
              (fun (k, _) -> String.lowercase_ascii k = "host")
              r.headers
          with
          | Some (_, v) -> " host=" ^ v
          | None -> ""
        in
        let tr =
          match S.Body.trailers r.body with
          | [] -> ""
          | ts ->
              " trailers=["
              ^ String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) ts)
              ^ "]"
        in
        calls :=
          Printf.sprintf "%s %s%s %s%s"
            (Navette_kit.Method.to_string r.meth)
            r.target host bstr tr
          :: !calls;
        Vrun.return (S.response 200 (String ("ok:" ^ r.target)))
  | No_read_204 ->
      fun (r : S.request) ->
        calls :=
          Printf.sprintf "%s %s (204)"
            (Navette_kit.Method.to_string r.meth)
            r.target
          :: !calls;
        Vrun.return (S.response 204 Empty)
  | Head_or_204_with_trailers ->
      fun (r : S.request) ->
        calls :=
          Printf.sprintf "%s %s" (Navette_kit.Method.to_string r.meth) r.target
          :: !calls;
        let trailers () = Vrun.return [ ("x-tr", "val") ] in
        if r.target = "/204" then Vrun.return (S.response ~trailers 204 Empty)
        else Vrun.return (S.response ~trailers 200 (String "body"))
  | Strip_hop_by_hop ->
      fun (r : S.request) ->
        calls :=
          Printf.sprintf "%s %s" (Navette_kit.Method.to_string r.meth) r.target
          :: !calls;
        Vrun.return
          (S.response 200
             ~headers:
               [
                 ("connection", "keep-alive, x-custom-hop");
                 ("x-custom-hop", "drop");
                 ("keep-alive", "timeout=5");
                 ("transfer-encoding", "chunked");
                 ("x-keep", "yes");
               ]
             (String "ok"))
  | Hold ->
      fun (r : S.request) ->
        calls :=
          Printf.sprintf "%s %s (held)"
            (Navette_kit.Method.to_string r.meth)
            r.target
          :: !calls;
        let* _ = S.Body.to_string r.body in
        Vrun.return (S.response 200 Empty)
  | Delayed ->
      fun (r : S.request) ->
        calls :=
          Printf.sprintf "%s %s" (Navette_kit.Method.to_string r.meth) r.target
          :: !calls;
        let* () =
          Vrun.wait (fun k ->
              Vrun.after 0.01 k;
              ignore)
        in
        Vrun.return (S.response 200 (String ("ok:" ^ r.target)))

let run_once c mode =
  Vrun.reset ();
  let calls = ref [] in
  let errors = ref [] in
  let config = { c.config with protocols = [ `Http2 ] } in
  let server =
    S.create ~config
      ~on_error:(fun e -> errors := Printexc.to_string e :: !errors)
      ()
      (make_handler calls c.handler)
  in
  let up : Vrun.pipe = { data = Buffer.create 256; eof = false; gone = false }
  and down : Vrun.pipe =
    { data = Buffer.create 256; eof = false; gone = false }
  in
  let placeholder = Httpc_test_support.Server.raw ignore in
  let sock : Vrun.socket =
    { server = placeholder; closed = false; link = Some (up, down) }
  in
  let serve_done = ref false in
  Vrun.spawn () (fun () ->
      let* () = S.serve server sock in
      serve_done := true;
      Vrun.return ());
  let wire =
    if c.with_preface then preface ^ client_settings ^ c.input else c.input
  in
  let chunks = pieces mode wire in
  let t = ref 0. in
  List.iter
    (fun p ->
      let at = !t in
      t := at +. dt;
      Vrun.after at (fun () -> if not up.gone then Buffer.add_string up.data p))
    chunks;
  let after_input = !t +. 0.05 in
  (match c.follow_up_stream with
  | Some sid ->
      Vrun.after after_input (fun () ->
          if (not sock.closed) && not up.gone then
            Buffer.add_string up.data
              (headers_frame ~end_stream:true ~stream:sid
                 (hpack_block (std_get ~path:"/next" ()))));
      Vrun.after (after_input +. 0.05) (fun () -> up.eof <- true)
  | None -> Vrun.after after_input (fun () -> up.eof <- true));
  Vrun.settle ~d:2. ();
  let buf = Buffer.create 256 in
  let pr fmt = Printf.bprintf buf (fmt ^^ "\n") in
  (match List.rev !calls with
  | [] -> pr "  handler: (not called)"
  | l -> List.iter (fun s -> pr "  handler: %s" s) l);
  let frames = parse_server_frames (Buffer.contents down.data) in
  if frames = [] then pr "  server: (no frames)"
  else List.iter (fun s -> pr "  server: %s" s) frames;
  if not !serve_done then pr "  serve: STILL RUNNING";
  if S.connections server <> 0 then
    pr "  leaked connections: %d" (S.connections server);
  if !errors <> [] then
    List.iter (fun e -> pr "  on_error: %s" e) (List.rev !errors);
  Buffer.contents buf

let cut_points s =
  let n = String.length s in
  if n <= 1 then []
  else if n <= 160 then List.init (n - 1) (fun i -> i + 1)
  else
    let pts = ref [] in
    for i = 1 to min 24 (n - 1) do
      pts := i :: !pts
    done;
    for i = max 25 (n - 24) to n - 1 do
      pts := i :: !pts
    done;
    let step = max 1 (n / 30) in
    let i = ref 25 in
    while !i < n - 24 do
      pts := !i :: !pts;
      i := !i + step
    done;
    List.sort_uniq compare !pts

let run_case c =
  let wire =
    if c.with_preface then preface ^ client_settings ^ c.input else c.input
  in
  let whole = run_once c Whole in
  let verdict_s =
    match c.verdict with
    | Conforms -> "CONFORMS"
    | Choice why -> "CHOICE: " ^ why
    | Deviation why -> "DEVIATION: " ^ why
  in
  Printf.printf "== %s\n  %s\n  %s\n%s" c.name c.rule verdict_s whole;
  List.iter
    (fun k ->
      let got = run_once c (Cut k) in
      if got <> whole then Printf.printf "  MISMATCH at cut %d:\n%s" k got)
    (cut_points wire);
  if String.length wire <= 256 then
    let by_byte = run_once c Bytes in
    if by_byte <> whole then
      Printf.printf "  MISMATCH one-byte-at-a-time:\n%s" by_byte

let cases =
  [
    (* --- Connection preface (RFC 9113 §3.4) --- *)
    case ~rule:"RFC 9113 §3.4: valid preface + GET stream 1"
      "basic GET over HTTP/2"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block
            (std_get ~path:"/a" ~extra:[ (":authority", "ex.test") ] ())));
    case ~with_preface:false ~follow_up_stream:None
      ~rule:
        "RFC 9113 §3.4: invalid connection preface MUST close with \
         PROTOCOL_ERROR"
      "invalid connection preface" "GET / HTTP/1.1\r\nHost: ex.test\r\n\r\n";
    (* --- Header validation (RFC 9113 §8.2, §8.3) --- *)
    case
      ~rule:"RFC 9113 §8.3.1: missing :method pseudo-header MUST be malformed"
      "missing :method pseudo-header"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block [ (":scheme", "http"); (":path", "/") ]));
    case ~rule:"RFC 9113 §8.3.1: missing :path pseudo-header MUST be malformed"
      "missing :path pseudo-header"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block [ (":method", "GET"); (":scheme", "http") ]));
    case
      ~rule:"RFC 9113 §8.3.1: missing :scheme pseudo-header MUST be malformed"
      "missing :scheme pseudo-header"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block [ (":method", "GET"); (":path", "/") ]));
    case
      ~rule:"RFC 9113 §8.3: duplicate :method pseudo-header MUST be malformed"
      "duplicate :method pseudo-header"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block
            [
              (":method", "GET");
              (":method", "POST");
              (":scheme", "http");
              (":path", "/");
            ]));
    case ~rule:"RFC 9113 §8.3: unknown pseudo-header MUST be malformed"
      "unknown pseudo-header :foo"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block
            [
              (":method", "GET");
              (":scheme", "http");
              (":path", "/");
              (":foo", "bar");
            ]));
    case ~rule:"RFC 9113 §8.3: response :status in request MUST be malformed"
      ":status pseudo-header in request"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block
            [
              (":method", "GET");
              (":scheme", "http");
              (":path", "/");
              (":status", "200");
            ]));
    case
      ~rule:
        "RFC 9113 §8.3: pseudo-header after regular header MUST be malformed"
      "pseudo-header after regular header"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block
            [
              (":method", "GET");
              ("x-a", "1");
              (":scheme", "http");
              (":path", "/");
            ]));
    case ~rule:"RFC 9113 §8.2.1: uppercase header field name MUST be malformed"
      "uppercase header name in request"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block (std_get ~extra:[ ("X-Upper", "1") ] ())));
    case
      ~rule:
        "RFC 9113 §8.2.2: connection-specific header (Connection) MUST be \
         malformed"
      "Connection header in HTTP/2 request"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block (std_get ~extra:[ ("connection", "keep-alive") ] ())));
    case
      ~rule:
        "RFC 9113 §8.2.2: Transfer-Encoding header MUST be malformed in HTTP/2"
      "Transfer-Encoding header in HTTP/2 request"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block (std_get ~extra:[ ("transfer-encoding", "chunked") ] ())));
    case
      ~rule:"RFC 9113 §8.2.2: TE header other than 'trailers' MUST be malformed"
      "TE: gzip in HTTP/2 request"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block (std_get ~extra:[ ("te", "gzip") ] ())));
    case ~rule:"RFC 9113 §8.2.2: TE: trailers is allowed in HTTP/2 requests"
      "TE: trailers allowed"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block (std_get ~extra:[ ("te", "trailers") ] ())));
    case
      ~rule:
        "RFC 9113 §8.2.2: server strips connection-specific headers (and \
         Connection-nominated headers) from HTTP/2 responses"
      ~handler:Strip_hop_by_hop ~follow_up_stream:None
      "server strips hop-by-hop response headers"
      (headers_frame ~end_stream:true ~stream:1 (hpack_block (std_get ())));
    (* --- Content-Length validation (RFC 9113 §8.1.1) --- *)
    case
      ~rule:
        "RFC 9113 §8.1.1: DATA exceeding declared Content-Length MUST be \
         malformed"
      "DATA exceeds Content-Length"
      (headers_frame ~end_stream:false ~stream:1
         (hpack_block (std_post ~extra:[ ("content-length", "2") ] ()))
      ^ data_frame ~end_stream:true ~stream:1 "12345");
    case
      ~rule:
        "RFC 9113 §8.1.1: DATA shorter than declared Content-Length at \
         END_STREAM MUST be malformed"
      "DATA shorter than Content-Length at END_STREAM"
      (headers_frame ~end_stream:false ~stream:1
         (hpack_block (std_post ~extra:[ ("content-length", "10") ] ()))
      ^ data_frame ~end_stream:true ~stream:1 "hi");
    case ~rule:"RFC 9113 §8.1.1: non-decimal Content-Length MUST be malformed"
      "non-decimal Content-Length"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block (std_post ~extra:[ ("content-length", "abc") ] ())));
    (* --- Trailers & CONTINUATION (RFC 9113 §6.2, §6.10, §8.1) --- *)
    case
      ~rule:
        "RFC 9113 §8.1: request trailers with END_STREAM keep stream \
         half-closed until server responds"
      "request trailers before response"
      (headers_frame ~end_stream:false ~stream:1 (hpack_block (std_post ()))
      ^ data_frame ~end_stream:false ~stream:1 "body"
      ^ headers_frame ~end_stream:true ~stream:1
          (hpack_block [ ("x-trailer", "ok") ]));
    case ~rule:"RFC 9113 §6.10: request trailers split across CONTINUATION"
      "request trailers split across CONTINUATION"
      (let blk = hpack_block [ ("x-trailer", "split") ] in
       let half = String.length blk / 2 in
       headers_frame ~end_stream:false ~stream:1 (hpack_block (std_post ()))
       ^ data_frame ~end_stream:false ~stream:1 "hi"
       ^ headers_frame ~end_stream:true ~end_headers:false ~stream:1
           (String.sub blk 0 half)
       ^ continuation_frame ~end_headers:true ~stream:1
           (String.sub blk half (String.length blk - half)));
    case
      ~rule:"RFC 9113 §8.1: request trailers without END_STREAM MUST be error"
      "request trailers without END_STREAM"
      (headers_frame ~end_stream:false ~stream:1 (hpack_block (std_post ()))
      ^ headers_frame ~end_stream:false ~stream:1
          (hpack_block [ ("x-trailer", "no-es") ]));
    case
      ~rule:"RFC 9113 §8.1: pseudo-header in request trailers MUST be malformed"
      "pseudo-header in request trailers"
      (headers_frame ~end_stream:false ~stream:1 (hpack_block (std_post ()))
      ^ headers_frame ~end_stream:true ~stream:1
          (hpack_block [ (":path", "/evil") ]));
    case
      ~rule:
        "RFC 9113 §6.10: non-CONTINUATION frame during header block MUST be \
         PROTOCOL_ERROR"
      ~follow_up_stream:None "PING interleaved inside HEADERS/CONTINUATION"
      (let blk = hpack_block (std_get ()) in
       headers_frame ~end_stream:true ~end_headers:false ~stream:1
         (String.sub blk 0 2)
       ^ ping_frame "12345678"
       ^ continuation_frame ~end_headers:true ~stream:1
           (String.sub blk 2 (String.length blk - 2)));
    (* --- Stream & connection state machine (RFC 9113 §5.1, §6.1-6.9) --- *)
    case ~follow_up_stream:None
      ~rule:
        "RFC 9113 §5.1.1: client opening even stream ID MUST be PROTOCOL_ERROR"
      "client opens even stream ID 2"
      (headers_frame ~end_stream:true ~stream:2 (hpack_block (std_get ())));
    case ~handler:Hold ~follow_up_stream:None
      ~rule:
        "RFC 9113 §5.1.1: non-monotonic stream ID MUST be connection \
         PROTOCOL_ERROR"
      "non-monotonic stream ID (3 then 1)"
      (headers_frame ~end_stream:false ~stream:3 (hpack_block (std_post ()))
      ^ headers_frame ~end_stream:true ~stream:1 (hpack_block (std_get ())));
    case ~follow_up_stream:None
      ~rule:
        "RFC 9113 §5.1: DATA on idle stream MUST be connection PROTOCOL_ERROR"
      "DATA on idle stream 1"
      (data_frame ~end_stream:true ~stream:1 "nope");
    case ~handler:Delayed
      ~rule:"RFC 9113 §5.1: DATA after END_STREAM MUST be STREAM_CLOSED"
      "DATA after END_STREAM on stream 1"
      (headers_frame ~end_stream:true ~stream:1 (hpack_block (std_get ()))
      ^ data_frame ~end_stream:true ~stream:1 "late");
    case ~follow_up_stream:None
      ~rule:"RFC 9113 §5.3.1: PRIORITY self-dependency MUST be PROTOCOL_ERROR"
      "PRIORITY self-dependency on stream 1"
      (priority_frame ~stream:1 ~dep:1 ~weight:16);
    case ~follow_up_stream:None
      ~rule:"RFC 9113 §6.7: PING with non-zero stream ID MUST be PROTOCOL_ERROR"
      "PING on stream 1"
      (ping_frame ~stream:1 "12345678");
    case ~follow_up_stream:None
      ~rule:
        "RFC 9113 §6.7: PING with payload <> 8 bytes MUST be FRAME_SIZE_ERROR"
      "PING with 4-byte payload" (ping_frame "1234");
    case
      ~rule:"RFC 9113 §6.7: valid PING receives PING ACK with identical payload"
      ~follow_up_stream:None "valid PING echoed with ACK"
      (ping_frame "abcdefgh");
    case ~follow_up_stream:None
      ~rule:
        "RFC 9113 §6.5: SETTINGS with non-zero stream ID MUST be PROTOCOL_ERROR"
      "SETTINGS on stream 1"
      (frame ~typ:4 ~flags:0 ~stream:1 "");
    case ~follow_up_stream:None
      ~rule:
        "RFC 9113 §6.5: SETTINGS with length not multiple of 6 MUST be \
         FRAME_SIZE_ERROR"
      "SETTINGS with 5-byte payload"
      (frame ~typ:4 ~flags:0 ~stream:0 "12345");
    case ~follow_up_stream:None
      ~rule:"RFC 9113 §6.5.2: SETTINGS_ENABLE_PUSH=2 MUST be PROTOCOL_ERROR"
      "SETTINGS_ENABLE_PUSH=2"
      (settings_frame [ (2, 2l) ]);
    case ~follow_up_stream:None
      ~rule:
        "RFC 9113 §6.5.2: SETTINGS_MAX_FRAME_SIZE < 16384 MUST be \
         PROTOCOL_ERROR"
      "SETTINGS_MAX_FRAME_SIZE=16383"
      (settings_frame [ (5, 16383l) ]);
    case ~follow_up_stream:None
      ~rule:
        "RFC 9113 §6.9: WINDOW_UPDATE with increment 0 MUST be PROTOCOL_ERROR"
      "WINDOW_UPDATE 0 on connection"
      (window_update_frame ~stream:0 0l);
    case
      ~rule:
        "RFC 9113 §6.9: WINDOW_UPDATE 0 on stream MUST be stream PROTOCOL_ERROR"
      "WINDOW_UPDATE 0 on open stream"
      (headers_frame ~end_stream:false ~stream:1 (hpack_block (std_post ()))
      ^ window_update_frame ~stream:1 0l);
    case ~follow_up_stream:None
      ~rule:"RFC 9113 §6.4: RST_STREAM on idle stream MUST be PROTOCOL_ERROR"
      "RST_STREAM on idle stream 1"
      (rst_stream_frame ~stream:1 8);
    (* --- Flow control, padding, concurrency & limits --- *)
    case
      ~rule:
        "RFC 9113 §6.1 & §6.9: padded DATA strips padding and credits padding \
         back to windows"
      ~follow_up_stream:None "padded DATA frame credits padding back"
      (headers_frame ~end_stream:false ~stream:1 (hpack_block (std_post ()))
      ^ data_frame ~end_stream:false ~padded:(Some 10) ~stream:1 "hello"
      ^ data_frame ~end_stream:true ~stream:1 "!");
    case ~follow_up_stream:None
      ~rule:"RFC 9113 §6.1: pad length >= payload length MUST be PROTOCOL_ERROR"
      "DATA with pad length >= payload length"
      (headers_frame ~end_stream:false ~stream:1 (hpack_block (std_post ()))
      ^ frame ~typ:0 ~flags:8 ~stream:1 "\x05abc");
    case
      ~config:{ Httpd.Server.default_config with max_concurrent_streams = 1 }
      ~handler:Hold ~follow_up_stream:None
      ~rule:
        "RFC 9113 §5.1.2: exceeding MAX_CONCURRENT_STREAMS MUST reset excess \
         stream"
      "exceeding MAX_CONCURRENT_STREAMS=1"
      (headers_frame ~end_stream:false ~stream:1 (hpack_block (std_post ()))
      ^ headers_frame ~end_stream:false ~stream:3 (hpack_block (std_post ())));
    case
      ~config:{ Httpd.Server.default_config with max_concurrent_streams = 1 }
      ~handler:Hold ~follow_up_stream:None
      ~rule:
        "RFC 9113 §5.1.2: repeated MAX_CONCURRENT_STREAMS rejections MUST keep \
         rejecting excess streams"
      "repeated MAX_CONCURRENT_STREAMS=1 rejections"
      (headers_frame ~end_stream:false ~stream:1 (hpack_block (std_post ()))
      ^ headers_frame ~end_stream:false ~stream:3 (hpack_block (std_post ()))
      ^ headers_frame ~end_stream:false ~stream:5 (hpack_block (std_post ()))
      ^ headers_frame ~end_stream:false ~stream:7 (hpack_block (std_post ())));
    (* --- Response semantics (RFC 9110 & RFC 9113 §8.1) --- *)
    case ~handler:No_read_204 ~follow_up_stream:(Some 3)
      ~rule:
        "RFC 9113 §8.1: empty early response (204) on open stream sends \
         RST_STREAM(NO_ERROR)"
      "early 204 on open POST resets stream"
      (headers_frame ~end_stream:false ~stream:1 (hpack_block (std_post ())));
    case ~handler:Head_or_204_with_trailers ~follow_up_stream:None
      ~rule:"RFC 9110 §6.5.1: HEAD and 204 responses suppress body and trailers"
      "HEAD and 204 suppress trailers"
      (headers_frame ~end_stream:true ~stream:1
         (hpack_block
            [ (":method", "HEAD"); (":scheme", "http"); (":path", "/item") ])
      ^ headers_frame ~end_stream:true ~stream:3
          (hpack_block (std_get ~path:"/204" ())));
    (* --- Expect: 100-continue (RFC 9110 §10.1.1) --- *)
    case ~handler:No_read_204 ~follow_up_stream:(Some 3)
      ~rule:
        "RFC 9110 §10.1.1: early rejection of Expect: 100-continue omits 100 \
         and resets stream with NO_ERROR"
      "Expect: 100-continue early rejection"
      (headers_frame ~end_stream:false ~stream:1
         (hpack_block
            (std_post ()
            @ [ ("expect", "100-continue"); ("content-length", "5") ])));
    case ~follow_up_stream:(Some 3)
      ~rule:
        "RFC 9110 §10.1.1: unsupported Expect value rejected with 417 \
         Expectation Failed"
      "unsupported Expect rejected with 417"
      (headers_frame ~end_stream:false ~stream:1
         (hpack_block
            (std_post () @ [ ("expect", "unknown"); ("content-length", "5") ])));
  ]

let () = List.iter run_case cases
