(* HTTP/2 frames as a client that may be hostile sends them, for the tests
   that write bytes to the server. *)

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

let goaway_frame ?(last = 0) code =
  let b = Bytes.create 8 in
  Bytes.set_int32_be b 0 (Int32.of_int last);
  Bytes.set_int32_be b 4 (Int32.of_int code);
  frame ~typ:7 ~flags:0 ~stream:0 (Bytes.unsafe_to_string b)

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
