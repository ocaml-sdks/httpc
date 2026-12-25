(* Response compression (gzip / deflate) and RFC 9110 Accept-Encoding
   negotiation for httpd. *)

type encoding = Gzip | Deflate

type encoder_stream = {
  feed : string -> string option;
  finish : unit -> string option;
  close : unit -> unit;
}

type encoder = {
  encoding : string;
  compress_string : string -> string;
  create_stream : unit -> encoder_stream;
}

let encoding_name = function Gzip -> "gzip" | Deflate -> "deflate"

let equal_lower a b =
  let n = String.length a in
  n = String.length b
  &&
  let rec loop i =
    i = n
    ||
    let c = Char.lowercase_ascii (String.unsafe_get a i) in
    c = String.unsafe_get b i && loop (i + 1)
  in
  loop 0

(* RFC 9110 §12.4.2 qvalue:
   "0" [ "." 0*3DIGIT ] / "1" [ "." 0*3("0") ] *)
let parse_qvalue s =
  let s = String.trim s in
  let n = String.length s in
  if n = 0 then None
  else if s = "1" || s = "1." || s = "1.0" || s = "1.00" || s = "1.000" then
    Some 1.
  else if s.[0] = '0' then
    if n = 1 then Some 0.
    else if s.[1] = '.' && n <= 5 then
      let rec digits i =
        if i >= n then true
        else
          let c = s.[i] in
          c >= '0' && c <= '9' && digits (i + 1)
      in
      if digits 2 then Float.of_string_opt s else None
    else None
  else None

let parse_q params =
  let rec loop = function
    | [] -> Some 1.
    | p :: rest -> (
        match String.index_opt p '=' with
        | Some i ->
            let k = String.trim (String.sub p 0 i) in
            if equal_lower k "q" then
              parse_qvalue (String.sub p (i + 1) (String.length p - i - 1))
            else loop rest
        | None -> loop rest)
  in
  loop params

(* Negotiate the best supported encoding from all Accept-Encoding request
   headers, following RFC 9110 §12.5.3. Returns None if no Accept-Encoding
   header is present, no offered encoder is acceptable (q > 0), or the client
   prefers [identity]. Ties are
   broken by server preference order (earlier in [encoders] wins). *)
let negotiate_encoders encoders headers =
  let has_ae = ref false in
  let qs = Hashtbl.create 8 in
  let q_star = ref None in
  let set_q name q =
    match Hashtbl.find_opt qs name with
    | None -> Hashtbl.replace qs name q
    | Some prev -> Hashtbl.replace qs name (Float.max prev q)
  in
  let set_star q =
    match !q_star with
    | None -> q_star := Some q
    | Some prev -> q_star := Some (Float.max prev q)
  in
  List.iter
    (fun (name, value) ->
      if equal_lower name "accept-encoding" then (
        has_ae := true;
        List.iter
          (fun item ->
            match String.split_on_char ';' item with
            | [] -> ()
            | coding :: params -> (
                let coding = String.lowercase_ascii (String.trim coding) in
                if coding <> "" then
                  match parse_q params with
                  | None -> ()
                  | Some q -> (
                      match coding with
                      | "*" -> set_star q
                      | "x-gzip" -> set_q "gzip" q
                      | c -> set_q c q)))
          (String.split_on_char ',' value)))
    headers;
  if not !has_ae then None
  else
    let fallback = match !q_star with Some q -> q | None -> 0. in
    let best = ref None in
    (* What the client says of no encoding: one that it likes less is not
       used, one that it likes as much is. *)
    let identity =
      Option.value (Hashtbl.find_opt qs "identity") ~default:fallback
    in
    let best_q = ref 0. in
    List.iter
      (fun (enc : encoder) ->
        let lc = String.lowercase_ascii enc.encoding in
        let q =
          match Hashtbl.find_opt qs lc with Some q -> q | None -> fallback
        in
        if q > !best_q && q >= identity then (
          best_q := q;
          best := Some enc))
      encoders;
    !best

let has_header headers lower_name =
  List.exists (fun (n, _) -> equal_lower n lower_name) headers

let has_no_transform headers =
  List.exists
    (fun (n, v) ->
      equal_lower n "cache-control"
      && List.exists
           (fun tok -> equal_lower (String.trim tok) "no-transform")
           (String.split_on_char ',' v))
    headers

let add_vary_accept_encoding headers =
  let has_star = ref false in
  let has_ae = ref false in
  List.iter
    (fun (n, v) ->
      if equal_lower n "vary" then
        List.iter
          (fun tok ->
            let t = String.trim tok in
            if t = "*" then has_star := true
            else if equal_lower t "accept-encoding" then has_ae := true)
          (String.split_on_char ',' v))
    headers;
  if !has_star || !has_ae then headers
  else
    let merged = ref false in
    let headers =
      List.map
        (fun ((n, v) as pair) ->
          if (not !merged) && equal_lower n "vary" then (
            merged := true;
            let v = String.trim v in
            if v = "" then (n, "Accept-Encoding")
            else (n, v ^ ", Accept-Encoding"))
          else pair)
        headers
    in
    if !merged then headers else headers @ [ ("vary", "Accept-Encoding") ]

(* RFC 9110 §8.8.3.3: applying a content coding changes the representation,
   so a strong ETag ("...") must be weakened to W/"...". *)
let weaken_etag value =
  let v = String.trim value in
  if String.length v > 0 && v.[0] = '"' then "W/" ^ v else value

let update_headers_compressed encoding_name headers =
  let headers =
    List.filter_map
      (fun (n, v) ->
        (* A range would be one of the bytes before the compression. *)
        if equal_lower n "content-length" || equal_lower n "accept-ranges" then
          None
        else if equal_lower n "etag" then Some (n, weaken_etag v)
        else Some (n, v))
      headers
  in
  let headers = add_vary_accept_encoding headers in
  headers @ [ ("content-encoding", String.lowercase_ascii encoding_name) ]

(* RFC 1952 gzip 10-byte header: ID1=1f ID2=8b CM=08 FLG=00 MTIME=0 XFL=0 OS=ff *)
let gzip_header = "\x1f\x8b\x08\x00\x00\x00\x00\x00\x00\xff"

let gzip_trailer ~crc ~isize =
  let b = Bytes.create 8 in
  Bytes.set_int32_le b 0 crc;
  Bytes.set_int32_le b 4 isize;
  Bytes.unsafe_to_string b

let chunk_buf_size = 16384

let compress_string ~level encoding input =
  let use_zlib_header = match encoding with Gzip -> false | Deflate -> true in
  let zs = Zlib.deflate_init level use_zlib_header in
  Fun.protect
    ~finally:(fun () -> try Zlib.deflate_end zs with Zlib.Error _ -> ())
    (fun () ->
      let out = Bytes.create chunk_buf_size in
      let buf = Buffer.create (max 64 (String.length input / 2)) in
      (match encoding with
      | Gzip -> Buffer.add_string buf gzip_header
      | Deflate -> ());
      let len = String.length input in
      let rec feed off =
        if off < len then (
          let _finished, used_in, used_out =
            Zlib.deflate_string zs input off (len - off) out 0 chunk_buf_size
              Zlib.Z_NO_FLUSH
          in
          if used_out > 0 then Buffer.add_subbytes buf out 0 used_out;
          feed (off + used_in))
      in
      feed 0;
      let rec finish () =
        let finished, _used_in, used_out =
          Zlib.deflate_string zs "" 0 0 out 0 chunk_buf_size Zlib.Z_FINISH
        in
        if used_out > 0 then Buffer.add_subbytes buf out 0 used_out;
        if not finished then finish ()
      in
      finish ();
      (match encoding with
      | Gzip ->
          let crc = Zlib.update_crc_string 0l input 0 len in
          let isize = Int32.of_int len in
          Buffer.add_string buf (gzip_trailer ~crc ~isize)
      | Deflate -> ());
      Buffer.contents buf)

type stream_state = {
  encoding : encoding;
  zs : Zlib.stream;
  out : bytes;
  buf : Buffer.t;
  mutable header_emitted : bool;
  mutable crc : int32;
  mutable isize : int32;
  mutable done_ : bool;
  mutable ended : bool;
}

let end_stream st =
  if not st.ended then (
    st.ended <- true;
    (* It frees the stream, but fails if it had more to write, as when the
       response did not go to its end; and this may run from the GC. *)
    try Zlib.deflate_end st.zs with Zlib.Error _ -> ())

let create_stream ~level encoding =
  let use_zlib_header = match encoding with Gzip -> false | Deflate -> true in
  let zs = Zlib.deflate_init level use_zlib_header in
  let st =
    {
      encoding;
      zs;
      out = Bytes.create chunk_buf_size;
      buf = Buffer.create chunk_buf_size;
      header_emitted = (match encoding with Gzip -> false | Deflate -> true);
      crc = 0l;
      isize = 0l;
      done_ = false;
      ended = false;
    }
  in
  Gc.finalise end_stream st;
  st

let stream_feed st s =
  if not st.header_emitted then (
    st.header_emitted <- true;
    Buffer.add_string st.buf gzip_header);
  let len = String.length s in
  if len > 0 then (
    (match st.encoding with
    | Gzip ->
        st.crc <- Zlib.update_crc_string st.crc s 0 len;
        st.isize <- Int32.add st.isize (Int32.of_int len)
    | Deflate -> ());
    (* Flushed, so that the client can decompress all of [s] now: a stream
       may stop there for long, as one of events does. The flush is over when
       it leaves room in the output. *)
    let rec loop off =
      let _finished, used_in, used_out =
        Zlib.deflate_string st.zs s off (len - off) st.out 0 chunk_buf_size
          Zlib.Z_SYNC_FLUSH
      in
      if used_out > 0 then Buffer.add_subbytes st.buf st.out 0 used_out;
      if used_out = chunk_buf_size || off + used_in < len then
        loop (off + used_in)
    in
    loop 0);
  if Buffer.length st.buf > 0 then (
    let chunk = Buffer.contents st.buf in
    Buffer.clear st.buf;
    Some chunk)
  else None

let stream_finish st =
  if not st.header_emitted then (
    st.header_emitted <- true;
    Buffer.add_string st.buf gzip_header);
  let rec loop () =
    let finished, _used_in, used_out =
      Zlib.deflate_string st.zs "" 0 0 st.out 0 chunk_buf_size Zlib.Z_FINISH
    in
    if used_out > 0 then Buffer.add_subbytes st.buf st.out 0 used_out;
    if not finished then loop ()
  in
  loop ();
  (match st.encoding with
  | Gzip -> Buffer.add_string st.buf (gzip_trailer ~crc:st.crc ~isize:st.isize)
  | Deflate -> ());
  end_stream st;
  st.done_ <- true;
  if Buffer.length st.buf > 0 then (
    let chunk = Buffer.contents st.buf in
    Buffer.clear st.buf;
    Some chunk)
  else None

let builtin_encoder ~level encoding =
  {
    encoding = encoding_name encoding;
    compress_string = (fun s -> compress_string ~level encoding s);
    create_stream =
      (fun () ->
        let st = create_stream ~level encoding in
        {
          feed = (fun s -> stream_feed st s);
          finish = (fun () -> stream_finish st);
          close = (fun () -> end_stream st);
        });
  }

let validate_options ~level ~min_size ~encoders =
  if level < 1 || level > 9 then
    invalid_arg "Httpd.Server.compress: level must be between 1 and 9";
  if min_size < 0 then
    invalid_arg "Httpd.Server.compress: min_size must be non-negative";
  List.iter
    (fun (e : encoder) ->
      (* [*] is a token, but in Accept-Encoding, it is any coding. *)
      let lc = String.lowercase_ascii e.encoding in
      if
        (not (Navette_kit.Headers.is_name e.encoding))
        || lc = "identity" || lc = "*"
      then
        invalid_arg
          (Printf.sprintf "Httpd.Server.compress: invalid encoder encoding %S"
             e.encoding))
    encoders
