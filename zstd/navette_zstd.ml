type dstream
type cstream

external version_number : unit -> int = "navette_zstd_version_number"
external min_level : unit -> int = "navette_zstd_min_level"
external max_level : unit -> int = "navette_zstd_max_level"
external dstream_create : int -> dstream = "navette_zstd_dstream_create"
external dstream_close : dstream -> unit = "navette_zstd_dstream_close"

external dstream_decompress :
  dstream ->
  Bigstringaf.t ->
  int ->
  int ->
  Bigstringaf.t ->
  (int * int * bool, string) result = "navette_zstd_dstream_decompress"

external frame_content_size : string -> int = "navette_zstd_frame_content_size"
external cstream_create : int -> cstream = "navette_zstd_cstream_create"
external cstream_close : cstream -> unit = "navette_zstd_cstream_close"

external cstream_compress :
  cstream -> string -> int -> int -> Bigstringaf.t -> (int * int, string) result
  = "navette_zstd_cstream_compress"

external cstream_end : cstream -> Bigstringaf.t -> (int * bool, string) result
  = "navette_zstd_cstream_end"

external c_compress_string : int -> string -> string
  = "navette_zstd_compress_string"

let version () =
  let n = version_number () in
  (n / 10_000, n / 100 mod 100, n mod 100)

let validate_level level =
  let lo = min_level () and hi = max_level () in
  if level < lo || level > hi then
    invalid_arg
      (Printf.sprintf "Navette_zstd: level %d out of range [%d..%d]" level lo hi)

let validate_window_log wlog =
  if wlog < 10 || wlog > 31 then
    invalid_arg
      (Printf.sprintf "Navette_zstd: window_log_max %d out of range [10..31]"
         wlog)

let empty_ba = Bigstringaf.create 0

let make_decoder_instance ~window_log_max ~buffer_size () :
    Httpc.Client.decoder_instance =
  let d = dstream_create window_log_max in
  let out = Bigstringaf.create buffer_size in
  let in_buf = ref None in
  let in_off = ref 0 in
  let in_len = ref 0 in
  let in_frame = ref false in
  let pending_out = ref false in
  let finished = ref false in
  let state = ref `Run in
  let closed = ref false in
  (* The current frame's first bytes, enough for its header, and the bytes
     it gave so far: libzstd checks the content size that a frame declares
     when it decodes the frame in one go, but not when the frame comes in
     pieces, so the decoder checks it at the frame's end. *)
  let header = Buffer.create 18 in
  let frame_out = ref 0 in
  let close () =
    if not !closed then (
      closed := true;
      in_buf := None;
      in_len := 0;
      dstream_close d)
  in
  let fail m =
    state := `Error m;
    close ();
    `Error m
  in
  (* Counts the frame's output; at its end, whether it gave what its header
     declared, if it declared a size. *)
  let frame_end produced frame_done =
    frame_out := !frame_out + produced;
    if not frame_done then true
    else
      let declared = frame_content_size (Buffer.contents header) in
      let ok = declared < 0 || declared = !frame_out in
      Buffer.clear header;
      frame_out := 0;
      ok
  in
  let rec next () =
    match !state with
    | `End -> `End
    | `Error m -> `Error m
    | `Run ->
        if !in_len > 0 then
          match !in_buf with
          | None -> fail "internal zstd decoder state error"
          | Some buf -> (
              match dstream_decompress d buf !in_off !in_len out with
              | Error m -> fail m
              | Ok (consumed, produced, frame_done) ->
                  let keep = min consumed (18 - Buffer.length header) in
                  if keep > 0 then
                    Buffer.add_string header
                      (Bigstringaf.substring buf ~off:!in_off ~len:keep);
                  in_off := !in_off + consumed;
                  in_len := !in_len - consumed;
                  if !in_len = 0 then in_buf := None;
                  in_frame := not frame_done;
                  pending_out := produced = buffer_size && not frame_done;
                  if not (frame_end produced frame_done) then
                    fail "Data corruption detected"
                  else if produced > 0 then `Output (out, 0, produced)
                  else if consumed = 0 && not frame_done then
                    fail "zstd decoder made no progress"
                  else next ())
        else if !pending_out then (
          match dstream_decompress d empty_ba 0 0 out with
          | Error m -> fail m
          | Ok (_consumed, produced, frame_done) ->
              in_frame := not frame_done;
              pending_out := produced = buffer_size && not frame_done;
              if not (frame_end produced frame_done) then
                fail "Data corruption detected"
              else if produced > 0 then `Output (out, 0, produced)
              else (
                pending_out := false;
                next ()))
        else if !finished then
          if !in_frame then fail "truncated zstd stream"
          else (
            state := `End;
            close ();
            `End)
        else `Await
  in
  let input buf ~off ~len =
    if !state = `Run && len > 0 then (
      in_buf := Some buf;
      in_off := off;
      in_len := len)
  in
  let finish () = finished := true in
  { Httpc.Client.next; input; finish; close }

let decoder ?(window_log_max = 25) ?(buffer_size = 16384) () :
    Httpc.Client.decoder =
  validate_window_log window_log_max;
  if buffer_size <= 0 then
    invalid_arg "Navette_zstd.decoder: buffer_size must be positive";
  {
    encoding = "zstd";
    create = (fun () -> make_decoder_instance ~window_log_max ~buffer_size ());
  }

let compress_string ?(level = 3) s =
  validate_level level;
  c_compress_string level s

let chunk_buf_size = 16384

let make_encoder_stream ~level () : Httpd.Server.encoder_stream =
  let c = cstream_create level in
  let out = Bigstringaf.create chunk_buf_size in
  let buf = Buffer.create chunk_buf_size in
  let closed = ref false in
  let close () =
    if not !closed then (
      closed := true;
      cstream_close c)
  in
  let feed s =
    if !closed then invalid_arg "Navette_zstd: encoder stream already closed";
    let len = String.length s in
    let rec loop off =
      if off < len then
        match cstream_compress c s off (len - off) out with
        | Error m ->
            close ();
            failwith ("Navette_zstd: " ^ m)
        | Ok (consumed, produced) ->
            if produced > 0 then
              Buffer.add_string buf
                (Bigstringaf.substring out ~off:0 ~len:produced);
            if consumed = 0 && produced = 0 then (
              close ();
              failwith "Navette_zstd: encoder made no progress")
            else loop (off + consumed)
    in
    loop 0;
    if Buffer.length buf > 0 then (
      let chunk = Buffer.contents buf in
      Buffer.clear buf;
      Some chunk)
    else None
  in
  let finish () =
    if !closed then None
    else
      let rec loop () =
        match cstream_end c out with
        | Error m ->
            close ();
            failwith ("Navette_zstd: " ^ m)
        | Ok (produced, done_) ->
            if produced > 0 then
              Buffer.add_string buf
                (Bigstringaf.substring out ~off:0 ~len:produced);
            if not done_ then loop ()
      in
      loop ();
      close ();
      if Buffer.length buf > 0 then (
        let chunk = Buffer.contents buf in
        Buffer.clear buf;
        Some chunk)
      else None
  in
  { Httpd.Server.feed; finish; close }

let encoder ?(level = 3) () : Httpd.Server.encoder =
  validate_level level;
  {
    encoding = "zstd";
    compress_string = (fun s -> c_compress_string level s);
    create_stream = (fun () -> make_encoder_stream ~level ());
  }

let decompress_string ?(window_log_max = 25) ?max s =
  validate_window_log window_log_max;
  match max with
  | Some m when m < 0 -> Error "maximum decompressed size exceeded"
  | _ ->
      let dec = make_decoder_instance ~window_log_max ~buffer_size:16384 () in
      let buf = Buffer.create (min 65536 (String.length s * 2)) in
      let fed = ref false in
      let rec loop () =
        match dec.next () with
        | `Output (ba, off, len) -> (
            match max with
            | Some m when len > m - Buffer.length buf ->
                dec.close ();
                Error "maximum decompressed size exceeded"
            | _ ->
                Buffer.add_string buf (Bigstringaf.substring ba ~off ~len);
                loop ())
        | `End -> Ok (Buffer.contents buf)
        | `Error m -> Error m
        | `Await ->
            if not !fed then (
              fed := true;
              let len = String.length s in
              (if len > 0 then
                 let ba = Bigstringaf.of_string ~off:0 ~len s in
                 dec.input ba ~off:0 ~len);
              dec.finish ();
              loop ())
            else (
              dec.close ();
              Error "unexpected await after finish")
      in
      Fun.protect ~finally:dec.close loop
