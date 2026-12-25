type dstream
type cstream

external version_number : unit -> int = "navette_zstd_version_number"
external min_level : unit -> int = "navette_zstd_min_level"
external max_level : unit -> int = "navette_zstd_max_level"

external window_log_bounds : unit -> int * int
  = "navette_zstd_window_log_bounds"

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

external cstream_flush : cstream -> Bigstringaf.t -> (int * bool, string) result
  = "navette_zstd_cstream_flush"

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
  let lo, hi = window_log_bounds () in
  if wlog < lo || wlog > hi then
    invalid_arg
      (Printf.sprintf "Navette_zstd: window_log_max %d out of range [%d..%d]"
         wlog lo hi)

let empty_ba = Bigstringaf.create 0

(* The structure of the frames, followed through the bytes that libzstd
   consumes. libzstd's streaming decoder takes a compressed block of size 0
   for an empty block, which RFC 8878 does not allow (such a block has at
   least the headers of its literals and its sequences) and which libzstd
   refuses when it decodes the frame in one go: the scanner refuses it
   whichever way the frame comes. It stops following a stream that it does
   not recognize, which libzstd then refuses. *)
module Scan = struct
  type stage =
    | Magic  (** The 4 bytes of a frame's magic number. *)
    | Descriptor  (** A zstd frame's header descriptor. *)
    | Skippable_size  (** The 4 bytes of a skippable frame's size. *)
    | Block_header  (** The 3 bytes of a block's header. *)
    | Skip  (** [skip] bytes, then [after]. *)
    | Off

  type t = {
    mutable stage : stage;
    mutable acc : int32;  (** The bytes of the field so far, little-endian. *)
    mutable got : int;  (** How many. *)
    mutable skip : int64;
    mutable after : stage;
    mutable checksum : bool;  (** Whether the current frame has one. *)
  }

  let create () =
    {
      stage = Magic;
      acc = 0l;
      got = 0;
      skip = 0L;
      after = Magic;
      checksum = false;
    }

  let skip t n after =
    if n = 0L then t.stage <- after
    else (
      t.stage <- Skip;
      t.skip <- n;
      t.after <- after)

  (* A field of [n] bytes (n <= 4), once complete. *)
  let field t n c =
    t.acc <-
      Int32.logor t.acc
        (Int32.shift_left (Int32.of_int (Char.code c)) (8 * t.got));
    t.got <- t.got + 1;
    if t.got < n then None
    else
      let v = t.acc in
      t.acc <- 0l;
      t.got <- 0;
      Some v

  let u32_to_int64 v = Int64.logand (Int64.of_int32 v) 0xFFFF_FFFFL

  (* Whether [len] bytes of [buf] from [off] may go to libzstd: at the start
     of a frame, only those of a magic number of RFC 8878. libzstd may also
     know the formats before it (v0.7 and earlier), whose decoders ignore the
     limit on the window. *)
  let may_start t buf ~off ~len =
    t.stage <> Magic
    ||
    let n = min 4 (t.got + len) in
    let v = ref t.acc in
    for i = t.got to n - 1 do
      let c =
        Int32.of_int (Char.code (Bigstringaf.get buf (off + i - t.got)))
      in
      v := Int32.logor !v (Int32.shift_left c (8 * i))
    done;
    let mask =
      if n = 4 then 0xFFFF_FFFFl else Int32.sub (Int32.shift_left 1l (8 * n)) 1l
    in
    let skippable = Int32.logand mask (Int32.lognot 0xFl) in
    !v = Int32.logand 0xFD2FB528l mask
    || Int32.logand !v skippable = Int32.logand 0x184D2A50l skippable

  (* Follows [len] bytes of [buf] from [off]. [Error] for a compressed
     block of size 0. *)
  let feed t buf ~off ~len =
    let i = ref off and stop = off + len and bad = ref false in
    while !i < stop && not !bad do
      (match t.stage with
      | Off -> i := stop
      | Skip ->
          let avail = Int64.of_int (stop - !i) in
          let n = Int64.min t.skip avail in
          t.skip <- Int64.sub t.skip n;
          i := !i + Int64.to_int n;
          if t.skip = 0L then t.stage <- t.after
      | Magic ->
          (match field t 4 (Bigstringaf.get buf !i) with
          | Some 0xFD2FB528l -> t.stage <- Descriptor
          | Some m when Int32.logand m 0xFFFFFFF0l = 0x184D2A50l ->
              t.stage <- Skippable_size
          | Some _ -> t.stage <- Off
          | None -> ());
          incr i
      | Skippable_size ->
          (match field t 4 (Bigstringaf.get buf !i) with
          | Some n -> skip t (u32_to_int64 n) Magic
          | None -> ());
          incr i
      | Descriptor ->
          let d = Char.code (Bigstringaf.get buf !i) in
          incr i;
          let single_segment = d land 0x20 <> 0 in
          t.checksum <- d land 0x04 <> 0;
          let window = if single_segment then 0 else 1 in
          let dictionary = [| 0; 1; 2; 4 |].(d land 3) in
          let content_size =
            match d lsr 6 with
            | 0 -> if single_segment then 1 else 0
            | 1 -> 2
            | 2 -> 4
            | _ -> 8
          in
          skip t
            (Int64.of_int (window + dictionary + content_size))
            Block_header
      | Block_header ->
          (match field t 3 (Bigstringaf.get buf !i) with
          | Some h32 ->
              let h = Int32.to_int h32 in
              let last = h land 1 = 1
              and kind = (h lsr 1) land 3
              and size = h lsr 3 in
              if kind = 2 && size = 0 then bad := true
              else
                (* Its content (one byte for RLE), then, after the last
                   block, the frame's checksum, if any. *)
                let content = if kind = 1 then 1 else size in
                let checksum = if last && t.checksum then 4 else 0 in
                skip t
                  (Int64.of_int (content + checksum))
                  (if last then Magic else Block_header)
          | None -> ());
          incr i);
      ()
    done;
    if !bad then Error () else Ok ()
end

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
  let scan = Scan.create () in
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
      let ok = declared = -1 || (declared >= 0 && declared = !frame_out) in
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
          | Some buf
            when not (Scan.may_start scan buf ~off:!in_off ~len:!in_len) ->
              fail "Unknown frame descriptor"
          | Some buf -> (
              match dstream_decompress d buf !in_off !in_len out with
              | Error m -> fail m
              | Ok (consumed, produced, frame_done) -> (
                  match Scan.feed scan buf ~off:!in_off ~len:consumed with
                  | Error () -> fail "Data corruption detected"
                  | Ok () ->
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
                      else next ()))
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

let decoder ?(window_log_max = 23) ?(buffer_size = 16384) () :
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
  (* [step], a flush or the frame's end, until it has given everything. *)
  let rec give_all step =
    match step c out with
    | Error m ->
        close ();
        failwith ("Navette_zstd: " ^ m)
    | Ok (produced, done_) ->
        if produced > 0 then
          Buffer.add_string buf (Bigstringaf.substring out ~off:0 ~len:produced);
        if not done_ then give_all step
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
    (* Flushed, so that the client can decompress all of [s] now: a stream may
       stop there for long, as one of events does. *)
    if len > 0 then (
      loop 0;
      give_all cstream_flush);
    if Buffer.length buf > 0 then (
      let chunk = Buffer.contents buf in
      Buffer.clear buf;
      Some chunk)
    else None
  in
  let finish () =
    if !closed then None
    else (
      give_all cstream_end;
      close ();
      if Buffer.length buf > 0 then (
        let chunk = Buffer.contents buf in
        Buffer.clear buf;
        Some chunk)
      else None)
  in
  { Httpd.Server.feed; finish; close }

let encoder ?(level = 3) () : Httpd.Server.encoder =
  validate_level level;
  {
    encoding = "zstd";
    compress_string = (fun s -> c_compress_string level s);
    create_stream = (fun () -> make_encoder_stream ~level ());
  }

let decompress_string ?(window_log_max = 23) ?max s =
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
