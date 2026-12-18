(* The header's flags. *)
let fhcrc = 2
let fextra = 4
let fname = 8
let fcomment = 16

type state =
  | Member (* before a member, or after one: the input may end here *)
  | Fixed of int (* bytes read of the header's first 10 *)
  | Extra_length of int * int (* bytes read of XLEN, and its value *)
  | Extra of int (* bytes left of the extra field *)
  | Name
  | Comment
  | Header_crc of int * int (* bytes read of CRC16, and its value *)
  | Deflate of Zlib.stream
  | Trailer of int (* bytes read of CRC32 and ISIZE *)
  | Ended
  | Failed of string

type t = {
  mutable state : state;
  mutable members : int; (* complete so far *)
  mutable flags : int;
  mutable header_crc : int32; (* of the header's bytes, for FHCRC *)
  trailer : Bytes.t;
  out : Bigstringaf.t; (* the output that [next] gives *)
  zout : Bytes.t; (* where zlib writes its output, copied to [out] *)
  zin : Bytes.t;
      (* zlib reads bytes, not bigstrings: the input's bytes are copied
         here. From [zpos] to [zstop], they are those of [input] just
         before [pos]. *)
  mutable zpos : int;
  mutable zstop : int;
  mutable pending : bool;
      (* zlib filled [zout]: it may hold more output, without more input *)
  mutable crc : int32; (* of the member's output *)
  mutable size : int32; (* of the member's output, modulo 2^32 *)
  (* The input: [input] from [pos] to [stop]. *)
  mutable input : Bigstringaf.t;
  mutable pos : int;
  mutable stop : int;
  mutable eof : bool;
}

let create ?(buffer_size = 16384) () =
  if buffer_size <= 0 then
    invalid_arg "Gunzip.create: buffer_size must be positive";
  {
    state = Member;
    members = 0;
    flags = 0;
    header_crc = 0l;
    trailer = Bytes.create 8;
    out = Bigstringaf.create buffer_size;
    zout = Bytes.create buffer_size;
    zin = Bytes.create 16384;
    zpos = 0;
    zstop = 0;
    pending = false;
    crc = 0l;
    size = 0l;
    input = Bigstringaf.empty;
    pos = 0;
    stop = 0;
    eof = false;
  }

let input t buf ~off ~len =
  if len > 0 then (
    t.input <- buf;
    t.pos <- off;
    t.stop <- off + len)

let finish t = t.eof <- true

(* zlib's memory is freed now rather than by the GC. *)
let end_deflate t =
  match t.state with Deflate z -> Zlib.inflate_end z | _ -> ()

let drop_input t =
  t.input <- Bigstringaf.empty;
  t.pos <- 0;
  t.stop <- 0

let close t =
  end_deflate t;
  drop_input t;
  match t.state with Failed _ -> () | _ -> t.state <- Ended

let fail t m =
  end_deflate t;
  drop_input t;
  t.state <- Failed m;
  `Error m

(* One byte of the input, which must have one. *)
let byte t =
  let c = Bigstringaf.get t.input t.pos in
  t.pos <- t.pos + 1;
  Char.code c

(* One byte of a header, counted in its CRC when FHCRC may be checked. *)
let header_byte ?(crc = true) t =
  let c = byte t in
  if crc then
    t.header_crc <-
      Zlib.update_crc_string t.header_crc (String.make 1 (Char.chr c)) 0 1;
  c

(* [n] bytes of a header, from [input]. *)
let header_bytes t n =
  if t.flags land fhcrc <> 0 then
    t.header_crc <-
      Zlib.update_crc_string t.header_crc
        (Bigstringaf.substring t.input ~off:t.pos ~len:n)
        0 n;
  t.pos <- t.pos + n

let rec next t =
  match t.state with
  | Failed m -> `Error m
  | Ended -> `End
  | Deflate z -> inflate t z
  | Member ->
      if t.pos < t.stop then (
        t.header_crc <- 0l;
        t.state <- Fixed 0;
        next t)
      else if t.eof then (
        drop_input t;
        t.state <- Ended;
        `End)
      else (
        drop_input t;
        `Await)
  | _ when t.pos = t.stop ->
      if t.eof then fail t "truncated"
      else (
        drop_input t;
        `Await)
  | Fixed n -> (
      let c = header_byte ~crc:(n < 4 || t.flags land fhcrc <> 0) t in
      let not_gzip () =
        fail t
          (if t.members = 0 then "not gzip data" else "data after the gzip data")
      in
      match n with
      | 0 when c <> 0x1f -> not_gzip ()
      | 1 when c <> 0x8b -> not_gzip ()
      | 2 when c <> 8 ->
          fail t (Printf.sprintf "compression method %d, not deflate" c)
      | 3 when c land 0xe0 <> 0 -> fail t "reserved flags set"
      | _ ->
          if n = 3 then t.flags <- c;
          if n = 9 then field t `Extra else t.state <- Fixed (n + 1);
          next t)
  | Extra_length (n, v) ->
      let v =
        v lor (header_byte ~crc:(t.flags land fhcrc <> 0) t lsl (8 * n))
      in
      if n = 0 then t.state <- Extra_length (1, v)
      else if v = 0 then field t `Name
      else t.state <- Extra v;
      next t
  | Extra left ->
      let n = min left (t.stop - t.pos) in
      header_bytes t n;
      if n = left then field t `Name else t.state <- Extra (left - n);
      next t
  | (Name | Comment) as s -> (
      let rec nul i =
        if i = t.stop then None
        else if Bigstringaf.get t.input i = '\000' then Some i
        else nul (i + 1)
      in
      match nul t.pos with
      | None ->
          header_bytes t (t.stop - t.pos);
          next t
      | Some i ->
          header_bytes t (i + 1 - t.pos);
          field t (if s = Name then `Comment else `Header_crc);
          next t)
  | Header_crc (n, v) ->
      (* Not counted in the CRC it checks. *)
      let v = v lor (byte t lsl (8 * n)) in
      if n = 0 then (
        t.state <- Header_crc (1, v);
        next t)
      else if v <> Int32.to_int t.header_crc land 0xffff then
        fail t "a header CRC that does not match the header"
      else (
        field t `Deflate;
        next t)
  | Trailer n ->
      Bytes.set t.trailer n (Char.chr (byte t));
      if n < 7 then (
        t.state <- Trailer (n + 1);
        next t)
      else if Bytes.get_int32_le t.trailer 0 <> t.crc then
        fail t "a CRC-32 that does not match the data"
      else if Bytes.get_int32_le t.trailer 4 <> t.size then
        fail t "a length that does not match the data"
      else (
        t.members <- t.members + 1;
        t.state <- Member;
        next t)

(* The header's next field that the flags announce, or the deflate data. *)
and field t f =
  let has flag = t.flags land flag <> 0 in
  match f with
  | `Extra when has fextra -> t.state <- Extra_length (0, 0)
  | `Extra -> field t `Name
  | `Name when has fname -> t.state <- Name
  | `Name -> field t `Comment
  | `Comment when has fcomment -> t.state <- Comment
  | `Comment -> field t `Header_crc
  | `Header_crc when has fhcrc -> t.state <- Header_crc (0, 0)
  | `Header_crc | `Deflate ->
      t.crc <- 0l;
      t.size <- 0l;
      t.zpos <- 0;
      t.zstop <- 0;
      t.pending <- false;
      (* Raw deflate data, without zlib's header. *)
      t.state <- Deflate (Zlib.inflate_init false)

and inflate t z =
  if t.zpos = t.zstop && t.pos < t.stop then (
    let n = min (t.stop - t.pos) (Bytes.length t.zin) in
    Bigstringaf.blit_to_bytes t.input ~src_off:t.pos t.zin ~dst_off:0 ~len:n;
    t.pos <- t.pos + n;
    t.zpos <- 0;
    t.zstop <- n);
  if t.zpos = t.zstop && not t.pending then
    if t.eof then fail t "truncated"
    else (
      drop_input t;
      `Await)
  else
    match
      Zlib.inflate z t.zin t.zpos (t.zstop - t.zpos) t.zout 0
        (Bytes.length t.zout) Zlib.Z_NO_FLUSH
    with
    | exception Zlib.Error (_, m) -> fail t ("invalid deflate data: " ^ m)
    | finished, used_in, used_out ->
        t.zpos <- t.zpos + used_in;
        t.pending <- (not finished) && used_out = Bytes.length t.zout;
        if finished then (
          (* zlib reads no byte past the end of the deflate data: those it
             did not use go back to the input, for the trailer. *)
          t.pos <- t.pos - (t.zstop - t.zpos);
          t.zpos <- 0;
          t.zstop <- 0;
          end_deflate t;
          t.state <- Trailer 0);
        if used_out > 0 then (
          t.crc <- Zlib.update_crc t.crc t.zout 0 used_out;
          t.size <- Int32.add t.size (Int32.of_int used_out);
          Bigstringaf.blit_from_bytes t.zout ~src_off:0 t.out ~dst_off:0
            ~len:used_out;
          `Output (t.out, 0, used_out))
        else if finished || used_in > 0 || t.zpos = t.zstop then next t
        else fail t "invalid deflate data: no progress"
