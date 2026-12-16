module Crc = Checkseum.Crc32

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
  | Deflate of De.Inf.decoder
  | Trailer of int (* bytes read of CRC32 and ISIZE *)
  | Ended
  | Failed of string

type t = {
  mutable state : state;
  mutable members : int; (* complete so far *)
  mutable flags : int;
  mutable header_crc : Crc.t; (* of the header's bytes, for FHCRC *)
  trailer : Bytes.t;
  out : De.bigstring;
  window : De.window;
  mutable crc : Crc.t; (* of the member's output *)
  mutable size : int32; (* of the member's output, modulo 2^32 *)
  mutable handed_out : bool; (* [out] holds output given by [next] *)
  (* The input: [carry] first, then [input] from [pos] to [stop]. *)
  mutable input : Bigstringaf.t;
  mutable pos : int;
  mutable stop : int;
  mutable eof : bool;
  mutable carry : string;
      (* bytes that [De.Inf] read past the end of the deflate data, and that
         came before [input]: the trailer's first bytes *)
  mutable given : bool; (* [input] from [pos] was given to [De.Inf] *)
  mutable recent : string;
      (* the last bytes given to [De.Inf] before [input], at most
         [recent_max] *)
}

(* [De.Inf] may read bytes past the end of the deflate data: one in the
   tests; from decompress 1.6.1's code, at most 3, as it holds at most 30
   bits. 8 leaves a margin, and fits in a trailer. *)
let recent_max = 8

let create ?(buffer_size = 16384) () =
  {
    state = Member;
    members = 0;
    flags = 0;
    header_crc = Crc.default;
    trailer = Bytes.create 8;
    out = De.bigstring_create buffer_size;
    window = De.make_window ~bits:15;
    crc = Crc.default;
    size = 0l;
    handed_out = false;
    input = Bigstringaf.empty;
    pos = 0;
    stop = 0;
    eof = false;
    carry = "";
    given = false;
    recent = "";
  }

let input t buf ~off ~len =
  if len > 0 then (
    t.input <- buf;
    t.pos <- off;
    t.stop <- off + len;
    t.given <- false)

let finish t = t.eof <- true

let fail t m =
  t.state <- Failed m;
  `Error m

let available t = String.length t.carry + (t.stop - t.pos)

(* One byte of the input, which must have one. *)
let byte t =
  if t.carry <> "" then (
    let c = t.carry.[0] in
    t.carry <- String.sub t.carry 1 (String.length t.carry - 1);
    Char.code c)
  else
    let c = Bigstringaf.get t.input t.pos in
    t.pos <- t.pos + 1;
    Char.code c

(* One byte of a header, counted in its CRC. [carry] is empty in a header:
   it holds less than a trailer. *)
let header_byte t =
  let c = byte t in
  t.header_crc <-
    Crc.digest_string (String.make 1 (Char.chr c)) 0 1 t.header_crc;
  c

(* [n] bytes of a header, from [input]. *)
let header_bytes t n =
  t.header_crc <- Crc.digest_bigstring t.input t.pos n t.header_crc;
  t.pos <- t.pos + n

(* The last [n] bytes of [s]. *)
let last n s = String.sub s (String.length s - n) n

let output t n =
  t.crc <- Crc.digest_bigstring t.out 0 n t.crc;
  t.size <- Int32.add t.size (Int32.of_int n);
  t.handed_out <- true;
  `Output (t.out, 0, n)

let rec next t =
  if t.handed_out then (
    t.handed_out <- false;
    match t.state with Deflate d -> De.Inf.flush d | _ -> ());
  match t.state with
  | Failed m -> `Error m
  | Ended -> `End
  | Deflate d -> inflate t d
  | Member ->
      if available t > 0 then (
        t.header_crc <- Crc.default;
        t.state <- Fixed 0;
        next t)
      else if t.eof then (
        t.state <- Ended;
        `End)
      else `Await
  | _ when available t = 0 -> if t.eof then fail t "truncated" else `Await
  | Fixed n -> (
      let c = header_byte t in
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
      let v = v lor (header_byte t lsl (8 * n)) in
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
      else if v <> Int32.to_int (Crc.to_int32 t.header_crc) land 0xffff then
        fail t "a header CRC that does not match the header"
      else (
        field t `Deflate;
        next t)
  | Trailer n ->
      Bytes.set t.trailer n (Char.chr (byte t));
      if n < 7 then (
        t.state <- Trailer (n + 1);
        next t)
      else if Bytes.get_int32_le t.trailer 0 <> Crc.to_int32 t.crc then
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
      t.crc <- Crc.default;
      t.size <- 0l;
      t.recent <- "";
      t.given <- false;
      t.state <- Deflate (De.Inf.decoder `Manual ~o:t.out ~w:t.window)

(* decompress 1.6.1 raises [Invalid_argument] on some invalid data, such
   as the header of a dynamic block followed by zeros. *)
and decode d =
  match De.Inf.decode d with
  | r -> r
  | exception Invalid_argument m -> `Malformed m

and inflate t d =
  if (not t.given) && t.pos < t.stop then (
    De.Inf.src d t.input t.pos (t.stop - t.pos);
    t.given <- true);
  match decode d with
  | `Await ->
      (* The input given is used. *)
      if t.given then (
        let n = min (t.stop - t.pos) recent_max in
        let s =
          t.recent ^ Bigstringaf.substring t.input ~off:(t.stop - n) ~len:n
        in
        t.recent <- last (min recent_max (String.length s)) s;
        t.pos <- t.stop;
        t.given <- false);
      if t.eof then fail t "truncated" else `Await
  | `Flush ->
      let n = Bigstringaf.length t.out - De.Inf.dst_rem d in
      if n > 0 then output t n
      else (
        De.Inf.flush d;
        next t)
  | `Malformed m -> fail t ("invalid deflate data: " ^ m)
  | `End ->
      (* [De.Inf] may have read bytes past the end of the deflate data: it
         gives them back one at a time, at each call that follows. Some may
         have come before [input]. *)
      let rec settle u k =
        if k = 0 then u
        else
          match decode d with
          | `End when De.Inf.src_rem d <> u -> settle (De.Inf.src_rem d) (k - 1)
          | _ -> u
      in
      let u = settle (De.Inf.src_rem d) recent_max in
      let given = if t.given then t.stop - t.pos else 0 in
      if u < 0 || u > given + String.length t.recent then
        fail t "invalid deflate data: its end cannot be located"
      else (
        if u <= given then t.pos <- t.stop - u
        else t.carry <- last (u - given) t.recent;
        t.given <- false;
        t.recent <- "";
        t.state <- Trailer 0;
        let n = Bigstringaf.length t.out - De.Inf.dst_rem d in
        if n > 0 then output t n else next t)
