(* The frame headers of the peer's HTTP/2 bytes: the ends of the peer's
   side of its streams (END_STREAM, once the frame is in), the peer's
   SETTINGS (a client's connection is ready once the first one is in), its
   SETTINGS_MAX_CONCURRENT_STREAMS (h2's client does not limit its streams
   by it), a RST_STREAM (h2 closes a stream reset without telling its
   reader), a GOAWAY. Only these frames' payloads are kept. From gcloud's
   gRPC client (grpc/connection.ml). *)

type event =
  | Rst_stream of { stream : int; code : int32 }
  | Goaway of { last : int; code : int32; debug : string }
  | Max_concurrent_streams of int
  | End_stream of int
    (* the stream's last frame from the peer, once its last byte is in:
       for a block of headers, the last byte of its last CONTINUATION *)
  | Settings (* a SETTINGS frame, not an acknowledgement *)
  | Ping (* a PING frame, not an acknowledgement *)
  | Ping_ack (* a PING frame with ACK set *)
  | Control_frame
    (* a PRIORITY frame, an unknown frame type, non-END_STREAM DATA that is
       empty or only padding, or non-END_HEADERS CONTINUATION *)
  | Header_block_too_large
(* a block of headers larger than the limit given to [create] *)

let max_keep = 16384

type t = {
  max_block : int;
  mutable block : int; (* bytes of the block of headers so far, or -1 *)
  head : Bytes.t; (* the frame header being read *)
  mutable hfill : int;
  mutable preface : int; (* client preface bytes still to skip, 24 down to 0 *)
  mutable skip : int; (* payload bytes still to skip *)
  mutable keep : Buffer.t option; (* the payload being kept *)
  mutable typ : int;
  mutable flags : int;
  mutable stream : int;
  mutable ending : int;
      (* the stream whose END_STREAM was seen, until its last byte, or -1 *)
  mutable ends_here : bool; (* that last byte is this frame's last *)
  mutable messages : int; (* the HEADERS and DATA frames *)
}

let create ?(preface = false) ~max_block () =
  {
    max_block;
    block = -1;
    head = Bytes.create 9;
    hfill = 0;
    preface = (if preface then 24 else 0);
    skip = 0;
    keep = None;
    typ = 0;
    flags = 0;
    stream = 0;
    ending = -1;
    ends_here = false;
    messages = 0;
  }

(* The end of a frame's payload. *)
let frame_done t events =
  if t.ends_here then (
    events := End_stream t.ending :: !events;
    t.ending <- -1;
    t.ends_here <- false)

let u32_to_int v =
  if Sys.int_size > 32 then
    let lo = Int32.to_int (Int32.logand v 0xFFFFl) in
    let hi = Int32.to_int (Int32.shift_right_logical v 16) in
    (hi lsl 16) lor lo
  else if Int32.compare v 0l < 0 || Int32.compare v (Int32.of_int max_int) > 0
  then max_int
  else Int32.to_int v

let u31 s off =
  u32_to_int (Int32.logand (String.get_int32_be s off) 0x7FFF_FFFFl)

let event t payload =
  match t.typ with
  | 3 when String.length payload >= 4 ->
      [ Rst_stream { stream = t.stream; code = String.get_int32_be payload 0 } ]
  | 7 when String.length payload >= 8 ->
      [
        Goaway
          {
            last = u31 payload 0;
            code = String.get_int32_be payload 4;
            debug = String.sub payload 8 (String.length payload - 8);
          };
      ]
  | 4 when t.flags land 1 = 0 ->
      let rec settings off acc =
        if off + 6 > String.length payload then List.rev acc
        else
          let id = String.get_uint16_be payload off in
          let v = u32_to_int (String.get_int32_be payload (off + 2)) in
          settings (off + 6)
            (if id = 3 then Max_concurrent_streams v :: acc else acc)
      in
      Settings :: settings 0 []
  | 0 when payload <> "" && Char.code payload.[0] >= String.length payload - 1
    ->
      (* The padding's length, then nothing else than the padding. *)
      [ Control_frame ]
  | _ -> []

(* The bytes come from [blit] and [add], which copy [k] of them from
   position [pos] into bytes or a buffer. *)
let feed_from t n ~blit ~add =
  let events = ref [] in
  let pos = ref 0 in
  while !pos < n do
    if t.preface > 0 then (
      let k = min t.preface (n - !pos) in
      t.preface <- t.preface - k;
      pos := !pos + k)
    else if t.skip > 0 then (
      let k = min t.skip (n - !pos) in
      (match t.keep with
      | Some b ->
          let room = max_keep - Buffer.length b in
          if room > 0 then add b !pos (min k room)
      | None -> ());
      t.skip <- t.skip - k;
      pos := !pos + k;
      if t.skip = 0 then (
        (match t.keep with
        | Some b ->
            t.keep <- None;
            events := List.rev_append (event t (Buffer.contents b)) !events
        | None -> ());
        frame_done t events))
    else
      let k = min (9 - t.hfill) (n - !pos) in
      blit !pos t.head t.hfill k;
      t.hfill <- t.hfill + k;
      pos := !pos + k;
      if t.hfill = 9 then (
        t.hfill <- 0;
        let len =
          (Bytes.get_uint8 t.head 0 lsl 16) lor Bytes.get_uint16_be t.head 1
        in
        t.typ <- Bytes.get_uint8 t.head 3;
        t.flags <- Bytes.get_uint8 t.head 4;
        t.stream <-
          u32_to_int (Int32.logand (Bytes.get_int32_be t.head 5) 0x7FFF_FFFFl);
        t.skip <- len;
        if t.typ = 0 || t.typ = 1 then t.messages <- t.messages + 1;
        (* DATA or HEADERS with END_STREAM: the stream ends at the end of
           this frame, or for a block of headers, at the end of the frame
           with END_HEADERS. Ignore interleaved frames of other streams while
           a header block is open. *)
        if t.block < 0 && (t.typ = 0 || t.typ = 1) && t.flags land 1 <> 0 then
          t.ending <- t.stream;
        t.ends_here <-
          t.ending >= 0 && t.stream = t.ending
          && ((t.block < 0 && (t.typ = 0 || (t.typ = 1 && t.flags land 4 <> 0)))
             || (t.block >= 0 && t.typ = 9 && t.flags land 4 <> 0));
        (* Blocks of headers: HEADERS or PUSH_PROMISE, then CONTINUATION
           frames until END_HEADERS. *)
        if t.typ = 1 || t.typ = 5 then t.block <- len
        else if t.typ = 9 && t.block >= 0 then t.block <- t.block + len;
        if (t.typ = 1 || t.typ = 5 || t.typ = 9) && t.block >= 0 then
          if t.block > t.max_block then (
            events := Header_block_too_large :: !events;
            t.block <- -1)
          else if t.flags land 4 <> 0 then t.block <- -1;
        if t.typ = 6 then
          events := (if t.flags land 1 = 0 then Ping else Ping_ack) :: !events;
        if
          t.typ = 2 || t.typ > 9
          || (t.typ = 0 && len = 0 && t.flags land 1 = 0)
          || (t.typ = 9 && t.flags land 4 = 0)
        then events := Control_frame :: !events;
        if
          (t.typ = 3 && len = 4)
          || (t.typ = 7 && t.stream = 0 && len >= 8)
          || t.typ = 4
             && t.flags land 1 = 0
             && t.stream = 0 && len > 0
             && len mod 6 = 0
        then
          (* Bounded to [max_keep] bytes so an oversized frame cannot force
             unbounded allocation before h2 handles it. *)
          t.keep <- Some (Buffer.create (min len max_keep))
        else if
          t.typ = 0 && t.flags land 0x9 = 0x8 && len > 0 && len <= 256
          (* DATA with padding, which may be all there is; END_STREAM no. *)
        then t.keep <- Some (Buffer.create len);
        if len = 0 then (
          events := List.rev_append (event t "") !events;
          frame_done t events))
  done;
  List.rev !events

let feed t s =
  feed_from t (String.length s)
    ~blit:(fun pos b off k -> Bytes.blit_string s pos b off k)
    ~add:(fun b pos k -> Buffer.add_substring b s pos k)

let feed_bigstring ?(off = 0) t buf ~len =
  feed_from t len
    ~blit:(fun pos b dst_off k ->
      Bigstringaf.blit_to_bytes buf ~src_off:(off + pos) b ~dst_off ~len:k)
    ~add:(fun b pos k ->
      Buffer.add_string b (Bigstringaf.substring buf ~off:(off + pos) ~len:k))

let messages t = t.messages

let in_progress t =
  t.block >= 0 || t.hfill > 0 || t.skip > 0 || (t.preface > 0 && t.preface < 24)
