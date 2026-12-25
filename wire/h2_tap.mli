(** The frames of the peer's HTTP/2 bytes that h2 does not report. *)

type event =
  | Rst_stream of { stream : int; code : int32 }
  | Goaway of { last : int; code : int32; debug : string }
  | Max_concurrent_streams of int
  | End_stream of int
    (* the stream's last frame from the peer, once its last byte is in:
       for a block of headers, the last byte of its last CONTINUATION *)
  | Settings  (** a SETTINGS frame, not an acknowledgement *)
  | Ping  (** a PING frame, not an acknowledgement *)
  | Ping_ack  (** a PING frame with the ACK flag set *)
  | Control_frame
      (** a [PRIORITY] frame, an unknown frame type, a zero-length [DATA] frame
          without [END_STREAM], or a [CONTINUATION] frame without [END_HEADERS] *)
  | Header_block_too_large
      (** a block of headers (HEADERS or PUSH_PROMISE, and its CONTINUATION
          frames) larger than [max_block] bytes, seen before h2 reads it *)

type t

val create : ?preface:bool -> max_block:int -> unit -> t
(** With [preface], the bytes start with a client's preface, 24 bytes,
    which a server reads before the frames. *)

val feed : t -> string -> event list
(** The events of the frames in these bytes, the peer's next ones. Most
    events are emitted when a frame's payload ends, [Control_frame] for DATA
    that is only padding included; [Ping], the other [Control_frame]s,
    and [Header_block_too_large] are emitted as soon as the 9-byte frame
    header is read. *)

val feed_bigstring : ?off:int -> t -> Bigstringaf.t -> len:int -> event list
(** The same, for [len] bytes of a bigstring starting at [off] (0 by default). *)

val messages : t -> int
(** How many HEADERS and DATA frames have started so far. *)

val in_progress : t -> bool
(** Whether a frame header, frame payload, or [HEADERS]/[CONTINUATION] block
    has been started and not yet finished. *)
