(* The frames of the server's HTTP/2 bytes that h2 does not report. *)

type event =
  | Rst_stream of { stream : int; code : int }
  | Goaway of { last : int; code : int; debug : string }
  | Max_concurrent_streams of int
  | End_stream of int
    (* the stream's last frame from the server, once its last byte is in:
       for a block of headers, the last byte of its last CONTINUATION *)
  | Settings  (** a SETTINGS frame, not an acknowledgement *)
  | Ping  (** a PING frame, not an acknowledgement *)
  | Header_block_too_large
      (** a block of headers (HEADERS or PUSH_PROMISE, and its CONTINUATION
          frames) larger than [max_block] bytes, seen before h2 reads it *)

type t

val create : max_block:int -> unit -> t
val feed : t -> string -> event list
(* The events of the frames that end in these bytes, the server's next
   ones. *)

val feed_bigstring : t -> Bigstringaf.t -> len:int -> event list
(* The same, for the first [len] bytes of a bigstring. *)
