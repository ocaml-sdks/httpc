(* The frames of the server's HTTP/2 bytes that h2 does not report. *)

type event =
  | Rst_stream of { stream : int; code : int }
  | Goaway of { last : int; code : int; debug : string }
  | Max_concurrent_streams of int
  | End_stream of int
    (* the stream's last frame from the server, seen at its header *)
  | Settings  (** a SETTINGS frame, not an acknowledgement *)

type t

val create : unit -> t
val feed : t -> string -> event list
(* The events of the frames that end in these bytes, the server's next
   ones. *)
