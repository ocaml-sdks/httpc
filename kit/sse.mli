(** Server-Sent Events ([text/event-stream]), read piece by piece or written
    (WHATWG HTML Living Standard, section 9.2). *)

type event = {
  event_type : string option;
      (** The [event:] field value, or [None] when omitted (the spec default
          event type is ["message"]). *)
  data : string;  (** The event's [data:] lines joined with ['\n']. *)
  id : string option;
      (** The last non-NUL [id:] value seen up to and including this event. *)
  retry : int option;
      (** The [retry:] reconnection time in milliseconds (ASCII digits only),
          if present on this event. *)
}

val default_max_event_size : int
(** The largest event accepted by default: 16 MiB ([16 * 1024 * 1024]). *)

val encode : ?event_type:string -> ?id:string -> ?retry:int -> string -> string
(** [encode data] is an event, ready to send. [data] may have several lines.
    Raises [Invalid_argument] if [event_type] or [id] contains a line break, if
    [id] contains a NUL byte, or if [retry] is negative. *)

(** A parser that takes the stream piece by piece. *)
module Parser : sig
  type t

  val create : ?max_event_size:int -> unit -> t
  (** [create ()] is a new parser. [max_event_size] limits the bytes that it
      keeps for an event that is not complete yet ({!default_max_event_size} by
      default). Raises [Invalid_argument] if [max_event_size < 0]. *)

  val feed : t -> string -> (event list, [ `Too_large of int ]) result
  (** [feed p chunk] gives the parser the next piece of the stream, which may be
      cut anywhere, and returns the events that it completes, in order. The
      result is [Error (`Too_large max_event_size)] if an event is too large. If
      [chunk] also completes events before that one, they are returned first,
      and the next call to {!feed} or {!finish} returns the error. *)

  val finish : t -> (event option, [ `Too_large of int ]) result
  (** [finish p] says that the stream has ended. An event ends with a blank
      line. If the last one has data but no blank line after it, the result is
      [Ok (Some ev)]. It may be cut short: the specification says to ignore it,
      and the caller decides. Otherwise, the result is [Ok None]. *)

  val pending : t -> int
  (** The number of bytes that the parser keeps for the event that is not
      complete yet. It lets a caller apply a limit of its own, with a
      [max_event_size] of [max_int]. *)

  val last_event_id : t -> string option
  (** The last valid [id:] of the stream. A client that reconnects sends it in
      the [Last-Event-ID] header. *)

  val retry : t -> int option
  (** The last valid [retry:] reconnection time in milliseconds seen on the
      stream, including standalone [retry:] directives without [data:]. *)
end
