(** Incremental Server-Sent Events ([text/event-stream]) parser and formatter
    (WHATWG HTML Living Standard, section 9.2).

    Pure OCaml standard library; works on OCaml 4.14+, [js_of_ocaml], and
    [wasm_of_ocaml]. *)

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
(** Default maximum buffered event/line size: 16 MiB ([16 * 1024 * 1024]). *)

val encode : ?event_type:string -> ?id:string -> ?retry:int -> string -> string
(** [encode ?event_type ?id ?retry data] formats a single SSE event terminated
    by a blank line (["\n\n"]), splitting multiline [data] on ['\n'] (and
    ["\r\n"] / ['\r']) into separate [data:] lines. Raises [Invalid_argument]
    if [event_type] contains CR/LF, [id] contains CR/LF/NUL, or [retry < 0]. *)

(** Incremental SSE stream parser. *)
module Parser : sig
  type t

  val create : ?max_event_size:int -> unit -> t
  (** [create ?max_event_size ()] creates a new parser. [max_event_size] bounds
      the total bytes buffered for the current line and pending event data
      (default {!default_max_event_size}). Raises [Invalid_argument] if
      [max_event_size < 0]. *)

  val feed : t -> string -> (event list, [ `Too_large of int ]) result
  (** [feed p chunk] feeds the next piece of the stream (which may split lines,
      ["\r\n"] sequences, or the leading UTF-8 BOM across chunks) and returns
      all events completed by blank lines in order. Returns [Error (`Too_large
      max_event_size)] if buffered data exceeds [max_event_size]. If [chunk]
      completed events before that, they are returned first, and the next call
      to {!feed} or {!finish} returns the error. *)

  val finish : t -> (event option, [ `Too_large of int ]) result
  (** [finish p] flushes any final line without a trailing newline at EOF.
      Per the WHATWG specification, an event not terminated by a blank line is
      not normally dispatched, so [finish] returns [Ok (Some ev)] if pending
      [data:] lines were buffered (allowing callers to either accept or reject
      truncated streams) and [Ok None] otherwise. *)

  val pending : t -> int
  (** [pending p] is the bytes that [p] holds of the event in progress: its
      data, and the line not yet ended. For a caller that bounds them
      itself, with a [max_event_size] of [max_int]. *)

  val last_event_id : t -> string option
  (** The most recent valid [id:] value observed on the stream (for sending as
      [Last-Event-ID] on reconnect). *)
end
