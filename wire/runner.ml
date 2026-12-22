(** What a driver gives httpc and httpd: its promises, its tasks, its
    timers and its sockets. httpc's runner, [Httpc.Client.RUNNER], adds a
    way to connect; httpd's takes sockets already connected. *)

module type S = sig
  type 'a io

  val return : 'a -> 'a io
  val bind : 'a io -> ('a -> 'b io) -> 'b io
  val fail : exn -> 'a io

  val catch : (unit -> 'a io) -> (exn -> 'a io) -> 'a io
  (** Runs [f ()], calling the handler on failure. Lets the runner's own
      cancellation through without calling the handler. *)

  val catch_all : (unit -> 'a io) -> (exn -> 'a io) -> 'a io
  (** As {!val-catch}, for a caller's function run in a background task,
      which nobody cancels: a cancellation that comes out of [f ()] is then
      that of something the function waited for, and goes to the handler as
      any failure does. It would end the program or the scope otherwise,
      since a task given to {!val-spawn} must not fail. If the task itself
      is cancelled, because its scope ends, the cancellation goes
      through. *)

  val protect : (unit -> 'a io) -> finally:(unit -> unit) -> 'a io
  (** Runs [f ()], and calls [finally ()] once whether [f ()] returns,
      fails, or is cancelled (or interrupted). *)

  val wait : (('a -> unit) -> unit -> unit) -> 'a io
  (** [wait register] waits for a value. [register k] arranges for [k v]
      to be called once, from the driver's own thread of control, and
      returns a function that undoes that. If the wait is cancelled before
      [k] is called, that function is called. Once [k] has been called,
      [wait] must return [v], even if it was cancelled meanwhile: [v] may
      be a place on a connection, which would otherwise be lost. *)

  val now : unit -> float
  (** Seconds, for timeouts, from a monotonic clock: only differences
      count, and setting the system's clock must not change them. The time
      a machine spends suspended must count too: a connection left idle
      across a suspension is then old, and a request that may not be sent
      twice does not go on it, which the server has likely closed.
      [Mtime_clock.elapsed], from mtime 2.0.0 on, is such a clock on Linux
      ([CLOCK_BOOTTIME]) and macOS ([mach_continuous_time]);
      [CLOCK_MONOTONIC], on Linux, stops during a suspension. *)

  val yield : unit -> unit io
  (** Lets the other tasks that are ready run before this one goes on. A
      connection calls it after handing a caller a piece of a body that is
      still in the read buffer. The caller then takes it before the
      connection reads more, and the next piece can be handed over in place
      too, instead of being copied. *)

  type scope
  (** What owns the background tasks and the sockets: an Eio switch, or
      nothing for Lwt and Async. *)

  val spawn : scope -> (unit -> unit io) -> unit
  (** Runs a task in the background. It must not fail. *)

  val timer : scope -> float -> (unit -> unit) -> unit -> unit
  (** [timer s d f] calls [f] in [d] seconds. The result cancels it. *)

  val with_timeout :
    scope -> float -> (unit -> 'a io) -> [ `Ok of 'a | `Timeout ] io
  (** [with_timeout s d f] runs [f ()] for at most [d] seconds, a finite and
      positive number, then cancels it and returns [`Timeout]. With Async,
      which cannot cancel, it stops the {!val-wait}s of [f ()]. *)

  type socket

  val read : socket -> Bigstringaf.t -> off:int -> len:int -> int io
  (** Reads at most [len] bytes, and returns [0] at the end of the input.
      It fails with [Failure] and a message. *)

  val write : socket -> string list -> unit io

  val write_iovecs :
    socket -> Bigstringaf.t Navette_httpun.IOVec.t list -> unit io
  (** Writes bigstring slices directly without copying them to strings first. *)

  val write_last : socket -> string list -> unit io
  (** Writes the last bytes of a connection that is closing, a few dozen:
      TLS's closing message, after HTTP/2's GOAWAY frame, if any. A driver
      that cancels its background tasks when their scope ends, as Eio
      does, lets this write finish, within a short time, so that the peer
      sees the connection end properly. Other drivers write as
      {!val-write} does. *)

  val shutdown_write : socket -> unit io
  (** Ends the output, once what was written has gone, and leaves the input
      open: the peer reads the end, and its last bytes can still be read,
      so that closing the socket does not reset the connection before the
      peer has read what was sent. With the driver's own TLS, sends its
      closing message first. It does not fail. {!val-close} comes later. *)

  val close : socket -> unit
end
