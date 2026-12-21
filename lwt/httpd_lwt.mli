(** httpd with Lwt.

    This program serves a greeting over HTTP/1.1 and HTTP/2:

    {[
      open Lwt.Syntax

      let main () =
        let server =
          Httpd_lwt.create (fun req ->
              Lwt.return
                (Httpd_lwt.response 200 (String ("hello " ^ req.target))))
        in
        let sock =
          Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0
        in
        Lwt_unix.setsockopt sock Unix.SO_REUSEADDR true;
        let* () =
          Lwt_unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 8080))
        in
        Lwt_unix.listen sock 128;
        Httpd_lwt.listen server sock

      let () = Lwt_main.run (main ())
    ]}

    {1 TLS}

    Pass [~tls] (from [Tls.Config.server]) to {!create} for https with
    ocaml-tls; list [["h2"; "http/1.1"]] in its [alpn_protocols] to speak
    both HTTP/2 and HTTP/1.1. When [tls] has no [~ticket_cache], {!create}
    attaches a default {!Httpd.Server.ticket_cache} so TLS 1.3 session
    resumption works out of the box. For OpenSSL, see
    {{:../../navette-lwt-ssl/Httpd_lwt_ssl/index.html}[Httpd_lwt_ssl]}.

    {1 Shutdown}

    Calling {!drain} stops any {!listen} loop and lets active requests
    finish before closing; calling {!close} stops any {!listen} loop and
    closes every open connection at once. *)

(**/**)

(* The runner, for the OpenSSL driver and the tests: not for programs, and
   it may change in any version. *)

type flow = {
  read : Bigstringaf.t -> off:int -> len:int -> int Lwt.t;  (** 0 at the end. *)
  write : string -> unit Lwt.t;  (** All of it. *)
  write_bigstring : Bigstringaf.t -> off:int -> len:int -> unit Lwt.t;
      (** All of it. *)
  finish : unit -> unit Lwt.t;
      (** Ends the output, before the socket's own is shut down: sends all of
          TLS's close_notify. *)
  shutdown : unit -> unit;  (** Starts closing, such as TLS's close_notify. *)
}
(** A secured connection, as an external TLS layer gives it. *)

module Runner : sig
  type scope = unit
  type socket

  val of_fd : ?flow:flow -> Lwt_unix.file_descr -> socket
  (** Wraps an accepted file descriptor as a runner socket, setting
      [TCP_NODELAY]. Uses [flow] for I/O when given, or raw reads/writes on
      the file descriptor otherwise. *)

  include
    Httpd.Server.RUNNER
      with type 'a io = 'a Lwt.t
       and type scope := scope
       and type socket := socket
end

(**/**)

type t
(** A server: a handler, its connections, and any active {!listen} loops. *)

include Httpd.Server.S with type 'a io = 'a Lwt.t and type t := t

val create :
  ?tls:Tls.Config.server ->
  ?config:Httpd.Server.config ->
  ?on_error:(exn -> unit) ->
  handler ->
  t
(** [create handler] makes a server that runs [handler] for each request.

    - [tls] secures connections with ocaml-tls. When given, {!create} seeds
      ocaml-tls's random number generator ({!seed_rng}).
    - [config] defaults to {!Httpd.Server.default_config}.
    - [on_error], if given, is called when [handler] or a response stream
      raises, or when {!listen} fails to accept a connection.

    It also makes the program ignore [SIGPIPE] ({!ignore_sigpipe}). *)

val serve : t -> Lwt_unix.file_descr -> unit Lwt.t
(** Serves a single connection on an already-accepted socket until it
    closes, then closes the file descriptor. Does not fail. *)

val listen : t -> Lwt_unix.file_descr -> unit Lwt.t
(** Accepts connections from a listening socket (already bound and
    listening) and serves each asynchronously, until {!drain} or {!close} is
    called, the promise is cancelled, or the listening socket closes. Does
    not close the listening socket. *)

val ignore_sigpipe : unit -> unit
(** Ignores the signal [SIGPIPE], except on Windows, so that a write to a
    connection that the client closed fails instead of killing the program.
    {!create} calls it. *)

val seed_rng : unit -> unit
(** Seeds the random number generator that ocaml-tls needs
    (Mirage_crypto_rng), from the system, unless it is seeded already.
    {!create} calls it when [~tls] is given. *)
