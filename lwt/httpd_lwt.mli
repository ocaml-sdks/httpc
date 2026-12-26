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

    For https, give {!create} a TLS configuration, made with
    [Tls.Config.server]. If it has no
    [alpn_protocols], the server offers those of its [config]. Clients that come
    back can open a connection faster, by resuming their TLS 1.3 session. For
    this,
    {!create} adds a {!Httpd.Server.ticket_cache} if the configuration has none.
    For OpenSSL, see
    {{:../../navette-lwt-ssl/Httpd_lwt_ssl/index.html}[Httpd_lwt_ssl]}.

    {1 Shutdown}

    To stop the server, call {!drain}, which lets the requests in progress
    finish, or {!close}, which closes all the connections at once. Both make
    {!listen} return. *)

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

  val socket_key : Lwt_unix.file_descr Httpd.Server.Context.key

  include
    Httpd.Server.RUNNER
      with type 'a io = 'a Lwt.t
       and type scope := scope
       and type socket := socket
end

(**/**)

type t
(** A server: a handler, and its connections. *)

include Httpd.Server.S with type 'a io = 'a Lwt.t and type t := t

val create :
  ?tls:Tls.Config.server ->
  ?config:Httpd.Server.config ->
  ?on_error:(request option -> exn -> Printexc.raw_backtrace -> unit) ->
  ?on_refused:(Unix.sockaddr option -> Httpd.Server.refusal -> unit) ->
  ?refusal_page:
    (Httpd.Server.refused_request -> ((string * string) list * string) Lwt.t) ->
  ?current_config:(unit -> Httpd.Server.config) ->
  ?on_connection:(Unix.sockaddr option -> Httpd.Server.admission) ->
  ?on_response:(request -> Httpd.Server.sent -> unit) ->
  ?pool:Httpd.Server.Pool.t ->
  handler ->
  t
(** [create handler] makes a server that runs [handler] for each request.

    - [tls] secures connections with ocaml-tls. When given, {!create} seeds
      ocaml-tls's random number generator ({!seed_rng}).
    - [config] defaults to {!Httpd.Server.default_config}.
    - [on_error] is called when [handler] or a response stream
      raises, or when {!listen} fails to accept a connection. It gets the
      request, if there is one, and a backtrace, which may be empty (see
      {!Httpd.Server.Make.create}). By default, {!default_on_error} writes the
      exception to the standard error.
    - [on_refused] is called when the server turns away a request or a
      connection itself (see {!Httpd.Server.Make.create}). By default, it does
      nothing.
    - [refusal_page] makes the headers and the body of the server's responses to
      the requests that it refuses, instead of a short text (see
      {!Httpd.Server.Make.create}).
    - [current_config] gives the configuration for each new connection, for a
      program that reloads its settings (see {!Httpd.Server.Make.create}).
    - [on_connection] is called for each connection, before its TLS handshake.
      It can refuse it, give values to its requests, and learn when it closes
      (see {!Httpd.Server.Make.create}).
    - [on_response] is called for each request, when its response has gone, or
      when it was cut, for an access log for instance (see
      {!Httpd.Server.Make.create}).
    - [pool] is a limit on connections that several servers share
      ({!Httpd.Server.Pool}). By default, the server has its own,
      [config.max_connections].

    It also makes the program ignore [SIGPIPE] ({!ignore_sigpipe}). *)

val socket : request -> Lwt_unix.file_descr option
(** The socket that a request came through, for what this library does not give:
    the server's own address, the user at the other end of a Unix-domain
    socket, or a number for the logs. All the requests of a connection have the
    same one. With TLS, it carries the encrypted bytes. Do not read from it,
    write to it or close it: the server does. It is closed with the connection.

    It is [None] for a request made with {!val-request}. *)

val serve : ?peer:Unix.sockaddr -> t -> Lwt_unix.file_descr -> unit Lwt.t
(** Serves a single connection on an already-accepted socket until it
    closes, then closes the file descriptor. Does not fail.
    [peer] is the client's address, for the handler: {!listen} gives it. *)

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
