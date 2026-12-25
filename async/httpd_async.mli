(** httpd with Async.

    This program serves a greeting over HTTP/1.1 and HTTP/2:

    {[
      open Async

      let main () =
        let server =
          Httpd_async.create (fun req ->
              return
                (Httpd_async.response 200 (String ("hello " ^ req.target))))
        in
        let sock =
          Unix.Socket.create Unix.Socket.Type.tcp
          |> fun s ->
          Unix.Socket.bind_inet s
            (Unix.Socket.Address.Inet.create Unix.Inet_addr.localhost
               ~port:8080)
          |> Unix.Socket.listen ~backlog:128
        in
        Httpd_async.listen server sock

      let () =
        Command.async ~summary:"Serve greetings" (Command.Param.return main)
        |> Command_unix.run
    ]}

    {1 TLS}

    For https, give {!create} a TLS configuration, made with
    [Tls.Config.server]. If it has no
    [alpn_protocols], the server offers those of its [config]. Clients that come
    back can open a connection faster, by resuming their TLS 1.3 session. For
    this,
    {!create} adds a {!Httpd.Server.ticket_cache} if the configuration has none.

    {1 Shutdown}

    To stop the server, call {!drain}, which lets the requests in progress
    finish, or {!close}, which closes all the connections at once. Both make
    {!listen} return. Async's scheduler ignores [SIGPIPE] once it runs. *)

(**/**)

(* The runner, for the tests: not for programs, and it may change in any
   version. *)

module Runner : sig
  type scope = unit
  type socket

  val of_fd : Async_unix.Fd.t -> socket
  (** Wraps an accepted file descriptor as a runner socket, setting
      [TCP_NODELAY]. *)

  include
    Httpd.Server.RUNNER
      with type 'a io = 'a Async_kernel.Deferred.t
       and type scope := scope
       and type socket := socket
end

(**/**)

type t
(** A server: a handler, and its connections. *)

include
  Httpd.Server.S with type 'a io = 'a Async_kernel.Deferred.t and type t := t

val create :
  ?tls:Tls.Config.server ->
  ?config:Httpd.Server.config ->
  ?on_error:(request option -> exn -> Printexc.raw_backtrace -> unit) ->
  ?on_refused:(Unix.sockaddr option -> Httpd.Server.refusal -> unit) ->
  ?refusal_page:
    (Httpd.Server.refused_request ->
    ((string * string) list * string) Async_kernel.Deferred.t) ->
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
      [config.max_connections]. *)

val socket : request -> Async_unix.Fd.t option
(** The socket that a request came through, for what this library does not give:
    the server's own address, the user at the other end of a Unix-domain
    socket, or a number for the logs. All the requests of a connection have the
    same one. With TLS, it carries the encrypted bytes. Do not read from it,
    write to it or close it: the server does. It is closed with the connection.

    It is [None] for a request made with {!val-request}. *)

val serve :
  ?peer:Unix.sockaddr -> t -> Async_unix.Fd.t -> unit Async_kernel.Deferred.t
(** Serves a single connection on an already-accepted file descriptor until
    it closes, then closes it. Does not fail.
    [peer] is the client's address, for the handler: {!listen} gives it. *)

val listen :
  t ->
  ([ `Passive ], _) Async_unix.Unix.Socket.t ->
  unit Async_kernel.Deferred.t
(** Accepts connections from a listening socket (from
    [Async_unix.Unix.Socket.listen]) and serves each asynchronously, until
    {!drain} or {!close} is called or the listening socket closes. Does not
    close the listening socket. *)

val seed_rng : unit -> unit
(** Seeds the random number generator that ocaml-tls needs
    (Mirage_crypto_rng), from the system, unless it is seeded already.
    {!create} calls it when [~tls] is given. *)
