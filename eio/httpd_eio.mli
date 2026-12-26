(** httpd with Eio.

    This program serves a greeting over HTTP/1.1 and HTTP/2:

    {[
      let () =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let server =
          Httpd_eio.create ~sw ~clock:(Eio.Stdenv.clock env) (fun req ->
              Httpd_eio.response 200 (String ("hello " ^ req.target)))
        in
        let socket =
          Eio.Net.listen ~sw ~backlog:128 ~reuse_addr:true
            (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, 8080))
        in
        Httpd_eio.listen server socket
    ]}

    {1 TLS}

    For https, give {!create} a TLS configuration, made with
    [Tls.Config.server]. If it has no
    [alpn_protocols], the server offers those of its [config]. Clients that come
    back can open a connection faster, by resuming their TLS 1.3 session. For
    this,
    {!create} adds a {!Httpd.Server.ticket_cache} if the configuration has none.
    For OpenSSL, see
    {{:../../navette-eio-ssl/Httpd_eio_ssl/index.html}[Httpd_eio_ssl]}.

    {1 Switches and shutdown}

    Each connection runs in a fiber of the switch given to {!create}. To stop
    the server, call {!drain}, which lets the requests in progress finish, or
    {!close}, which closes all the connections at once. Both make {!listen}
    return.

    If the switch is cancelled, so are the handlers, and the connections
    close. A handler under [Eio.Cancel.protect] goes on, and can still read its
    request, but its response may not be sent. *)

(**/**)

(* The runner, for the OpenSSL driver and the tests: not for programs, and
   it may change in any version. *)

module Runner : sig
  type scope

  val handler_scope :
    sw:Eio.Switch.t ->
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    Navette_eio_tasks.t ->
    scope
  (** Its tasks are cancelled with the switch. *)

  val connection_scope :
    clock:float Eio.Time.clock_ty Eio.Resource.t -> Navette_eio_tasks.t -> scope
  (** Its tasks go on until the switch's other fibers have ended. *)

  type socket

  val of_flow :
    clock:_ Eio.Time.clock ->
    ?tcp:_ Eio.Flow.two_way ->
    _ Eio.Flow.two_way ->
    socket
  (** Wraps an accepted flow as a runner socket, setting [TCP_NODELAY] when
      it is backed by a Unix file descriptor. When [tcp] is given, closing
      shuts down the flow and then [tcp]. *)

  include
    Httpd.Server.RUNNER
      with type 'a io = 'a
       and type scope := scope
       and type socket := socket
end

(** Serves connections so that a handler under [Eio.Cancel.protect] keeps its
    own when the server's switch is cancelled. *)
module Serving : sig
  type t = { sw : Eio.Switch.t; tasks : Navette_eio_tasks.t }

  val create : Eio.Switch.t -> t

  val counted : Httpd.Server.Context.t -> (unit -> 'a) -> 'a
  (** Runs a part of a handler, for a request with this context. *)

  val enter : Httpd.Server.Context.t -> unit -> unit
  (** Marks a handler part as running until the returned function is called. *)

  val socket_key : Eio_unix.Fd.t Httpd.Server.Context.key

  val run :
    t ->
    context:Httpd.Server.Context.t ->
    (Httpd.Server.Context.t -> unit) ->
    unit
end

(**/**)

type t
(** A server: a handler, and its connections.
    Not safe to use from several domains at once. *)

include Httpd.Server.S with type 'a io = 'a and type t := t

val create :
  ?tls:Tls.Config.server ->
  ?config:Httpd.Server.config ->
  ?on_error:(request option -> exn -> Printexc.raw_backtrace -> unit) ->
  ?on_refused:(Unix.sockaddr option -> Httpd.Server.refusal -> unit) ->
  ?refusal_page:
    (Httpd.Server.refused_request -> (string * string) list * string) ->
  ?current_config:(unit -> Httpd.Server.config) ->
  ?on_connection:(Unix.sockaddr option -> Httpd.Server.admission) ->
  ?on_response:(request -> Httpd.Server.sent -> unit) ->
  ?pool:Httpd.Server.Pool.t ->
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  handler ->
  t
(** [create ~sw ~clock handler] makes a server that runs [handler] for each
    request, in [sw].

    - [tls] secures connections with ocaml-tls. When given, {!create} seeds
      ocaml-tls's random number generator ({!seed_rng}).
    - [config] defaults to {!Httpd.Server.default_config}.
    - [on_error] is called when [handler], a response stream, or
      a connection fiber raises, or when {!listen} fails to accept a
      connection. It gets the request, if
      there is one, and a backtrace, which may be empty (see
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

val socket : request -> Eio_unix.Fd.t option
(** The socket that a request came through, for what this library does not give:
    the server's own address, the user at the other end of a Unix-domain
    socket, or a number for the logs. All the requests of a connection have the
    same one. With TLS, it carries the encrypted bytes. Do not read from it,
    write to it or close it: the server does. It is closed with the connection.

    It is [None] for a request made with {!val-request}, or if the flow given to
    {!serve} has no file descriptor. *)

val serve : ?peer:Unix.sockaddr -> t -> _ Eio.Flow.two_way -> unit
(** Serves a single connection on an already-accepted flow until it closes,
    then shuts it down. Does not fail.
    [peer] is the client's address, for the handler: {!listen} gives it. *)

val listen : t -> _ Eio.Net.listening_socket -> unit
(** Accepts connections from a listening socket (such as one from
    [Eio.Net.listen]) and serves each in its own fiber of the server's
    switch, until {!drain} or {!close} is called or the listening socket
    closes. Does not close the listening socket. *)

val seed_rng : unit -> unit
(** Seeds the random number generator that ocaml-tls needs
    (Mirage_crypto_rng), from the system, unless it is seeded already.
    {!create} calls it when [~tls] is given. *)
