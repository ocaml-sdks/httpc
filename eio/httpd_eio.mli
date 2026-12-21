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

    Pass [~tls] (from [Tls.Config.server]) to {!create} for https with
    ocaml-tls; list [["h2"; "http/1.1"]] in its [alpn_protocols] to speak
    both HTTP/2 and HTTP/1.1. When [tls] has no [~ticket_cache], {!create}
    attaches a default {!Httpd.Server.ticket_cache} so TLS 1.3 session
    resumption works out of the box. For OpenSSL, see
    {{:../../navette-eio-ssl/Httpd_eio_ssl/index.html}[Httpd_eio_ssl]}.

    {1 Switches and shutdown}

    Each connection runs in a fibre of the switch given to {!create}, with
    its socket owned by a sub-switch created by [Eio.Net.accept_fork] when
    using {!listen}. Calling {!drain} stops any {!listen} loop and lets
    active requests finish before closing; calling {!close} stops any
    {!listen} loop and closes every open connection at once. *)

(**/**)

(* The runner, for the OpenSSL driver and the tests: not for programs, and
   it may change in any version. *)

module Runner : sig
  type scope = {
    sw : Eio.Switch.t;  (** Owns the background tasks and the connections. *)
    clock : float Eio.Time.clock_ty Eio.Resource.t;
  }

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

(**/**)

type t
(** A server: a handler, its connections, and any active {!listen} loops.
    Not safe to use from several domains at once. *)

include Httpd.Server.S with type 'a io = 'a and type t := t

val create :
  ?tls:Tls.Config.server ->
  ?config:Httpd.Server.config ->
  ?on_error:(exn -> unit) ->
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  handler ->
  t
(** [create ~sw ~clock handler] makes a server that runs [handler] for each
    request, in [sw].

    - [tls] secures connections with ocaml-tls. When given, {!create} seeds
      ocaml-tls's random number generator ({!seed_rng}).
    - [config] defaults to {!Httpd.Server.default_config}.
    - [on_error], if given, is called when [handler], a response stream, or
      a connection fibre raises, or when {!listen} fails to accept a
      connection. *)

val serve : t -> _ Eio.Flow.two_way -> unit
(** Serves a single connection on an already-accepted flow until it closes,
    then shuts it down. Does not fail. *)

val listen : t -> _ Eio.Net.listening_socket -> unit
(** Accepts connections from a listening socket (such as one from
    [Eio.Net.listen]) and serves each in its own fibre of the server's
    switch, until {!drain} or {!close} is called or the listening socket
    closes. Does not close the listening socket. *)

val seed_rng : unit -> unit
(** Seeds the random number generator that ocaml-tls needs
    (Mirage_crypto_rng), from the system, unless it is seeded already.
    {!create} calls it when [~tls] is given. *)
