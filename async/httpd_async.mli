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

    Pass [~tls] (from [Tls.Config.server]) to {!create} for https with
    ocaml-tls; list [["h2"; "http/1.1"]] in its [alpn_protocols] to speak
    both HTTP/2 and HTTP/1.1. When [tls] has no [~ticket_cache], {!create}
    attaches a default {!Httpd.Server.ticket_cache} so TLS 1.3 session
    resumption works out of the box.

    {1 Shutdown}

    Calling {!drain} stops any {!listen} loop and lets active requests
    finish before closing; calling {!close} stops any {!listen} loop and
    closes every open connection at once. Async's scheduler ignores
    [SIGPIPE] once it runs. *)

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
(** A server: a handler, its connections, and any active {!listen} loops. *)

include
  Httpd.Server.S with type 'a io = 'a Async_kernel.Deferred.t and type t := t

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
      raises, or when {!listen} fails to accept a connection. *)

val serve : t -> Async_unix.Fd.t -> unit Async_kernel.Deferred.t
(** Serves a single connection on an already-accepted file descriptor until
    it closes, then closes it. Does not fail. *)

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
