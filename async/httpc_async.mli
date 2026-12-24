(** httpc with Async.

    This program fetches a page and prints it:

    {[
      open Async

      let main () =
        let client = Httpc_async.create () in
        Httpc_async.request client `GET "https://example.com/" >>| function
        | Ok { status = 200; body; _ } -> print_string body
        | Ok { status; _ } -> eprintf "HTTP status %d\n" status
        | Error e -> prerr_endline (Httpc_async.error_to_string e)

      let () =
        Command.async ~summary:"Fetch a page" (Command.Param.return main)
        |> Command_unix.run
    ]}

    {!val-request} returns the whole response. The result is [Error] if the
    request fails, or if the body does not arrive in full. To read a body
    piece by piece, use {!with_response}.

    A body is sent as with the other drivers: see the examples of
    {{:../../navette-eio/Httpc_eio/index.html}[Httpc_eio]} and
    {{:../../navette-lwt/Httpc_lwt/index.html}[Httpc_lwt]}.

    {1 Cancellation}

    Async cannot cancel a deferred. To stop a request, or the reading of a
    body, run it under {!with_interrupt}.

    Async's scheduler ignores [SIGPIPE] once it runs, so a write to a
    connection that the server closed fails instead of killing the
    program. *)

(**/**)

(* The runner, for the OpenSSL drivers and the tests: not for programs, and
   it may change in any version. *)

type flow = {
  read : Bigstringaf.t -> off:int -> len:int -> int Async_kernel.Deferred.t;
      (** 0 at the end. *)
  write : string -> unit Async_kernel.Deferred.t;  (** All of it. *)
  write_bigstring :
    Bigstringaf.t -> off:int -> len:int -> unit Async_kernel.Deferred.t;
      (** All of [len] bytes from [off]. *)
  finish : unit -> unit Async_kernel.Deferred.t;
      (** Ends the output, before the socket's own is shut down: sends all of
          TLS's close_notify. *)
  shutdown : unit -> unit;  (** Starts closing, such as TLS's close_notify. *)
}
(** A secured connection, as a TLS of the runner's own gives it. *)

(** A TLS for the runner: what [Runner_tls] uses ({!Httpc.Client.type-tls}). *)
module type TLS = sig
  type config
  (** What the TLS needs from each client, such as a context. *)

  val connect :
    config ->
    host:string ->
    port:int ->
    alpn:string list ->
    Async_unix.Fd.t ->
    (flow * string option) Async_kernel.Deferred.t
  (** [connect config ~host ~port ~alpn fd] secures a socket connected to
      [host] and [port], or to a proxy's tunnel to them, checking the server's certificate against [host],
      and offering [alpn]. It returns the secured flow, and the protocol
      ALPN chose. It raises [Failure] with a message, or the TLS library's
      exception. *)
end

module Make_runner (T : TLS) : sig
  type scope = { tls : T.config }

  include
    Httpc.Client.RUNNER
      with type 'a io = 'a Async_kernel.Deferred.t
       and type scope := scope
end

module No_tls : TLS with type config = unit

module Runner : module type of Make_runner (No_tls)
(** Without a TLS of its own: [Runner_tls] fails. *)

(**/**)

type t
(** A client: a pool of connections and its configuration, shared by any
    number of requests. *)

val create :
  ?tls:Httpc.Client.tls ->
  ?certificate:Httpc.Client.certificate ->
  ?config:Httpc.Client.config ->
  ?on_error:(exn -> unit) ->
  ?on_event:(Httpc.Client.event -> unit) ->
  unit ->
  t
(** [create ()] makes a client.

    - [tls] secures https connections. By default, ocaml-tls checks the
      servers' certificates against the system's CA certificates
      ([Ocaml_tls_deferred]), which it reads at the first https
      connection: a client that only uses http needs none. If it cannot
      read them, the https requests fail with [`Connect]. Besides the
      system's store, or the file in [SSL_CERT_FILE], it trusts the
      certificates in the directories of [SSL_CERT_DIR], as OpenSSL does.
    - [certificate] is the client certificate, for the servers that ask for
      one.
    - [config] defaults to {!Httpc.Client.default_config}.
    - [on_error] is called when the [release] function of a request's
      stream, or [on_event], raises an exception. By default, these exceptions
      are ignored.
    - [on_event] is called at each {!Httpc.Client.type-event} of a connection.
      It must return at once, and must not use the client, but for
      [connection_list], [connections] and [stats]. *)

include
  Httpc.Client.S with type 'a io = 'a Async_kernel.Deferred.t and type t := t

val with_interrupt :
  interrupt:unit Async_kernel.Deferred.t ->
  (unit -> 'a Async_kernel.Deferred.t) ->
  [ `Ok of 'a | `Interrupted ] Async_kernel.Deferred.t
(** [with_interrupt ~interrupt f] runs [f ()], and stops its waits on
    httpc once [interrupt] is determined. These are the waits of
    {!with_response}, {!send}, {!upgrade}, {!Body.next}, {!Body.next_slice},
    {!Body.to_string}, {!Upgraded.read}, {!Upgraded.read_slice} and
    {!Upgraded.write}, made by [f] or by the
    continuations that it binds. A stopped wait ends as a cancelled
    promise does with Lwt:

    - a request waiting for a connection leaves the queue;
    - a request in progress ends, which closes an HTTP/1.1 connection, or
      resets the request's stream on an HTTP/2 connection;
    - a body being read is aborted.

    The result is then [`Interrupted].

    The result is [`Ok v] when [f ()] returns [v] first, even after
    [interrupt] is determined:

    - A wait that already had its result when [interrupt] was determined
      is not stopped, and its continuation goes on.
    - A wait that starts after [interrupt] is determined stops at once,
      unless its result is already there.
    - [f]'s other deferreds are not stopped. While [f] waits on one of
      them, the result waits until [f] comes back to a wait on httpc, or
      returns.

    Once the result is determined, [interrupt] has no effect.

    Calls may nest. A wait stops when any of the interrupts around it is
    determined, and each [with_interrupt] between the wait and the one
    whose interrupt stopped it returns [`Interrupted]. *)

val seed_rng : unit -> unit
(** Seeds the random number generator that ocaml-tls needs
    (Mirage_crypto_rng), from the system, unless it is seeded already.
    {!create} calls it. *)
