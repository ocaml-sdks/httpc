(** httpc with Async: {!Httpc.Client.S} over Async's file descriptors and
    timers.
    {[
      let main () =
        let client = Httpc_async.create () in
        Deferred.bind
          (Httpc_async.with_response client
             { meth = `GET; url = "https://example.com/"; headers = [];
               body = Empty }
             (fun resp -> Httpc_async.Body.to_string resp.body))
          ~f:(function
            | Ok (Ok body) ->
                print_string body;
                Deferred.return ()
            | Ok (Error e) | Error e ->
                prerr_endline (Httpc.Client.error_to_string e);
                Deferred.return ())
    ]}

    Async cannot cancel a deferred: a request, or the reading of a body,
    is stopped with {!with_interrupt}.

    Async's scheduler handles [SIGPIPE] once it runs, so a write to a
    connection that the server closed fails instead of killing the
    program. *)

type flow = {
  read : Bigstringaf.t -> off:int -> len:int -> int Async_kernel.Deferred.t;
      (** 0 at the end. *)
  write : string -> unit Async_kernel.Deferred.t;  (** All of it. *)
  shutdown : unit -> unit;  (** Starts closing, such as TLS's close_notify. *)
}
(** A secured connection, as a TLS of the runner's own gives it. *)

(**/**)

(* The runner, for the OpenSSL drivers and the tests: not for programs, and
   it may change in any version. *)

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

include
  Httpc.Client.S
    with type 'a io = 'a Async_kernel.Deferred.t
     and type scope = Runner.scope

val with_interrupt :
  interrupt:unit Async_kernel.Deferred.t ->
  (unit -> 'a Async_kernel.Deferred.t) ->
  [ `Ok of 'a | `Interrupted ] Async_kernel.Deferred.t
(** [with_interrupt ~interrupt f] runs [f ()], whose waits on httpc stop
    once [interrupt] is determined: those of {!send}, {!Body.next},
    {!Body.next_slice} and {!Body.to_string}, called from [f] or from the
    continuations that [f] binds. A stopped wait ends as a cancelled
    promise does with Lwt: a request waiting for a connection gives back
    its place in the queue; a request in progress ends, which closes an
    HTTP/1.1 connection and resets an HTTP/2 stream; a body being read is
    aborted. The result is then [`Interrupted].

    The result is [`Ok v] when [f ()] gives [v] first, even after
    [interrupt]: a wait that had its result when [interrupt] came is not
    stopped, and its continuation goes on. A wait that starts after
    [interrupt] stops at once, unless its result is there already. [f]'s
    own deferreds are not stopped: with them, the result waits until [f]
    comes back to a wait on httpc, or ends. Once the result is
    determined, [interrupt] has no effect.

    Calls may nest: a wait stops with any of the interrupts around it, and
    each [with_interrupt] from the wait's to the one whose interrupt
    stopped it gives [`Interrupted]. *)

val seed_rng : unit -> unit
(** Seeds Mirage_crypto_rng's generator, which ocaml-tls needs, from the
    system, unless it is seeded already. {!create} calls it. *)

val create :
  ?tls:Httpc.Client.tls ->
  ?certificate:Httpc.Client.certificate ->
  ?config:Httpc.Client.config ->
  unit ->
  t
(** A client. [tls] secures https connections: by default ocaml-tls, which checks
    server certificates against the system's CA certificates (raises
    [Failure] if they cannot be read). [certificate] is the client
    certificate shown to servers that ask for one
    ({!Httpc.Client.certificate}). [config] is
    {!Httpc.Client.default_config} by default. *)
