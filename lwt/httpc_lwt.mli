(** httpc with Lwt.

    This program fetches a page and prints it:

    {[
      open Lwt.Syntax

      let main () =
        let client = Httpc_lwt.create () in
        let* result = Httpc_lwt.request client `GET "https://example.com/" in
        match result with
        | Ok { status = 200; body; _ } -> Lwt_io.print body
        | Ok { status; _ } -> Lwt_io.eprintlf "HTTP status %d" status
        | Error e -> Lwt_io.eprintl (Httpc_lwt.error_to_string e)

      let () = Lwt_main.run (main ())
    ]}

    {!val-request} returns the whole response. The result is [Error] if the
    request fails, or if the body does not arrive in full. To read a body
    piece by piece, use {!with_response}.

    {1 Sending a body}

    A body given as a string:

    {[
      let post client json =
        Httpc_lwt.request client `POST "https://example.com/items"
          ~headers:[ ("Content-Type", "application/json") ]
          ~body:(String json)
    ]}

    A large body can be sent as it is read, here from a file. With its
    length, it goes with a [Content-Length]; without one, it is sent in
    chunks.

    {[
      let upload client path =
        Lwt_io.with_file ~mode:Input path @@ fun file ->
        let* length = Lwt_io.length file in
        let next () =
          let+ chunk = Lwt_io.read ~count:65536 file in
          if chunk = "" then None else Some chunk
        in
        Httpc_lwt.request client `PUT "https://example.com/files/data"
          ~body:(Httpc_lwt.stream ~length next)
    ]}

    If what the stream reads from must be closed when the client is done
    with it, give a [release] function to {!val-stream}.

    {1 Cancellation}

    To cancel a request, cancel its promise with [Lwt.cancel]. *)

(**/**)

(* The runner, for the OpenSSL drivers and the tests: not for programs, and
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
    Lwt_unix.file_descr ->
    (flow * string option) Lwt.t
  (** [connect config ~host ~port ~alpn fd] secures a socket connected to
      [host] and [port], or to a proxy's tunnel to them, checking the
      server's certificate against [host], and offering [alpn]. It returns
      the secured flow, and the protocol ALPN chose. It fails with
      [Failure] and a message, or the TLS library's exception. *)
end

module Make_runner (T : TLS) : sig
  type scope = { tls : T.config }

  include Httpc.Client.RUNNER with type 'a io = 'a Lwt.t and type scope := scope
end

module No_tls : TLS with type config = unit

module Runner : module type of Make_runner (No_tls)
(** Without a TLS of its own: [Runner_tls] fails. *)

(**/**)

type t
(** A client: a pool of connections and its configuration, shared by any
    number of requests. A client is not safe to use from several domains
    at once: make one in each domain. *)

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
      [connection_list], [connections] and [stats].

    It also makes the program ignore [SIGPIPE] ({!ignore_sigpipe}). *)

include Httpc.Client.S with type 'a io = 'a Lwt.t and type t := t

val ignore_sigpipe : unit -> unit
(** Ignores the signal [SIGPIPE], except on Windows, so that a write to a
    connection that the server closed fails instead of killing the
    program. {!create} calls it. *)

val seed_rng : unit -> unit
(** Seeds the random number generator that ocaml-tls needs
    (Mirage_crypto_rng), from the system, unless it is seeded already.
    {!create} calls it. *)
