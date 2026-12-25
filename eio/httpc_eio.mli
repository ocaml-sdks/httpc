(** httpc with Eio.

    This program fetches a page and prints it:

    {[
      let () =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let client =
          Httpc_eio.create ~sw ~net:(Eio.Stdenv.net env)
            ~clock:(Eio.Stdenv.clock env) ()
        in
        match Httpc_eio.request client `GET "https://example.com/" with
        | Ok { status = 200; body; _ } -> print_string body
        | Ok { status; _ } -> Printf.eprintf "HTTP status %d\n" status
        | Error e -> prerr_endline (Httpc_eio.error_to_string e)
    ]}

    {!val-request} returns the whole response. The result is [Error] if the
    request fails, or if the body does not arrive in full. To read a body
    piece by piece, use {!with_response}.

    {1 Sending a body}

    A body given as a string:

    {[
      let post client json =
        Httpc_eio.request client `POST "https://example.com/items"
          ~headers:[ ("Content-Type", "application/json") ]
          ~body:(String json)
    ]}

    A large body can be sent as it is read, here from a file. With its
    length, it goes with a [Content-Length]; without one, it is sent in
    chunks.

    {[
      let upload client path =
        Eio.Path.with_open_in path @@ fun file ->
        let length = Optint.Int63.to_int64 (Eio.File.size file) in
        let buf = Cstruct.create 65536 in
        let next () =
          match Eio.Flow.single_read file buf with
          | n -> Some (Cstruct.to_string buf ~len:n)
          | exception End_of_file -> None
        in
        Httpc_eio.request client `PUT "https://example.com/files/data"
          ~body:(Httpc_eio.stream ~length next)
    ]}

    If what the stream reads from must be closed when the client is done
    with it, give a [release] function to {!val-stream}.

    {1 Switches and cancellation}

    The client's connections belong to the switch given to {!create}. They
    close when the switch ends, and they do not keep it from ending. To
    cancel a request, cancel the fiber that makes it.

    If the switch is cancelled, a request under [Eio.Cancel.protect] goes on,
    and its timeouts still apply. The switch ends once it has.

    {!close} returns before the connections are closed. With ocaml-tls, a
    background fiber then sends the TLS closing message, and a switch
    that ends right after waits up to a second for it. *)

(**/**)

(* The runner, for the OpenSSL drivers and the tests: not for programs, and
   it may change in any version. *)

(** The runner, over a network whose sockets have the type [tag], with a
    TLS of its own: what [Runner_tls] uses ({!Httpc.Client.type-tls}). *)
module type TLS = sig
  type tag = private [> `Generic ]

  type config
  (** What the TLS needs from each client, such as a context. *)

  val connect :
    config ->
    host:string ->
    port:int ->
    alpn:string list ->
    tag Eio.Net.stream_socket_ty Eio.Resource.t ->
    Eio.Flow.two_way_ty Eio.Resource.t * string option
  (** [connect config ~host ~port ~alpn socket] secures a socket connected
      to [host] and [port], or to a proxy's tunnel to them, checking the
      server's certificate against [host], and offering [alpn]. It returns
      the secured flow, and the protocol ALPN chose. It raises on failure:
      [Failure] with a message, or the TLS library's exception. *)
end

module Make_runner (T : TLS) : sig
  type scope = {
    tasks : Navette_eio_tasks.t;
        (** The background tasks, which own the connections. *)
    net : T.tag Eio.Net.ty Eio.Resource.t;
    clock : float Eio.Time.clock_ty Eio.Resource.t;
    tls : T.config;
  }

  include Httpc.Client.RUNNER with type 'a io = 'a and type scope := scope
end

module No_tls : TLS with type tag = [ `Generic ] and type config = unit

module Runner : module type of Make_runner (No_tls)
(** Without a TLS of its own: [Runner_tls] fails. *)

val in_thread : (unit -> 'a) -> 'a
(** Runs a function that blocks, as [getaddrinfo], in a thread, of which each
    domain has 32 at most: past that, it waits for one. The wait can be
    cancelled: the thread then goes on alone. *)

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
  sw:Eio.Switch.t ->
  net:_ Eio.Net.t ->
  clock:_ Eio.Time.clock ->
  unit ->
  t
(** [create ~sw ~net ~clock ()] makes a client.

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

    The client opens its sockets through [net], but resolves names with
    the system's [getaddrinfo], in a separate thread, asking for IPv6 and
    IPv4 addresses separately (RFC 8305), which Eio's own resolver does
    not do. So a [net] that you implement yourself is not asked to resolve
    names.

    [getaddrinfo] cannot be interrupted. If a request times out or is
    cancelled while a name is being resolved, neither the request nor the end
    of [sw] waits for it: its thread ends later, by itself. But OCaml ends a
    domain once its threads have ended: if the client is in another domain
    than the main one, the end of that domain waits. *)

include Httpc.Client.S with type 'a io = 'a and type t := t

val seed_rng : unit -> unit
(** Seeds the random number generator that ocaml-tls needs
    (Mirage_crypto_rng), from the system, unless it is seeded already.
    {!create} calls it. *)
