(** httpc with Eio: {!Httpc.Client.S} over Eio's sockets, timers and
    fibres.

    {[
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let client =
        Httpc_eio.create ~sw ~net:(Eio.Stdenv.net env)
          ~clock:(Eio.Stdenv.clock env) ()
      in
      match
        Httpc_eio.with_response client
          { meth = `GET; url = "https://example.com/"; headers = [];
            body = Empty }
          (fun resp -> Httpc_eio.Body.to_string resp.body)
      with
      | Ok (Ok body) -> print_string body
      | Ok (Error e) | Error e ->
          prerr_endline (Httpc.Client.error_to_string e)
    ]}

    The connections belong to the switch: they close when it ends, and
    they do not keep it open. A request is cancelled with its fibre.
    [close] only starts closing: with ocaml-tls, a background fibre then
    sends the TLS close_notify. A switch that ends at once lets it do so,
    waiting at most a second. *)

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
      server's certificate against [host], and offering [alpn]. It returns the secured flow, and the
      protocol ALPN chose. It raises on failure: [Failure] with a message,
      or the TLS library's exception. *)
end

module Make_runner (T : TLS) : sig
  type scope = {
    sw : Eio.Switch.t;  (** Owns the background tasks and the connections. *)
    net : T.tag Eio.Net.ty Eio.Resource.t;
    clock : float Eio.Time.clock_ty Eio.Resource.t;
    tls : T.config;
  }

  include Httpc.Client.RUNNER with type 'a io = 'a and type scope := scope
end

module No_tls : TLS with type tag = [ `Generic ] and type config = unit

module Runner : module type of Make_runner (No_tls)
(** Without a TLS of its own: [Runner_tls] fails. *)

(**/**)

include Httpc.Client.S with type 'a io = 'a and type scope = Runner.scope

val seed_rng : unit -> unit
(** Seeds Mirage_crypto_rng's generator, which ocaml-tls needs, from the
    system, unless it is seeded already. {!create} calls it. *)

val create :
  ?tls:Httpc.Client.tls ->
  ?certificate:Httpc.Client.certificate ->
  ?config:Httpc.Client.config ->
  sw:Eio.Switch.t ->
  net:_ Eio.Net.t ->
  clock:_ Eio.Time.clock ->
  unit ->
  t
(** A client. [tls] secures https connections: by default ocaml-tls, which checks
    server certificates against the system's CA certificates (raises
    [Failure] if they cannot be read). [certificate] is the client
    certificate shown to servers that ask for one
    ({!Httpc.Client.certificate}). [config] is
    {!Httpc.Client.default_config} by default.

    It connects through [net],
    but resolves names with the system's [getaddrinfo], in a thread, for
    IPv6 and IPv4 apart (RFC 8305), which Eio's [getaddrinfo] does not do:
    a [net] of one's own does not resolve the names. *)
