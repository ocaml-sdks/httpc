(** httpd with Eio and OpenSSL.

    This driver is
    {{:../../navette-eio/Httpd_eio/index.html}[Httpd_eio]} with OpenSSL,
    through [eio-ssl], for TLS. This program serves a greeting over HTTPS
    (HTTP/1.1 and HTTP/2):

    {[
      let () =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let context =
          Httpd_eio_ssl.context ~cert_file:"cert.pem" ~key_file:"key.pem" ()
        in
        let server =
          Httpd_eio_ssl.create ~context ~sw ~clock:(Eio.Stdenv.clock env)
            (fun req ->
              Httpd_eio_ssl.response 200 (String ("hello " ^ req.target)))
        in
        let socket =
          Eio.Net.listen ~sw ~backlog:128 ~reuse_addr:true
            (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, 8443))
        in
        Httpd_eio_ssl.listen server socket
    ]}

    Give {!create} a [~context] to use OpenSSL, or [~tls] to use ocaml-tls. With
    neither, the server uses http, without encryption. *)

val configure : ?protocols:Httpd.Server.protocol list -> Ssl.context -> unit
(** Gives a server context that you made yourself the settings that
    {!val-context} gives, leaving its certificate alone:

    - TLS 1.2 or later;
    - OpenSSL's security level 2, whatever the system's configuration says:
      RSA keys of at least 2048 bits, and no SHA-1 signatures;
    - no finite-field Diffie-Hellman key exchange before TLS 1.3;
    - the protocols that the server offers to clients: [protocols], by default
      those of [Httpd.Server.default_config]. If both are possible, the server
      chooses HTTP/2.

    Raises [Invalid_argument] if [protocols] is empty. *)

val context :
  ?protocols:Httpd.Server.protocol list ->
  ?certificate:X509.Certificate.t list * X509.Private_key.t ->
  ?cert_file:string ->
  ?key_file:string ->
  unit ->
  Ssl.context
(** An OpenSSL context for a server, with the settings of {!configure} and a
    certificate. Give either [certificate], a certificate chain and its private
    key, or [cert_file] and [key_file], the names of two PEM files. Any other
    combination raises [Invalid_argument]. Raises [Failure] if OpenSSL refuses
    the certificate or the key.

    To do more (such as loading a password-protected key with
    [Ssl.set_password_callback] or requiring client certificates), make a
    context yourself, pass it to {!configure}, and hand it to {!create}. Note
    that [req.client_certificate] is always [None] with OpenSSL (use [~tls]
    with ocaml-tls if handlers need the parsed [X509.Certificate.t]). *)

(**/**)

(* For the tests: not for programs, and it may change in any version. *)

val secured :
  fd:Eio_unix.Fd.t ->
  Eio.Flow.two_way_ty Eio.Resource.t ->
  Eio.Flow.two_way_ty Eio.Resource.t
(** The flow that the server uses, over eio-ssl's, on the socket [fd]. *)

val write_record : _ Eio.Flow.sink -> Cstruct.t list -> int
(** As [Httpc_eio_ssl]'s. *)

(**/**)

type t
(** A server: a handler, and its connections.
    Not safe to use from several domains at once. *)

include Httpd.Server.S with type 'a io = 'a and type t := t

val create :
  ?context:Ssl.context ->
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

    - [context] secures the connections with OpenSSL. {!val-context} makes one.
    - [tls] secures the connections with ocaml-tls. {!create} then seeds its
      random number generator.
    - With neither, the connections are not encrypted.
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
      [config.max_connections].

    Raises [Invalid_argument] if both [context] and [tls] are given. *)

val socket : request -> Eio_unix.Fd.t option
(** The socket that a request came through, for what this library does not give:
    the server's own address, the user at the other end of a Unix-domain
    socket, or a number for the logs. All the requests of a connection have the
    same one. With TLS, it carries the encrypted bytes. Do not read from it,
    write to it or close it: the server does. It is closed with the connection.

    It is [None] for a request made with {!val-request}. *)

val serve : ?peer:Unix.sockaddr -> t -> _ Eio_unix.Net.stream_socket -> unit
(** Serves a single connection on an already-accepted socket (which must be
    backed by a Unix file descriptor, such as one from [Eio_main]'s
    network), running the OpenSSL handshake when [~context] was given, until
    it closes, then shuts it down. Does not fail.
    [peer] is the client's address, for the handler: {!listen} gives it. *)

val listen : t -> _ Eio_unix.Net.listening_socket -> unit
(** Accepts connections from a listening socket (such as one from
    [Eio.Net.listen] on [Eio_main]'s network) and serves each in its own
    fiber of the server's switch, until {!drain} or {!close} is called or
    the listening socket closes. Does not close the listening socket. *)
