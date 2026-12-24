(** httpc with Lwt and OpenSSL.

    This driver is {!Httpc_lwt} with OpenSSL, through lwt_ssl, as its TLS.
    This program fetches a page and prints it:

    {[
      open Lwt.Syntax

      let main () =
        let client = Httpc_lwt_ssl.create () in
        let* result = Httpc_lwt_ssl.request client `GET "https://example.com/"
        in match result with | Ok { status = 200; body; _ } -> Lwt_io.print body
        | Ok { status; _ } -> Lwt_io.eprintlf "HTTP status %d" status | Error e
        -> Lwt_io.eprintl (Httpc_lwt_ssl.error_to_string e)

      let () = Lwt_main.run (main ())
    ]}

    Everything else works as with {!Httpc_lwt}.

    {1 Proxies}

    Through an https:// proxy, OpenSSL secures the connection to the
    proxy, but cannot run a second TLS connection, to the host, inside
    it. https URLs through such a proxy fail with [`Connect], and
    [sent = false]: they need ocaml-tls ([Ocaml_tls]). http and ws URLs go
    through. *)

val context :
  ?ca_file:string ->
  ?certificate:Httpc.Client.certificate ->
  unit ->
  Ssl.context
(** An OpenSSL context, set up for a client:

    - TLS 1.2 or later;
    - OpenSSL's security level 2, whatever the system's configuration
      says: RSA keys of at least 2048 bits, and no SHA-1 signatures;
    - no finite-field Diffie-Hellman key exchange before TLS 1.3;
    - the servers' certificates checked against the CA certificates in
      [ca_file], a PEM file, or by default the system's.

    The server's name is checked on each connection. [certificate] is the
    client certificate, for the servers that ask for one: [context] raises
    [Failure] if OpenSSL does not accept it.

    To do more, make a context yourself, give it these settings with
    {!configure}, and pass it to {!create}. For instance,
    [Ssl.set_password_callback], then
    [Ssl.use_certificate ctx cert_file key_file], loads a certificate and a
    password-protected key from PEM files, as curl's [--cert], [--key] and
    [--pass] do. *)

val configure : ?ca_file:string -> Ssl.context -> unit
(** Gives a context that you made yourself the settings that {!context}
    gives, except for the client certificate, which it leaves alone. *)

(**/**)

(* The runner, for the OpenSSL drivers and the tests: not for programs, and
   it may change in any version. *)

module Openssl : Httpc_lwt.TLS

val openssl : Ssl.context -> Openssl.config

module Runner : module type of Httpc_lwt.Make_runner (Openssl)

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
  ?context:Ssl.context ->
  unit ->
  t
(** [create ()] makes a client.

    - [tls] secures https connections: OpenSSL by default
      ([Runner_tls]), or ocaml-tls with [~tls:(Ocaml_tls authenticator)].
    - [certificate] is the client certificate, for the servers that ask for
      one.
    - [context] is the OpenSSL context. By default, {!context} makes one
      the first time a connection needs it. With [certificate], it makes
      it at once, so that [create] raises [Failure] if OpenSSL does not
      accept the certificate.
    - [config] defaults to {!Httpc.Client.default_config}.
    - [on_error] is called when the [release] function of a request's
      stream, or [on_event], raises an exception. By default, these exceptions
      are ignored.
    - [on_event] is called at each {!Httpc.Client.type-event} of a connection.
      It must return at once, and must not use the client, but for
      [connection_list], [connections] and [stats].

    A context that you give is used as it is, with its own client
    certificate, if any. Giving both [context] and [certificate] with
    [Runner_tls] raises [Invalid_argument]: give the certificate to the
    context instead. Whatever the context, httpc checks the server's
    certificate against the host's name or address, so a context without
    CA certificates fails every connection.

    It makes the program ignore [SIGPIPE] ({!Httpc_lwt.ignore_sigpipe}).
    With [Ocaml_tls], it seeds ocaml-tls's random number generator, as
    {!Httpc_lwt.create} does. *)

include Httpc.Client.S with type 'a io = 'a Lwt.t and type t := t
