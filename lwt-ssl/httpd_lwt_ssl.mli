(** httpd with Lwt and OpenSSL.

    This driver is
    {{:../../navette-lwt/Httpd_lwt/index.html}[Httpd_lwt]} with OpenSSL,
    through [lwt_ssl], for TLS. This program serves a greeting over HTTPS
    (HTTP/1.1 and HTTP/2):

    {[
      open Lwt.Syntax

      let main () =
        let context =
          Httpd_lwt_ssl.context ~cert_file:"cert.pem" ~key_file:"key.pem" ()
        in
        let server =
          Httpd_lwt_ssl.create ~context (fun req ->
              Lwt.return
                (Httpd_lwt_ssl.response 200 (String ("hello " ^ req.target))))
        in
        let sock =
          Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0
        in
        Lwt_unix.setsockopt sock Unix.SO_REUSEADDR true;
        let* () =
          Lwt_unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 8443))
        in
        Lwt_unix.listen sock 128;
        Httpd_lwt_ssl.listen server sock

      let () = Lwt_main.run (main ())
    ]}

    Pass [~context] for OpenSSL, [~tls] for ocaml-tls, or neither for
    cleartext HTTP. *)

val configure : ?protocols:Httpd.Server.protocol list -> Ssl.context -> unit
(** Gives a server context that you made yourself the settings that
    {!context} gives, leaving its certificate alone:

    - TLS 1.2 or later;
    - OpenSSL's security level 2, whatever the system's configuration says:
      RSA keys of at least 2048 bits, and no SHA-1 signatures;
    - no finite-field Diffie-Hellman key exchange before TLS 1.3;
    - ALPN selection matching [protocols] ([Httpd.Server.default_config.protocols]
      by default, preferring ["h2"] over ["http/1.1"] when both are listed).

    Raises [Invalid_argument] if [protocols] is empty. *)

val context :
  ?protocols:Httpd.Server.protocol list ->
  ?certificate:X509.Certificate.t list * X509.Private_key.t ->
  ?cert_file:string ->
  ?key_file:string ->
  unit ->
  Ssl.context
(** An OpenSSL context set up for a server with {!configure} and a
    certificate: pass either [~certificate:(chain, key)] or both
    [~cert_file] and [~key_file] (PEM files, loaded with
    [Ssl.use_certificate]). Raises [Invalid_argument] if neither or both are
    given, or if only one of [cert_file] and [key_file] is given; raises
    [Failure] if OpenSSL rejects the certificate or key.

    To do more (such as loading a password-protected key with
    [Ssl.set_password_callback] or requiring client certificates), make a
    context yourself, pass it to {!configure}, and hand it to {!create}. *)

(**/**)

(* For the tests: not for programs, and it may change in any version. *)

val ssl_flow : Lwt_unix.file_descr -> Ssl.socket -> Httpd_lwt.flow
(** The flow that the server uses, once the handshake is over. *)

(**/**)

type t
(** A server: a handler, its connections, and any active {!listen} loops. *)

include Httpd.Server.S with type 'a io = 'a Lwt.t and type t := t

val create :
  ?context:Ssl.context ->
  ?tls:Tls.Config.server ->
  ?config:Httpd.Server.config ->
  ?on_error:(exn -> unit) ->
  handler ->
  t
(** [create handler] makes a server that runs [handler] for each request.

    - [context] secures connections with OpenSSL (e.g. from {!context}).
    - [tls] secures connections with ocaml-tls (and seeds
      Mirage_crypto_rng).
    - Neither serves cleartext HTTP.
    - [config] defaults to {!Httpd.Server.default_config}.
    - [on_error], if given, is called when [handler] or a response stream
      raises, or when {!listen} fails to accept a connection.

    It also makes the program ignore [SIGPIPE]
    ({{!Httpd_lwt.ignore_sigpipe}[Httpd_lwt.ignore_sigpipe]}). Raises
    [Invalid_argument] if both [context] and [tls] are given. *)

val serve : t -> Lwt_unix.file_descr -> unit Lwt.t
(** Serves a single connection on an already-accepted socket, running the
    OpenSSL handshake when [~context] was given, until it closes, then
    closes the file descriptor. Does not fail. *)

val listen : t -> Lwt_unix.file_descr -> unit Lwt.t
(** Accepts connections from a listening socket (already bound and
    listening) and serves each asynchronously, until {!drain} or {!close} is
    called, the promise is cancelled, or the listening socket closes. Does
    not close the listening socket. *)
