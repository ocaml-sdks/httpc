(** httpc with Lwt and OpenSSL: {!Httpc_lwt}'s runner, whose TLS is
    OpenSSL's, through lwt_ssl ([Runner_tls]). ocaml-tls stays available
    with [Ocaml_tls] in the configuration.

    Through an https:// proxy, OpenSSL secures the connection to the
    proxy, whose certificate it checks, but cannot run the host's TLS
    inside it: https URLs through such a proxy fail ([`Connect], not
    sent), and need [Ocaml_tls]; http and ws URLs go through. *)

val context :
  ?ca_file:string ->
  ?certificate:Httpc.Client.certificate ->
  unit ->
  Ssl.context
(** An OpenSSL context for clients: TLS 1.2 or later, at security level 2
    (RSA keys of 2048 bits at least, no SHA-1) whatever the system's
    configuration, without finite-field Diffie-Hellman before TLS 1.3,
    with read-ahead (OpenSSL reads as many bytes as the socket has, rather
    than each record in two reads), and server certificates checked against
    [ca_file] (PEM), or else the system's CA certificates.
    The server's name is checked for each connection. With [certificate],
    the client shows that certificate to the servers that ask for one; it
    raises [Failure] if OpenSSL does not take it.

    A context of one's own can do more, before it is given to {!create}:
    [Ssl.set_password_callback] then [Ssl.use_certificate ctx cert_file
    key_file] loads a certificate chain and an encrypted key from PEM
    files, as libcurl's [CURLOPT_SSLCERT], [CURLOPT_SSLKEY] and
    [CURLOPT_KEYPASSWD] do. *)

module Openssl : Httpc_lwt.TLS
module Runner : module type of Httpc_lwt.Make_runner (Openssl)
include Httpc.Client.S with type 'a io = 'a Lwt.t and type scope = Runner.scope

val default_config : Httpc.Client.config
(** {!Httpc.Client.default_config} with [Runner_tls]: OpenSSL. *)

val create : ?config:Httpc.Client.config -> ?context:Ssl.context -> unit -> t
(** A client, by default with {!default_config}, and a {!context} made
    once a connection needs it, or at once with the configuration's
    certificate ([Httpc.Client.config]), if any. A [context] of one's own
    has its certificate, if any: with a certificate in the configuration
    too, and [Runner_tls], this raises [Invalid_argument]. A new connection resumes the TLS session of
    an earlier one to the same host and port, when the server allows it. It ignores [SIGPIPE]
    ({!Httpc_lwt.ignore_sigpipe}), and with [Ocaml_tls] in [config], seeds
    ocaml-tls's generator, as {!Httpc_lwt.create} does. *)
