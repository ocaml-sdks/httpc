(** httpc with Eio and OpenSSL: {!Httpc_eio}'s runner, whose TLS is
    OpenSSL's, through eio-ssl ([Runner_tls]). ocaml-tls stays available
    with [Ocaml_tls] in the configuration.

    Through an https:// proxy, OpenSSL secures the connection to the
    proxy, whose certificate it checks, but cannot run the host's TLS
    inside it: https URLs through such a proxy fail ([`Connect], not
    sent), and need [Ocaml_tls]; http and ws URLs go through.

    {[
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let client =
        Httpc_eio_ssl.create ~sw ~net:(Eio.Stdenv.net env)
          ~clock:(Eio.Stdenv.clock env) ()
      in
      ...
    ]} *)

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

module Openssl : Httpc_eio.TLS with type tag = [ `Generic | `Unix ]
module Runner : module type of Httpc_eio.Make_runner (Openssl)
include Httpc.Client.S with type 'a io = 'a and type scope = Runner.scope

val default_config : Httpc.Client.config
(** {!Httpc.Client.default_config} with [Runner_tls]: OpenSSL. *)

val create :
  ?config:Httpc.Client.config ->
  ?context:Ssl.context ->
  sw:Eio.Switch.t ->
  net:[> `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
  clock:_ Eio.Time.clock ->
  unit ->
  t
(** A client, by default with {!default_config}, and a {!context} made
    once a connection needs it, or at once with the configuration's
    certificate ([Httpc.Client.config]), if any. A [context] of one's own
    has its certificate, if any: with a certificate in the configuration
    too, and [Runner_tls], this raises [Invalid_argument]. A new connection resumes the TLS session of
    an earlier one to the same host and port, when the server allows it. With [Ocaml_tls] in [config], it seeds
    ocaml-tls's generator as {!Httpc_eio.create} does. Eio's network is that of [Eio_main]
    ([Eio.Stdenv.net]), whose sockets have a Unix file descriptor, which
    OpenSSL needs. *)
