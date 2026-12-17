(** httpc with Eio and OpenSSL: {!Httpc_eio}'s runner, whose TLS is
    OpenSSL's, through eio-ssl ([Runner_tls]). ocaml-tls stays available:
    [create ~tls:(Ocaml_tls authenticator)].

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
    configuration, without finite-field Diffie-Hellman before TLS 1.3, and server certificates checked against
    [ca_file] (PEM), or else the system's CA certificates.
    The server's name is checked for each connection. With [certificate],
    the client shows that certificate to the servers that ask for one; it
    raises [Failure] if OpenSSL does not take it.

    A context of one's own can do more, before it is given to {!create}:
    [Ssl.set_password_callback] then [Ssl.use_certificate ctx cert_file
    key_file] loads a certificate chain and an encrypted key from PEM
    files, as libcurl's [CURLOPT_SSLCERT], [CURLOPT_SSLKEY] and
    [CURLOPT_KEYPASSWD] do. *)

val configure : ?ca_file:string -> Ssl.context -> unit
(** Gives a context of one's own the settings of {!context}: TLS 1.2 or
    later, security level 2, no finite-field Diffie-Hellman before TLS
    1.3, and server certificates checked against [ca_file] (PEM), or else
    the system's CA certificates. It leaves the context's certificate
    alone: for a context with an encrypted key, for instance. *)

(**/**)

(* The runner, for the OpenSSL drivers and the tests: not for programs, and
   it may change in any version. *)

module Openssl : Httpc_eio.TLS with type tag = [ `Generic | `Unix ]
module Runner : module type of Httpc_eio.Make_runner (Openssl)

(**/**)

include Httpc.Client.S with type 'a io = 'a and type scope = Runner.scope

val create :
  ?tls:Httpc.Client.tls ->
  ?certificate:Httpc.Client.certificate ->
  ?config:Httpc.Client.config ->
  ?context:Ssl.context ->
  sw:Eio.Switch.t ->
  net:[> `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
  clock:_ Eio.Time.clock ->
  unit ->
  t
(** A client. [tls] secures https connections: OpenSSL by default
    ([Runner_tls]), with a context ({!context}) made once a connection needs
    it, or at once with [certificate], the client certificate, if any
    ({!Httpc.Client.certificate}), so that a certificate OpenSSL does not
    take fails here. [config] is {!Httpc.Client.default_config} by
    default.

    A [context] of one's own is used as it is, with its certificate, if
    any: with [certificate] too, and [Runner_tls], this raises
    [Invalid_argument]. {!configure} gives it httpc's settings. Whatever
    the context, a connection fails unless the server's certificate is
    checked against the context's CA certificates, with the host's name or
    address: a context without CA certificates fails every connection.

    With [Ocaml_tls], it seeds ocaml-tls's generator as {!Httpc_eio.create} does. Eio's network is that of [Eio_main]
    ([Eio.Stdenv.net]), whose sockets have a Unix file descriptor, which
    OpenSSL needs. *)
