(** httpc with Eio and OpenSSL: {!Httpc_eio}'s runner, whose TLS is
    OpenSSL's, through eio-ssl ([Runner_tls]). ocaml-tls stays available
    with [Ocaml_tls] in the configuration.

    {[
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let client =
        Httpc_eio_ssl.create ~sw ~net:(Eio.Stdenv.net env)
          ~clock:(Eio.Stdenv.clock env) ()
      in
      ...
    ]} *)

val context : ?ca_file:string -> unit -> Ssl.context
(** An OpenSSL context for clients: TLS 1.2 or later, server certificates
    checked against [ca_file] (PEM), or else the system's CA
    certificates. The server's name is checked for each connection. *)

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
    once a connection needs it. A new connection resumes the TLS session of
    an earlier one to the same host and port, when the server allows it. With [Ocaml_tls] in [config], it seeds
    ocaml-tls's generator as {!Httpc_eio.create} does. Eio's network is that of [Eio_main]
    ([Eio.Stdenv.net]), whose sockets have a Unix file descriptor, which
    OpenSSL needs. *)
