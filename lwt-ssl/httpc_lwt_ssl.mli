(** httpc with Lwt and OpenSSL: {!Httpc_lwt}'s runner, whose TLS is
    OpenSSL's, through lwt_ssl ([Runner_tls]). ocaml-tls stays available
    with [Ocaml_tls] in the configuration. *)

val context : ?ca_file:string -> unit -> Ssl.context
(** An OpenSSL context for clients: TLS 1.2 or later, server certificates
    checked against [ca_file] (PEM), or else the system's CA certificates.
    The server's name is checked for each connection. *)

module Openssl : Httpc_lwt.TLS
module Runner : module type of Httpc_lwt.Make_runner (Openssl)
include Httpc.Client.S with type 'a io = 'a Lwt.t and type scope = Runner.scope

val default_config : Httpc.Client.config
(** {!Httpc.Client.default_config} with [Runner_tls]: OpenSSL. *)

val create : ?config:Httpc.Client.config -> ?context:Ssl.context -> unit -> t
(** A client, by default with {!default_config}, and a {!context} made
    once a connection needs it. A new connection resumes the TLS session of
    an earlier one to the same host and port, when the server allows it. It ignores [SIGPIPE]
    ({!Httpc_lwt.ignore_sigpipe}), and with [Ocaml_tls] in [config], seeds
    ocaml-tls's generator, as {!Httpc_lwt.create} does. *)
