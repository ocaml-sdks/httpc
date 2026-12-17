(** An HTTP client: HTTP/1.1 and HTTP/2, with a pool of connections.

    {!Client} is the client, written once over a runner, and its
    configuration; the drivers run it: [Httpc_eio], [Httpc_lwt],
    [Httpc_async], and with OpenSSL, [Httpc_eio_ssl] and [Httpc_lwt_ssl].
    {!Happy_eyeballs} is how the drivers connect, for a runner of one's
    own. *)

module Client = Client
module Happy_eyeballs = Happy_eyeballs

(**/**)

(* For httpc's drivers and tests, not for programs: they may change in any
   version. *)

module Connection = Connection
module Proxy = Proxy
module Url = Url
