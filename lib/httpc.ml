(** An HTTP client, with HTTP/1.1, HTTP/2 and a pool of connections.

    Programs use it through a driver: [Httpc_eio], [Httpc_lwt] or
    [Httpc_async], or with OpenSSL, [Httpc_eio_ssl] and [Httpc_lwt_ssl].
    {!Client} documents what the drivers share: requests, responses,
    configuration and errors. {!Happy_eyeballs} is only for those who
    write a driver. *)

module Client = Client
module Happy_eyeballs = Happy_eyeballs

(**/**)

(* For httpc's drivers and tests, not for programs: they may change in any
   version. *)

module Connection = Connection
module Proxy = Proxy
module Url = Url
