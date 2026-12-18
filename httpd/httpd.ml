(** An HTTP server, for HTTP/1.1 and HTTP/2, written without I/O: its
    drivers run it with Eio, Lwt or Async. See {!Server}. *)

module Server = Server
