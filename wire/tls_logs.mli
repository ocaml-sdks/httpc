val silence : unit -> unit -> unit
(** [silence ()] looks for ocaml-tls's source of logs that writes the decrypted
    traffic, ["tls.tracing"], and gives a function that turns it off. That one
    is to call before each call to ocaml-tls, as the program may turn on
    [Debug] for every source at any time. *)
