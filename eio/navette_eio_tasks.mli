(* The background fibres of httpc's and httpd's drivers: not for programs, and
   it may change in any version. *)

type t
(** Background fibres for a switch. They stop once the switch's other fibres
    have ended, as Eio's daemon fibres do. But if the switch is cancelled, they
    go on until then: a fibre under [Eio.Cancel.protect] may still wait for
    them. *)

val create : Eio.Switch.t -> t

val fork : t -> (unit -> unit) -> unit
(** Runs a function in a new fibre. It does nothing if the switch is being
    released or has finished. *)

val try_fork : t -> (unit -> unit) -> bool
(** Like {!fork}, returning [true] if the fibre was started and [false] if the
    switch is being released or has finished. *)
