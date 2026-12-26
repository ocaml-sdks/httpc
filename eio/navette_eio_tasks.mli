(** Background fibers that a protected fiber can still wait for.

    A library that uses Eio often has fibers of its own, which read a
    connection or watch a time limit for the fibers of the program. Eio's
    daemon fibers suit this, except in one case: when a switch is cancelled,
    its daemon fibers stop at once. A fiber under [Eio.Cancel.protect] that
    waits for one of them then waits for ever, and so does the switch.

    The fibers of this module go on until all the other fibers of the switch
    have ended, even if the switch is cancelled:

    {[
      Eio.Switch.run (fun sw ->
          let tasks = Navette_eio_tasks.create sw in
          let answer, set_answer = Eio.Promise.create () in
          Navette_eio_tasks.fork tasks (fun () ->
              Eio.Time.sleep clock 1.;
              Eio.Promise.resolve set_answer "done");
          (* Gets the answer, even if [sw] is cancelled meanwhile. *)
          Eio.Cancel.protect (fun () -> Eio.Promise.await answer))
    ]}

    The clients and the servers of navette use it. It can serve to write a
    driver, or a protocol on top of a connection. *)

type t
(** The background fibers of a switch. Use it only from the switch's domain. *)

val create : Eio.Switch.t -> t
(** [create sw] has no fiber yet. A switch can have several. *)

val fork : t -> (unit -> unit) -> unit
(** [fork t f] runs [f ()] in a new fiber, at once, until it waits for
    something. The switch does not wait for it: when its other fibers have
    ended, the fiber is cancelled, and the switch ends after it. A fiber
    that must finish something first can use [Eio.Cancel.protect].

    If [f] raises an exception, the switch fails with it, and the other
    background fibers of [t] are cancelled.

    If the switch is ending or has ended, [fork] does nothing. A fiber that
    waits for what [f] does must use {!try_fork}. *)

val try_fork : t -> (unit -> unit) -> bool
(** The same as {!fork}, but it returns [false] if the switch is ending or has
    ended, and [f] is not called.

    A background fiber can get [false] too, in the short time between the end
    of the switch's other fibers and its own cancellation. It should then
    return, and not raise an exception: nothing waits for it any more. *)
