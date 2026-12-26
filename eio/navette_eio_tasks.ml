(* A daemon fibre of the program's switch would not do: it is cancelled with
   the switch, and nothing would answer a fibre that is protected from the
   cancellation. If it were protected too, the switch would wait for it.

   So these fibres belong to a switch of their own, [inner], whose fibre is not
   one of the program's switch. A release hook of the program's switch ends
   [inner]: Eio runs the hooks once all the fibres of a switch have ended,
   cancelled or not. Only [Eio.Private] can start such a fibre. *)

type host = {
  inner : Eio.Switch.t;
  mutable count : int; (* the fibres of [inner] *)
  stop : unit -> unit;
}

type t = {
  sw : Eio.Switch.t;
  mutable host : host option;
  mutable ended : bool;
}

let create sw = { sw; host = None; ended = false }

let start t =
  let stopped, set_stopped = Eio.Promise.create () in
  let finished, set_finished = Eio.Promise.create () in
  let stop () = ignore (Eio.Promise.try_resolve set_stopped () : bool) in
  let started = ref false and host = ref None in
  (* If the switch has finished, this calls the function and raises. *)
  let hook =
    Eio.Switch.on_release_cancellable t.sw (fun () ->
        t.ended <- true;
        if !started then (
          stop ();
          Eio.Promise.await finished))
  in
  started := true;
  let run () =
    Fun.protect
      ~finally:(fun () ->
        if t.host == !host then t.host <- None;
        Eio.Switch.remove_hook hook;
        Eio.Promise.resolve set_finished ())
      (fun () ->
        match
          Eio.Switch.run (fun inner ->
              host := Some { inner; count = 0; stop };
              t.host <- !host;
              Eio.Promise.await stopped)
        with
        | () -> ()
        | exception e ->
            let bt = Printexc.get_raw_backtrace () in
            try Eio.Switch.fail ~bt t.sw e with _ -> ())
  in
  (* [run] starts at once, up to its wait. *)
  Effect.perform
    (Eio.Private.Effects.Fork (Eio.Private.Fiber_context.make_root (), run));
  Option.get !host

let try_fork t f =
  if t.ended then false
  else
    let host =
      match t.host with
      | Some h -> Some h
      | None -> (
          try Some (start t)
          with Invalid_argument _ ->
            t.ended <- true;
            None)
    in
    match host with
    | None -> false
    | Some host ->
        let leave () =
          host.count <- host.count - 1;
          (* Nothing stays in the program's switch for a client that has no
             connection. *)
          if host.count = 0 then (
            (match t.host with
            | Some h when h == host -> t.host <- None
            | _ -> ());
            host.stop ())
        in
        let started = ref false in
        host.count <- host.count + 1;
        Eio.Fiber.fork_daemon ~sw:host.inner (fun () ->
            started := true;
            Fun.protect ~finally:leave f;
            `Stop_daemon);
        if not !started then (
          leave ();
          false)
        else true

let fork t f = ignore (try_fork t f : bool)
