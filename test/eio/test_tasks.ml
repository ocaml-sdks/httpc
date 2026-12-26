(* Navette_eio_tasks. *)

module T = Navette_eio_tasks

let print fmt = Printf.printf (fmt ^^ "\n%!")

exception Boom

let () =
  if not Sys.win32 then (
    Sys.set_signal Sys.sigalrm
      (Signal_handle
         (fun _ ->
           print "stuck";
           Unix._exit 1));
    ignore (Unix.alarm 60 : int))

let () =
  Eio_main.run @@ fun env ->
  let sleep = Eio.Time.sleep (Eio.Stdenv.clock env) in
  let run label f =
    print "== %s" label;
    match Eio.Switch.run f with
    | () -> print "the switch returned"
    | exception Boom -> print "the switch failed"
    | exception e -> print "the switch: %s" (Printexc.to_string e)
  in
  (* Says when it is cancelled. *)
  let endless name () =
    try Eio.Fiber.await_cancel ()
    with e ->
      print "%s is cancelled" name;
      raise e
  in
  run "the switch does not wait for it" (fun sw ->
      let t = T.create sw in
      T.fork t (endless "the task");
      T.fork t (fun () -> print "a task that ends");
      Eio.Fiber.yield ();
      print "the program ends");
  run "it can finish something" (fun sw ->
      let t = T.create sw in
      T.fork t (fun () ->
          try Eio.Fiber.await_cancel ()
          with e ->
            Eio.Cancel.protect (fun () -> sleep 0.05);
            print "finished";
            raise e));
  run "a protected fiber waits for it" (fun sw ->
      let t = T.create sw in
      let answer, set_answer = Eio.Promise.create () in
      T.fork t (endless "another task");
      T.fork t (fun () ->
          sleep 0.1;
          Eio.Promise.resolve set_answer "the answer");
      Eio.Fiber.fork ~sw (fun () -> raise Boom);
      Eio.Cancel.protect (fun () -> print "%s" (Eio.Promise.await answer)));
  run "one started once the switch is cancelled" (fun sw ->
      let t = T.create sw in
      Eio.Fiber.fork ~sw (fun () -> raise Boom);
      Eio.Cancel.protect (fun () ->
          let answer, set_answer = Eio.Promise.create () in
          let started =
            T.try_fork t (fun () ->
                sleep 0.05;
                Eio.Promise.resolve set_answer "the answer")
          in
          print "started: %b, %s" started (Eio.Promise.await answer)));
  run "it raises" (fun sw ->
      let t = T.create sw in
      T.fork t (endless "another task");
      T.fork t (fun () ->
          sleep 0.05;
          raise Boom);
      Eio.Fiber.await_cancel ());
  let kept = ref None in
  run "the switch is ending" (fun sw ->
      let t = T.create sw in
      kept := Some t;
      Eio.Switch.on_release sw (fun () ->
          print "started: %b" (T.try_fork t (fun () -> print "runs?")));
      T.fork t (endless "the task"));
  let t = Option.get !kept in
  print "after its end: started: %b" (T.try_fork t (fun () -> print "runs?"));
  T.fork t (fun () -> print "runs?");
  let unused = ref None in
  run "it had no task" (fun sw -> unused := Some (T.create sw));
  print "after its end: started: %b"
    (T.try_fork (Option.get !unused) (fun () -> print "runs?"))
