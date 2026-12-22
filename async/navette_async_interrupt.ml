module Deferred = Async_kernel.Deferred
module Ivar = Async_kernel.Ivar

let ( >>= ) d f = Deferred.bind d ~f

let catch f h =
  Deferred.bind (Async_kernel.Monitor.try_with ~extract_exn:true f) ~f:(function
    | Ok v -> Deferred.return v
    | Error e -> h e)

(* Interrupts, for the runners of httpc and httpd. Async cannot cancel a deferred: [with_interrupt] runs its
   function in an execution context that carries an interrupt context,
   and every wait of the runner started in that context (and in the
   continuations bound in it) registers there, so that the interrupt can
   stop it. Background tasks and timers run without it: they serve other
   requests too. *)

type context = {
  mutable fired : bool;  (** Its interrupt is determined. *)
  waits : (int, context -> unit) Hashtbl.t;
      (** The waits in progress under it, nested contexts included, with
          the function that stops each. *)
  cleanups : (int, unit -> unit) Hashtbl.t;
      (** Finalizers registered by [protect] under this context. *)
  stopped : unit Ivar.t;
      (** A wait was stopped: the result is [`Interrupted]. *)
  parent : context option;
}

let key : context Core.Type_equal.Id.t =
  Core.Type_equal.Id.create ~name:"navette-async interrupt" (fun _ ->
      Core.Sexp.Atom "<interrupt>")

let current () = Async_kernel.Async_kernel_scheduler.find_local key
let outside f = Async_kernel.Async_kernel_scheduler.with_local key None ~f

let run_cleanups ctx =
  let fs = Hashtbl.fold (fun _ f l -> f :: l) ctx.cleanups [] in
  Hashtbl.clear ctx.cleanups;
  List.iter (fun f -> try f () with _ -> ()) fs

let fire ctx =
  ctx.fired <- true;
  let stops = Hashtbl.fold (fun _ stop l -> stop :: l) ctx.waits [] in
  List.iter (fun stop -> stop ctx) stops

let with_interrupt ~interrupt f =
  let ctx =
    {
      fired = false;
      waits = Hashtbl.create 1;
      cleanups = Hashtbl.create 1;
      stopped = Ivar.create ();
      parent = current ();
    }
  in
  let result =
    Async_kernel.Monitor.try_with ~extract_exn:true (fun () ->
        Async_kernel.Async_kernel_scheduler.with_local key (Some ctx) ~f)
  in
  Deferred.upon
    (Deferred.choose
       [
         Deferred.choice interrupt (fun () -> true);
         Deferred.choice result (fun _ -> false);
       ])
    (fun fired -> if fired then fire ctx);
  (* [choose] takes the first of the determined: a [with_interrupt] nested
     in this one may be determined in the same cycle, with [`Interrupted]
     too. *)
  Deferred.choose
    [
      Deferred.choice (Ivar.read ctx.stopped) (fun () -> `Interrupted);
      Deferred.choice result (function Ok v -> `Ok v | Error e -> raise e);
    ]

let next_wait = ref 0

(* A wait under interrupt contexts: [chain] is its own and those around
   it, innermost first. Once [k] has given the result, the wait cannot be
   stopped; once stopped, [k] does nothing. *)
let wait_under chain register =
  let result = Ivar.create () in
  let state = ref `Pending in
  incr next_wait;
  let id = !next_wait in
  let forget () = List.iter (fun c -> Hashtbl.remove c.waits id) chain in
  let undo =
    register (fun v ->
        if !state = `Pending then (
          state := `Done;
          forget ();
          Ivar.fill_if_empty result v))
  in
  (* Stopped by the interrupt of [upto]: the contexts from the wait's own
     to [upto] end with [`Interrupted]. *)
  let stop upto =
    if !state = `Pending then (
      state := `Stopped;
      forget ();
      undo ();
      let rec signal = function
        | [] -> ()
        | c :: rest ->
            Ivar.fill_if_empty c.stopped ();
            run_cleanups c;
            if c != upto then signal rest
      in
      signal chain)
  in
  (if !state = `Pending then
     (* A wait that starts once an interrupt is determined stops at
        once. *)
     match List.rev (List.filter (fun c -> c.fired) chain) with
     | upto :: _ -> stop upto
     | [] -> List.iter (fun c -> Hashtbl.replace c.waits id stop) chain);
  Ivar.read result

let chain_of ctx =
  let rec go c = c :: (match c.parent with Some p -> go p | None -> []) in
  go ctx

let wait register =
  match current () with
  | None ->
      Deferred.create (fun result ->
          ignore (register (Ivar.fill_if_empty result) : unit -> unit))
  | Some ctx -> wait_under (chain_of ctx) register

let protect f ~finally =
  let once = ref false in
  let chain = match current () with None -> [] | Some ctx -> chain_of ctx in
  incr next_wait;
  let id = !next_wait in
  let run_finally () =
    if not !once then (
      once := true;
      List.iter (fun c -> Hashtbl.remove c.cleanups id) chain;
      finally ())
  in
  List.iter (fun c -> Hashtbl.replace c.cleanups id run_finally) chain;
  Async_kernel.Monitor.try_with ~extract_exn:true f >>= fun res ->
  run_finally ();
  match res with Ok v -> Deferred.return v | Error e -> raise e

let with_timeout ~timer d f =
  let stop = Ivar.create () in
  let cancel_timer = timer d (fun () -> Ivar.fill_if_empty stop ()) in
  (* [f]'s failure as a value: raised only if it comes before the timeout,
     it would otherwise reach the caller's monitor once it is gone. *)
  let work =
    with_interrupt ~interrupt:(Ivar.read stop) (fun () ->
        Async_kernel.Monitor.try_with ~extract_exn:true f)
  in
  Deferred.bind
    (Deferred.choose
       [
         Deferred.choice work (function
           | `Ok (Ok v) -> `Ok v
           | `Ok (Error e) -> raise e
           | `Interrupted -> `Timeout);
         Deferred.choice (Ivar.read stop) (fun () -> `Timeout);
       ])
    ~f:(fun res ->
      cancel_timer ();
      Ivar.fill_if_empty stop ();
      Deferred.return res)
