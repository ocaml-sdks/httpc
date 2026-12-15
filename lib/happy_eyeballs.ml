let interleave ~is_ipv6 addresses =
  match addresses with
  | [] -> []
  | first :: _ ->
      let first_family, other =
        List.partition (fun a -> is_ipv6 a = is_ipv6 first) addresses
      in
      let rec merge a b =
        match (a, b) with
        | [], l | l, [] -> l
        | x :: a, y :: b -> x :: y :: merge a b
      in
      merge first_family other

let delay = 0.25

module Make (R : sig
  type 'a io

  val return : 'a -> 'a io
  val bind : 'a io -> ('a -> 'b io) -> 'b io
  val catch : (unit -> 'a io) -> (exn -> 'a io) -> 'a io
  val wait : (('a -> unit) -> unit -> unit) -> 'a io

  type scope

  val spawn : scope -> (unit -> unit io) -> unit
  val timer : scope -> float -> (unit -> unit) -> unit -> unit
end) =
struct
  let connect scope ?(delay = delay) ~attempt ~close addresses =
    R.wait (fun k ->
        let finished = ref false in
        let pending = ref addresses in
        let running = ref 0 in
        let errors = ref [] in
        (* The attempts in progress that can be stopped, by number. *)
        let cancels = Hashtbl.create 4 in
        let next = ref 0 in
        let cancel_timer = ref ignore in
        let stop_all () =
          !cancel_timer ();
          cancel_timer := ignore;
          let l = Hashtbl.fold (fun _ c l -> c :: l) cancels [] in
          Hashtbl.reset cancels;
          List.iter (fun c -> c ()) l
        in
        let finish r =
          if not !finished then (
            finished := true;
            stop_all ();
            k r)
        in
        let rec start_next () =
          !cancel_timer ();
          cancel_timer := ignore;
          if not !finished then
            match !pending with
            | [] -> if !running = 0 then finish (Error (List.rev !errors))
            | addr :: rest ->
                pending := rest;
                incr running;
                let id = !next in
                incr next;
                if rest <> [] then
                  cancel_timer := R.timer scope delay start_next;
                R.spawn scope (fun () ->
                    R.catch
                      (fun () ->
                        R.bind
                          (attempt addr ~on_cancel:(fun c ->
                               if !finished then c ()
                               else Hashtbl.replace cancels id c))
                          (fun socket ->
                            Hashtbl.remove cancels id;
                            decr running;
                            if !finished then close socket
                            else finish (Ok socket);
                            R.return ()))
                      (fun e ->
                        Hashtbl.remove cancels id;
                        decr running;
                        if not !finished then (
                          errors := e :: !errors;
                          start_next ());
                        R.return ()))
        in
        start_next ();
        fun () ->
          (* Cancelled: the attempts stop. *)
          finished := true;
          stop_all ())
end
