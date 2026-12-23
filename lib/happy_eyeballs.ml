let rec merge a b =
  match (a, b) with [], l | l, [] -> l | x :: a, y :: b -> x :: y :: merge a b

let interleave ~is_ipv6 addresses =
  match addresses with
  | [] -> []
  | first :: _ ->
      let first_family, other =
        List.partition (fun a -> is_ipv6 a = is_ipv6 first) addresses
      in
      merge first_family other

let delay = 0.25
let resolution_delay = 0.05
let link6 = Ipaddr.V6.Prefix.of_string_exn "fe80::/10"

let rec is_local = function
  | Ipaddr.V4 a -> Ipaddr.V4.Prefix.(mem a loopback || mem a link)
  | Ipaddr.V6 a -> (
      match Ipaddr.v4_of_v6 a with
      | Some a -> is_local (Ipaddr.V4 a)
      | None -> Ipaddr.V6.(compare a localhost = 0 || Prefix.mem a link6))

let is_mapped ~host = function
  | Some (Ipaddr.V6 a) ->
      Ipaddr.v4_of_v6 a <> None && not (String.contains host ':')
  | Some (Ipaddr.V4 _) | None -> false

let is_local_name host =
  let host = String.lowercase_ascii host in
  host = "localhost"
  || String.ends_with ~suffix:".localhost" host
     && String.length host > String.length ".localhost"
  ||
  let host =
    (* [::1] *)
    let n = String.length host in
    if n > 2 && host.[0] = '[' && host.[n - 1] = ']' then
      String.sub host 1 (n - 2)
    else host
  in
  match Ipaddr.of_string host with Ok a -> is_local a | Error _ -> false

let refused_suffix = ": refused in cleartext (http://)"

let refused_message host addresses =
  let addresses =
    List.fold_left
      (fun l a ->
        if List.exists (fun b -> Ipaddr.compare a b = 0) l then l else a :: l)
      [] addresses
    |> List.rev
  in
  Printf.sprintf "%s: not a local address (%s)%s" host
    (String.concat ", " (List.map Ipaddr.to_string addresses))
    refused_suffix

let is_refused_message m =
  let n = String.length m and k = String.length refused_suffix in
  n >= k && String.sub m (n - k) k = refused_suffix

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
          List.iter (fun c -> try c () with _ -> ()) l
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

  let connect_host scope ?(delay = delay) ?(resolution_delay = resolution_delay)
      ~resolve ~ip ~local_only ~attempt ~close ~message host =
    R.wait (fun k ->
        let finished = ref false in
        (* Each family's answer: [None] while its query runs. *)
        let v6 = ref None and v4 = ref None in
        let started = ref false in
        let pending = ref [] in
        let running = ref 0 in
        let errors = ref [] in
        let resolve_errors = ref [] in
        let refused = ref [] in
        let cancels = Hashtbl.create 4 in
        let next = ref 0 in
        (* The timer of the next attempt, or of the resolution delay. *)
        let timer = ref None in
        let cancel_timer () =
          Option.iter (fun c -> c ()) !timer;
          timer := None
        in
        let stop_all () =
          cancel_timer ();
          let l = Hashtbl.fold (fun _ c l -> c :: l) cancels [] in
          Hashtbl.reset cancels;
          List.iter (fun c -> try c () with _ -> ()) l
        in
        let finish r =
          if not !finished then (
            finished := true;
            stop_all ();
            k r)
        in
        let resolving () = !v6 = None || !v4 = None in
        let failure () =
          match (!errors, !refused, !resolve_errors) with
          | e :: _, _, _ -> message e
          | [], (_ :: _ as l), _ -> refused_message host (List.rev l)
          | [], [], e :: _ -> host ^ ": " ^ message e
          | [], [], [] -> host ^ ": no address"
        in
        let rec start_next () =
          cancel_timer ();
          if not !finished then
            match !pending with
            | [] ->
                (* Nothing left to try: the race ends once no query is in
                   progress, as the other family may still come. *)
                if !running = 0 && not (resolving ()) then
                  finish (Error (failure ()))
            | addr :: rest ->
                pending := rest;
                incr running;
                let id = !next in
                incr next;
                if rest <> [] || resolving () then
                  timer := Some (R.timer scope delay start_next);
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
        let start () =
          if not !started then (
            started := true;
            cancel_timer ();
            let get r = Option.value ~default:[] !r in
            pending := merge (get v6) (get v4);
            start_next ())
        in
        (* Once started, addresses that come later join those not tried
           yet, ahead of them. The next attempt starts at once if none runs,
           else after the delay. *)
        let arrived family addresses =
          let addresses =
            if not local_only then addresses
            else
              List.filter
                (fun a ->
                  match ip a with
                  | Some i when not (is_local i) ->
                      refused := i :: !refused;
                      false
                  | _ -> true)
                addresses
          in
          (match family with
          | `V6 -> v6 := Some addresses
          | `V4 -> v4 := Some addresses);
          if not !finished then
            if !started then (
              pending := merge addresses !pending;
              (* The timer runs while an answer may come: when it has gone
                 off, the delay since the last attempt is over. *)
              if !running = 0 || !timer = None then start_next ())
            else
              match (family, !v6) with
              | `V6, _ -> start ()
              | `V4, Some _ -> start ()
              | `V4, None ->
                  (* RFC 8305: a short wait for IPv6, which comes first. *)
                  timer := Some (R.timer scope resolution_delay start)
        in
        let query family =
          R.spawn scope (fun () ->
              R.catch
                (fun () ->
                  R.bind (resolve family) (fun addresses ->
                      arrived family addresses;
                      R.return ()))
                (fun e ->
                  resolve_errors := e :: !resolve_errors;
                  arrived family [];
                  R.return ()))
        in
        query `V6;
        query `V4;
        fun () ->
          finished := true;
          stop_all ())
end
