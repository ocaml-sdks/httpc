(* Fuzzing Httpc.Happy_eyeballs:
   - Pure invariants on [is_local], [is_local_name], [interleave], and
     [refused_message].
   - Stateful RFC 8305 racing of [Make(Vrun).connect] and [connect_host] with
     fuzzed DNS delays/failures, attempt delays/outcomes (including
     un-cancellable late-connecting attempts), [local_only] SSRF filtering,
     and mid-flight caller cancellation.

   Invariants checked on every run:
   - No unhandled exception escapes and the run terminates cleanly.
   - With [local_only], no attempt is ever made to a non-local IP.
   - No socket is leaked or double-closed, even when an attempt succeeds after
     another wins or after caller cancellation.
   - No timer is left once settled.
   - Without caller cancellation: succeeds iff at least one eligible address
     succeeds. *)

module HE = Httpc.Happy_eyeballs
module Race = HE.Make (Vrun)

let current = ref ""

let abort fmt =
  Printf.ksprintf
    (fun m ->
      prerr_endline m;
      if !current <> "" then prerr_endline ("in " ^ !current);
      flush stderr;
      Unix.kill (Unix.getpid ()) Sys.sigabrt;
      exit 3)
    fmt

let ( let* ) = Vrun.bind
let return = Vrun.return

type spec = {
  id : int;
  family : [ `V6 | `V4 ];
  ip : Ipaddr.t option;
  delay : float;
  succeeds : bool;
  ignore_cancel : bool;
  sync : bool;
}

let addr_pool =
  [|
    (`V4, Some (Ipaddr.of_string_exn "127.0.0.1"));
    (`V4, Some (Ipaddr.of_string_exn "169.254.169.254"));
    (`V4, Some (Ipaddr.of_string_exn "93.184.216.34"));
    (`V4, Some (Ipaddr.of_string_exn "10.0.0.1"));
    (`V6, Some (Ipaddr.of_string_exn "::1"));
    (`V6, Some (Ipaddr.of_string_exn "fe80::1"));
    (`V6, Some (Ipaddr.of_string_exn "::ffff:127.0.0.1"));
    (`V6, Some (Ipaddr.of_string_exn "::ffff:169.254.169.254"));
    (`V6, Some (Ipaddr.of_string_exn "::ffff:8.8.8.8"));
    (`V6, Some (Ipaddr.of_string_exn "2001:db8::1"));
    (`V4, None);
    (`V6, None);
  |]

let check_pure input =
  (* 1. [is_local_name] case invariance on arbitrary input slice. *)
  let host = String.sub input 0 (min 64 (String.length input)) in
  if HE.is_local_name host <> HE.is_local_name (String.uppercase_ascii host)
  then abort "is_local_name not case-insensitive on %S" host;
  (* 2. IPv4 / IPv4-mapped IPv6 / bracketed IPv6 consistency from bytes. *)
  if String.length input >= 4 then (
    let a = Char.code input.[0]
    and b = Char.code input.[1]
    and c = Char.code input.[2]
    and d = Char.code input.[3] in
    let v4 = Ipaddr.V4.make a b c d in
    let l4 = HE.is_local (Ipaddr.V4 v4) in
    let mapped = Ipaddr.v6_of_v4 v4 in
    if HE.is_local (Ipaddr.V6 mapped) <> l4 then
      abort "is_local mismatch between %s and %s" (Ipaddr.V4.to_string v4)
        (Ipaddr.V6.to_string mapped);
    if HE.is_local_name (Ipaddr.V4.to_string v4) <> l4 then
      abort "is_local_name mismatch on %s" (Ipaddr.V4.to_string v4);
    let s6 = Ipaddr.V6.to_string mapped in
    if HE.is_local_name s6 <> l4 || HE.is_local_name ("[" ^ s6 ^ "]") <> l4 then
      abort "is_local_name mismatch on %s" s6);
  (if String.length input >= 16 then
     let s = String.sub input 0 16 in
     let v6 = Ipaddr.V6.of_octets_exn s in
     let l6 = HE.is_local (Ipaddr.V6 v6) in
     let str = Ipaddr.V6.to_string v6 in
     if HE.is_local_name str <> l6 || HE.is_local_name ("[" ^ str ^ "]") <> l6
     then abort "is_local_name mismatch on v6 %s" str);
  (* 3. [interleave] invariants on list derived from input bytes. *)
  let n = min 20 (String.length input) in
  let xs = List.init n (fun i -> (i, Char.code input.[i] land 1 <> 0)) in
  let out = HE.interleave ~is_ipv6:snd xs in
  if List.length out <> n then abort "interleave changed length";
  if List.sort compare out <> List.sort compare xs then
    abort "interleave changed multiset";
  let filter_fam b l = List.filter (fun x -> snd x = b) l in
  if filter_fam true out <> filter_fam true xs then
    abort "interleave reordered IPv6 addresses";
  if filter_fam false out <> filter_fam false xs then
    abort "interleave reordered IPv4 addresses";
  match (xs, out) with
  | (_, f1) :: _, (_, f2) :: _ when f1 <> f2 ->
      abort "interleave changed starting family"
  | _ -> ()

let parse_specs input =
  let n = String.length input in
  let count = min 12 ((n - 3) / 3) in
  List.init count (fun i ->
      let off = 3 + (i * 3) in
      let b0 = Char.code input.[off]
      and b1 = Char.code input.[off + 1]
      and b2 = Char.code input.[off + 2] in
      let family, ip = addr_pool.(b0 mod Array.length addr_pool) in
      {
        id = i;
        family;
        ip;
        delay = float_of_int b1 /. 255.;
        succeeds = b2 land 1 <> 0;
        ignore_cancel = b2 land 2 <> 0;
        sync = b2 land 4 <> 0;
      })

let check_race input =
  let flags = Char.code input.[0] in
  let local_only = flags land 1 <> 0 in
  let use_host = flags land 2 <> 0 in
  let cancel_caller = flags land 4 <> 0 in
  let v6_fails_dns = flags land 8 <> 0 in
  let v4_fails_dns = flags land 16 <> 0 in
  let cancel_at = float_of_int ((flags lsr 5) land 7) *. 0.08 in
  let v6_dns_delay = float_of_int (Char.code input.[1]) /. 255. in
  let v4_dns_delay = float_of_int (Char.code input.[2]) /. 255. in
  let specs = parse_specs input in
  Vrun.reset ();
  let sockets : (int, bool ref) Hashtbl.t = Hashtbl.create 16 in
  let next_sock = ref 0 in
  let open_count = ref 0 in
  let make_socket () =
    incr next_sock;
    let id = !next_sock in
    let closed = ref false in
    Hashtbl.add sockets id closed;
    incr open_count;
    id
  in
  let close_socket id =
    match Hashtbl.find_opt sockets id with
    | None -> abort "closed unknown socket %d" id
    | Some closed ->
        if !closed then abort "socket %d closed twice" id;
        closed := true;
        decr open_count
  in
  let attempt (s : spec) ~on_cancel =
    (if use_host && local_only then
       match s.ip with
       | Some ip when not (HE.is_local ip) ->
           abort "local_only attempted non-local address %s"
             (Ipaddr.to_string ip)
       | _ -> ());
    if s.sync then (
      on_cancel ignore;
      if s.succeeds then return (make_socket ())
      else Vrun.fail (Failure (Printf.sprintf "sync fail %d" s.id)))
    else
      let cancelled = ref false in
      let finish_fn = ref None in
      let stop_timer = ref ignore in
      on_cancel (fun () ->
          if not s.ignore_cancel then (
            cancelled := true;
            !stop_timer ();
            match !finish_fn with
            | Some k ->
                finish_fn := None;
                k (Error (Failure "cancelled"))
            | None -> ()));
      let* r =
        Vrun.wait (fun k ->
            if !cancelled then (
              k (Error (Failure "cancelled"));
              ignore)
            else (
              finish_fn := Some k;
              stop_timer :=
                Vrun.timer () s.delay (fun () ->
                    match !finish_fn with
                    | Some k ->
                        finish_fn := None;
                        if s.succeeds then k (Ok (make_socket ()))
                        else k (Error (Failure (Printf.sprintf "fail %d" s.id)))
                    | None -> ());
              fun () ->
                !stop_timer ();
                finish_fn := None))
      in
      match r with Ok sock -> return sock | Error e -> Vrun.fail e
  in
  let v6_specs = List.filter (fun s -> s.family = `V6) specs in
  let v4_specs = List.filter (fun s -> s.family = `V4) specs in
  let resolve fam =
    let delay, fails, addrs =
      match fam with
      | `V6 -> (v6_dns_delay, v6_fails_dns, v6_specs)
      | `V4 -> (v4_dns_delay, v4_fails_dns, v4_specs)
    in
    let* () =
      if delay = 0. then return ()
      else Vrun.wait (fun k -> Vrun.timer () delay (fun () -> k ()))
    in
    if fails then Vrun.fail (Failure "dns failed") else return addrs
  in
  let eligible_succeeds =
    if not use_host then List.exists (fun s -> s.succeeds) specs
    else
      let ok_list fails l =
        if fails then []
        else if not local_only then l
        else
          List.filter
            (fun s ->
              match s.ip with Some ip -> HE.is_local ip | None -> true)
            l
      in
      List.exists (fun s -> s.succeeds) (ok_list v6_fails_dns v6_specs)
      || List.exists (fun s -> s.succeeds) (ok_list v4_fails_dns v4_specs)
  in
  let outcome = ref None in
  let main () =
    let p =
      if use_host then (
        let* r =
          Race.connect_host () ~resolve
            ~ip:(fun s -> s.ip)
            ~local_only ~attempt ~close:close_socket ~message:Printexc.to_string
            "example.test"
        in
        (match r with
        | Ok sock ->
            close_socket sock;
            outcome := Some `Ok
        | Error msg ->
            if msg = "" then abort "empty error message";
            outcome := Some `Error);
        return ())
      else
        let ordered = HE.interleave ~is_ipv6:(fun s -> s.family = `V6) specs in
        let* r = Race.connect () ~attempt ~close:close_socket ordered in
        (match r with
        | Ok sock ->
            close_socket sock;
            outcome := Some `Ok
        | Error _ -> outcome := Some `Error);
        return ()
    in
    let stop_cancel =
      if cancel_caller then Vrun.timer () cancel_at (fun () -> Vrun.cancel p)
      else ignore
    in
    let* () =
      Vrun.catch
        (fun () -> p)
        (function
          | Vrun.Cancelled ->
              outcome := Some `Cancelled;
              return ()
          | e -> Vrun.fail e)
    in
    stop_cancel ();
    return ()
  in
  (match Vrun.run ~max_time:100. main with
  | () -> ()
  | exception e -> abort "run failed: %s" (Printexc.to_string e));
  (match Vrun.settle ~d:10. () with
  | () -> ()
  | exception e -> abort "settle failed: %s" (Printexc.to_string e));
  if !open_count <> 0 then abort "%d sockets left open" !open_count;
  if !Vrun.timers <> [] then abort "timers left after settle";
  if not cancel_caller then
    match (!outcome, eligible_succeeds) with
    | Some `Ok, true | Some `Error, false -> ()
    | Some `Ok, false -> abort "succeeded with no succeeding eligible address"
    | Some `Error, true -> abort "failed despite succeeding eligible address"
    | _ -> abort "unexpected outcome without cancellation"

let check input =
  if input <> "" then (
    check_pure input;
    if String.length input >= 3 then check_race input)

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [] -> check (In_channel.input_all stdin)
  | paths ->
      let files p =
        if Sys.is_directory p then
          List.map (Filename.concat p)
            (List.sort compare (Array.to_list (Sys.readdir p)))
        else [ p ]
      in
      List.iter
        (fun f ->
          current := f;
          check (In_channel.with_open_bin f In_channel.input_all))
        (List.concat_map files paths)
