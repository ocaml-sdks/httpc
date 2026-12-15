(* Happy_eyeballs on the virtual runner, with addresses that connect, fail
   or never answer, at given times. *)

module H = Httpc.Happy_eyeballs.Make (Vrun)

let print fmt = Printf.printf (fmt ^^ "\n%!")
let ( let* ) = Vrun.bind

type behaviour =
  | Connect of float
  | Fail of float
  | Hang
  | Stubborn of float  (** connects, even if cancelled *)

let attempt (name, behaviour) ~on_cancel =
  print "%4.2fs: try %s" (Vrun.now ()) name;
  let p =
    Vrun.wait (fun k ->
        let after d v = Vrun.after d (fun () -> k v) in
        (match behaviour with
        | Connect d | Stubborn d -> after d (Ok name)
        | Fail d -> after d (Error (Failure (name ^ " refused")))
        | Hang -> ());
        ignore)
  in
  (match behaviour with
  | Stubborn _ -> ()
  | _ ->
      on_cancel (fun () ->
          print "%4.2fs: cancel %s" (Vrun.now ()) name;
          Vrun.cancel p));
  Vrun.bind p (function Ok s -> Vrun.return s | Error e -> Vrun.fail e)

let close name = print "%4.2fs: close %s, too late" (Vrun.now ()) name

let test name ?cancel_after addresses =
  print "== %s" name;
  Vrun.reset ();
  Vrun.run (fun () ->
      let p = H.connect () ~attempt ~close addresses in
      Option.iter (fun d -> Vrun.after d (fun () -> Vrun.cancel p)) cancel_after;
      let* r =
        Vrun.catch
          (fun () -> Vrun.bind p (fun r -> Vrun.return (Some r)))
          (function Vrun.Cancelled -> Vrun.return None | e -> Vrun.fail e)
      in
      (match r with
      | Some (Ok s) -> print "%4.2fs: connected to %s" (Vrun.now ()) s
      | Some (Error es) ->
          print "%4.2fs: failed: %s" (Vrun.now ())
            (String.concat ", " (List.map Printexc.to_string es))
      | None -> print "%4.2fs: cancelled" (Vrun.now ()));
      Vrun.return ());
  Vrun.settle ~d:10. ();
  if !Vrun.timers <> [] then print "timers left: %d" (List.length !Vrun.timers)

let () =
  test "the first connects at once" [ ("A", Connect 0.1); ("B", Connect 0.1) ];
  test "the first does not answer: the second, 250 ms later"
    [ ("A", Hang); ("B", Connect 0.1) ];
  test "the first fails: the second at once"
    [ ("A", Fail 0.1); ("B", Connect 0.1) ];
  test "three, the first two do not answer"
    [ ("A", Hang); ("B", Hang); ("C", Connect 0.05) ];
  test "the first answers after the second started, and wins"
    [ ("A", Connect 0.3); ("B", Connect 0.2) ];
  test "all fail" [ ("A", Fail 0.1); ("B", Fail 0.5); ("C", Fail 0.1) ];
  test "no address" [];
  test "a loser that connects all the same is closed"
    [ ("A", Stubborn 1.); ("B", Connect 0.1) ];
  test "cancelled by the caller" ~cancel_after:0.4 [ ("A", Hang); ("B", Hang) ]

let () =
  print "== interleave";
  let addresses = [ "6a"; "6b"; "6c"; "4a"; "4b" ] in
  let is_ipv6 a = a.[0] = '6' in
  print "%s"
    (String.concat " " (Httpc.Happy_eyeballs.interleave ~is_ipv6 addresses));
  print "%s"
    (String.concat " "
       (Httpc.Happy_eyeballs.interleave ~is_ipv6 [ "4a"; "6a"; "6b"; "4b" ]))
