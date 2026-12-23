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

(* [connect_host]: each family's answer comes at a given time, or fails.
   Address names: 6x are IPv6 (::1), 4x IPv4 (127.0.0.1), rx not local
   (192.0.2.1). *)

type answer =
  | Answer of float * (string * behaviour) list
  | No_answer of float
  | Never

let test_host name ?(local_only = false) ?cancel_after ~v6 ~v4 () =
  print "== %s" name;
  Vrun.reset ();
  let resolve family =
    let answer, label =
      match family with `V6 -> (v6, "IPv6") | `V4 -> (v4, "IPv4")
    in
    Vrun.wait (fun k ->
        (match answer with
        | Answer (d, l) ->
            Vrun.after d (fun () ->
                print "%4.2fs: %s answer" (Vrun.now ()) label;
                k (Ok l))
        | Never -> ()
        | No_answer d ->
            Vrun.after d (fun () ->
                print "%4.2fs: %s query failed" (Vrun.now ()) label;
                k (Error (Failure "no such host"))));
        ignore)
    |> fun p ->
    Vrun.bind p (function Ok l -> Vrun.return l | Error e -> Vrun.fail e)
  in
  let ip (name, _) =
    Some
      (Ipaddr.of_string_exn
         (match name.[0] with
         | '6' -> "::1"
         | '4' -> "127.0.0.1"
         | _ -> "192.0.2.1"))
  in
  let message = function Failure m -> m | e -> Printexc.to_string e in
  Vrun.run (fun () ->
      let p =
        H.connect_host () ~resolve ~ip ~local_only ~attempt ~close ~message
          "host.test"
      in
      Option.iter (fun d -> Vrun.after d (fun () -> Vrun.cancel p)) cancel_after;
      let* r =
        Vrun.catch
          (fun () -> Vrun.bind p (fun r -> Vrun.return (Some r)))
          (function Vrun.Cancelled -> Vrun.return None | e -> Vrun.fail e)
      in
      (match r with
      | Some (Ok s) -> print "%4.2fs: connected to %s" (Vrun.now ()) s
      | Some (Error m) -> print "%4.2fs: failed: %s" (Vrun.now ()) m
      | None -> print "%4.2fs: cancelled" (Vrun.now ()));
      Vrun.return ());
  Vrun.settle ~d:10. ();
  if !Vrun.timers <> [] then print "timers left: %d" (List.length !Vrun.timers)

let () =
  test_host "IPv6 first: the attempts start with it, IPv4 joins"
    ~v6:(Answer (0.01, [ ("6a", Hang) ]))
    ~v4:(Answer (0.1, [ ("4a", Connect 0.05) ]))
    ();
  test_host "IPv4 first: a short wait for IPv6, which comes, and goes first"
    ~v6:(Answer (0.03, [ ("6a", Connect 0.05) ]))
    ~v4:(Answer (0.01, [ ("4a", Connect 0.01) ]))
    ();
  test_host "IPv4 first, IPv6 late: IPv4 starts after 50 ms, IPv6 joins ahead"
    ~v6:(Answer (0.2, [ ("6a", Connect 0.01); ("6b", Hang) ]))
    ~v4:(Answer (0.01, [ ("4a", Hang); ("4b", Hang) ]))
    ();
  test_host "the IPv6 query fails: IPv4 alone" ~v6:(No_answer 0.01)
    ~v4:(Answer (0.02, [ ("4a", Connect 0.01) ]))
    ();
  test_host "both queries fail" ~v6:(No_answer 0.01) ~v4:(No_answer 0.02) ();
  test_host "no address of either family"
    ~v6:(Answer (0.01, []))
    ~v4:(Answer (0.02, []))
    ();
  test_host "all the attempts fail: the last failure"
    ~v6:(Answer (0.01, [ ("6a", Fail 0.1) ]))
    ~v4:(Answer (0.02, [ ("4a", Fail 0.2) ]))
    ();
  test_host "local only: the other addresses are left out" ~local_only:true
    ~v6:(Answer (0.01, [ ("r6", Connect 0.01) ]))
    ~v4:(Answer (0.02, [ ("4a", Connect 0.01) ]))
    ();
  test_host "local only, none local: refused" ~local_only:true
    ~v6:(Answer (0.01, [ ("r6", Connect 0.01) ]))
    ~v4:(Answer (0.02, [ ("r4", Connect 0.01) ]))
    ();
  test_host "cancelled during the resolution" ~cancel_after:0.02
    ~v6:(Answer (0.1, [ ("6a", Connect 0.01) ]))
    ~v4:(Answer (0.1, [ ("4a", Connect 0.01) ]))
    ()

let () =
  print "== is_local";
  List.iter
    (fun a ->
      print "%s %b" a (Httpc.Happy_eyeballs.is_local (Ipaddr.of_string_exn a)))
    [
      "127.0.0.1";
      "127.1.2.3";
      "169.254.169.254";
      "10.0.0.1";
      "192.0.2.1";
      "::1";
      "fe80::1";
      "febf::1";
      "fec0::1";
      "::ffff:127.0.0.1";
      "::ffff:8.8.8.8";
      "2001:db8::1";
      "::";
    ];
  print "== is_mapped";
  List.iter
    (fun (host, a) ->
      print "%s for %s: %b" a host
        (Httpc.Happy_eyeballs.is_mapped ~host (Some (Ipaddr.of_string_exn a))))
    [
      ("127.0.0.1", "::ffff:127.0.0.1");
      ("example.test", "::ffff:192.0.2.1");
      ("example.test", "192.0.2.1");
      ("example.test", "2001:db8::1");
      ("::ffff:127.0.0.1", "::ffff:127.0.0.1");
    ];
  print "== is_local_name";
  List.iter
    (fun h -> print "%s %b" h (Httpc.Happy_eyeballs.is_local_name h))
    [
      "localhost";
      "LocalHost";
      "a.localhost";
      "localhost.example";
      "127.0.0.1";
      "[::1]";
      "::1";
      "169.254.169.254";
      "metadata.google.internal";
      "example.test";
    ]

let () =
  test_host "the IPv6 query hangs: IPv4 after 50 ms" ~v6:Never
    ~v4:(Answer (0.01, [ ("4a", Connect 0.01) ]))
    ();
  test_host "IPv6 fails at once, before the IPv4 answer, which then connects"
    ~v6:(Answer (0.01, [ ("6a", Fail 0.001) ]))
    ~v4:(Answer (0.03, [ ("4a", Connect 0.01) ]))
    ();
  test_host "the IPv6 query hangs, IPv4 fails: the wait ends with the caller's"
    ~cancel_after:5. ~v6:Never
    ~v4:(Answer (0.01, [ ("4a", Fail 0.1) ]))
    ()
