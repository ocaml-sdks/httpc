(* Requests and handlers under [Eio.Cancel.protect], when the switch of the
   client or of the server is cancelled: they go on, with their timeouts, and
   the switch ends once they have. The others end at once, and what is idle
   does not hold the switch. *)

module C = Httpc.Client

let print fmt = Printf.printf (fmt ^^ "\n%!")

exception Boom

(* A wait that nothing ends would last for ever. *)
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
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let sleep = Eio.Time.sleep clock in
  let listen sw =
    let socket =
      Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
    in
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> (socket, Printf.sprintf "http://127.0.0.1:%d" port)
    | `Unix _ -> assert false
  in
  (* Runs [f] in a switch that fails after 0.2 s, or once [f] has started it,
     and says how the switch ended, and whether that was at once. *)
  let failing f =
    let failed = ref infinity in
    (match
       Eio.Switch.run (fun sw ->
           Eio.Fiber.fork ~sw (fun () ->
               sleep 0.2;
               failed := Eio.Time.now clock;
               raise Boom);
           f sw)
     with
    | () -> print "the switch returned"
    | exception Boom -> print "the switch failed"
    | exception e -> print "the switch: %s" (Printexc.to_string e));
    print "at once: %b" (Eio.Time.now clock -. !failed < 0.15)
  in
  let protect = Eio.Cancel.protect in
  let said label = function
    | Ok (r : string Httpc_eio.response_of) ->
        print "%s: %d %s" label r.status r.body
    | Error e -> print "%s: %s" label (C.error_to_string e)
  in
  Eio.Switch.run @@ fun outer ->
  let handler (req : Httpd_eio.request) =
    match req.target with
    | "/late" ->
        sleep 0.5;
        Httpd_eio.response 200 (String "late")
    | "/never" ->
        sleep 1000.;
        Httpd_eio.response 200 Empty
    | "/pieces" ->
        let left = ref 5 in
        Httpd_eio.response 200
          (Httpd_eio.stream (fun () ->
               decr left;
               sleep 0.1;
               if !left < 0 then None else Some "piece;"))
    | _ -> Httpd_eio.response 200 (String "ok")
  in
  let socket, base = listen outer in
  let server = Httpd_eio.create ~sw:outer ~clock handler in
  Eio.Fiber.fork_daemon ~sw:outer (fun () ->
      Httpd_eio.listen server socket;
      `Stop_daemon);
  let client ~protocols sw =
    Httpc_eio.create ~sw ~net ~clock
      ~config:{ C.default_config with protocols }
      ()
  in
  List.iter
    (fun (name, protocols) ->
      let client = client ~protocols in
      let get ?total_timeout c path =
        Httpc_eio.request c ?total_timeout `GET (base ^ path)
      in
      print "=== the client, %s" name;
      print "== a protected request goes on";
      failing (fun sw ->
          let c = client sw in
          protect (fun () -> said "request" (get c "/late")));
      print "== with its timeout";
      failing (fun sw ->
          let c = client sw in
          protect (fun () -> said "request" (get c ~total_timeout:0.5 "/never")));
      print "== and those that follow";
      failing (fun sw ->
          let c = client sw in
          protect (fun () ->
              said "first" (get c "/late");
              sleep 0.1;
              said "second" (get c "/");
              Httpc_eio.close c;
              said "closed" (get c "/")));
      print "== a client not used before";
      failing (fun sw ->
          let c = client sw in
          protect (fun () ->
              sleep 0.4;
              said "request" (get c "/")));
      print "== a body read piece by piece";
      failing (fun sw ->
          let c = client sw in
          protect (fun () ->
              match Httpc_eio.send c `GET (base ^ "/pieces") with
              | Error e -> print "send: %s" (C.error_to_string e)
              | Ok resp -> (
                  match Httpc_eio.Body.to_string resp.body with
                  | Ok s -> print "body: %s" s
                  | Error e -> print "body: %s" (C.error_to_string e))));
      print "== a request that is not protected";
      failing (fun sw ->
          let c = client sw in
          match get c "/never" with
          | r -> said "request" r
          | exception Eio.Cancel.Cancelled Boom -> print "cancelled");
      print "== an idle connection, and a body that nobody reads";
      failing (fun sw ->
          let c = client sw in
          said "request" (get c "/");
          match Httpc_eio.send c `GET (base ^ "/pieces") with
          | Ok resp -> print "send: %d" resp.status
          | Error e -> print "send: %s" (C.error_to_string e));
      print "== a switch that ends well";
      Eio.Switch.run (fun sw ->
          let c = client sw in
          said "request" (get c "/"));
      print "ended";
      print "== a request made from outside the switch, which ends";
      let kept = ref None in
      let answer =
        Eio.Switch.run (fun sw ->
            let c = client sw in
            kept := Some c;
            let answer =
              Eio.Fiber.fork_promise ~sw:outer (fun () -> get c "/never")
            in
            sleep 0.2;
            answer)
      in
      said "request" (Eio.Promise.await_exn answer);
      said "after" (get (Option.get !kept) "/");
      (* Idle client with zero open connections when its switch ends still
         fails cleanly with Client_closed rather than raising Switch finished. *)
      let idle_client = Eio.Switch.run (fun sw -> client sw) in
      said "idle client after switch" (get idle_client "/");
      print "== a request made while the switch ends";
      List.iter
        (fun used ->
          Eio.Switch.run (fun sw ->
              let c = client sw in
              if used then said "request" (get c "/");
              Eio.Switch.on_release sw (fun () -> said "at the end" (get c "/"))))
        [ false; true ];
      print "== the switch does not keep a closed client";
      Eio.Switch.run (fun sw ->
          let freed = ref 0 in
          let open_and_close () =
            let c = client sw in
            Gc.finalise (fun _ -> incr freed) c;
            ignore (get c "/" : _ result);
            Httpc_eio.close c
          in
          for _ = 1 to 20 do
            open_and_close ()
          done;
          sleep 0.1;
          Gc.full_major ();
          Gc.full_major ();
          print "freed: %b" (!freed >= 18)))
    [ ("HTTP/1.1", [ `Http1 ]); ("HTTP/2", [ `Http2_cleartext ]) ];

  List.iter
    (fun (name, protocols) ->
      let c = client ~protocols outer in
      print "=== the server, %s" name;
      (* A request whose body ends after the switch has failed. *)
      let serve label wrap =
        print "== %s" label;
        let answer = ref None in
        failing (fun sw ->
            let socket, base = listen sw in
            let server =
              Httpd_eio.create ~sw ~clock (fun req ->
                  wrap (fun () ->
                      match Httpd_eio.Body.to_string req.body with
                      | Ok s ->
                          if s <> "" then print "the handler read: %s" s;
                          Httpd_eio.response 200 (String "read")
                      | Error e ->
                          print "the handler: %s"
                            (Httpd.Server.error_to_string e);
                          Httpd_eio.response 500 Empty
                      | exception (Eio.Cancel.Cancelled _ as e) ->
                          print "the handler is cancelled";
                          raise e))
            in
            (* An idle connection too. *)
            let idle = client ~protocols outer in
            Eio.Fiber.fork ~sw (fun () ->
                said "idle" (Httpc_eio.request idle `GET base));
            let pieces = ref [ "one;"; "two;"; "three" ] in
            let next () =
              match !pieces with
              | [] -> None
              | x :: rest ->
                  sleep 0.15;
                  pieces := rest;
                  Some x
            in
            answer :=
              Some
                (Eio.Fiber.fork_promise ~sw:outer (fun () ->
                     Httpc_eio.request c ~body:(Httpc_eio.stream next) `POST
                       base));
            Httpd_eio.listen server socket);
        (* It may have an answer or not, but it has an end. *)
        ignore (Eio.Promise.await_exn (Option.get !answer) : _ result)
      in
      serve "a protected handler reads its request" protect;
      serve "a handler that is not protected" (fun f -> f ()))
    [ ("HTTP/1.1", [ `Http1 ]); ("HTTP/2", [ `Http2_cleartext ]) ];
  exit 0
