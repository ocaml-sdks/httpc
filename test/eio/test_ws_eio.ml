(* Real-socket full-duplex WebSocket integration test on Eio (ws:// and wss://). *)

open Httpc_test_support
module C = Httpc.Client
module Ws_client = Navette_ws.Client.Make (Httpc_eio)
module Ws_server = Navette_ws.Server.Make (Httpd_eio)

let print fmt = Printf.printf (fmt ^^ "\n%!")

let server_tls () =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:[ "http/1.1" ] ())

let ws_handler req =
  Ws_server.upgrade
    ~select_protocol:(fun ps ->
      if List.mem "realtime.v1" ps then Some "realtime.v1" else None)
    req
    (fun ws ->
      let rec loop () =
        match Ws_server.receive ws with
        | Ok (Some (Text s)) ->
            let _ = Ws_server.send_text ws ("srv:" ^ s) in
            loop ()
        | Ok (Some (Binary b)) ->
            let _ = Ws_server.send_binary ws b in
            loop ()
        | Ok None | Error _ -> ()
      in
      loop ())

let run_case ~net ~clock label ~tls =
  print "== %s" label;
  Eio.Switch.run @@ fun sw ->
  let srv_tls = if tls then Some (server_tls ()) else None in
  let server = Httpd_eio.create ?tls:srv_tls ~sw ~clock ws_handler in
  let sock =
    Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr sock with
    | `Tcp (_, p) -> p
    | _ -> assert false
  in
  let listen_done, set_done = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Httpd_eio.listen server sock;
      Eio.Promise.resolve set_done ());
  let authenticator =
    X509.Authenticator.chain_of_trust
      ~time:(fun () -> Some (Ptime_clock.now ()))
      [ Certs.ca ]
  in
  let cli_tls = if tls then C.Ocaml_tls authenticator else C.No_tls in
  let client = Httpc_eio.create ~sw ~net ~clock ~tls:cli_tls () in
  let scheme = if tls then "wss" else "ws" in
  let url = Printf.sprintf "%s://127.0.0.1:%d/ws" scheme port in
  let pongs = ref 0 in
  (match
     Ws_client.connect client ~protocols:[ "realtime.v1" ]
       ~on_pong:(fun _ -> incr pongs)
       url
   with
  | Ok (`Connected ws) ->
      let n = 40 in
      let received = ref [] in
      (* Full-duplex: one fiber sends 40 messages + pings while another receives. *)
      Eio.Fiber.both
        (fun () ->
          for i = 1 to n do
            if i mod 10 = 0 then ignore (Ws_client.ping ~payload:"p" ws);
            ignore (Ws_client.send_text ws (Printf.sprintf "msg-%d" i))
          done;
          ignore (Ws_client.send_binary ws (String.make 32768 '\xab'));
          ignore (Ws_client.send_close ~code:1000 ~reason:"bye" ws))
        (fun () ->
          let rec loop () =
            match Ws_client.receive ws with
            | Ok (Some m) ->
                received := m :: !received;
                loop ()
            | Ok None -> ()
            | Error e -> print "  recv err: %s" (Ws_client.error_to_string e)
          in
          loop ());
      let msgs = List.rev !received in
      let texts_ok =
        List.length msgs = n + 1
        && List.for_all
             (fun i ->
               List.nth msgs (i - 1)
               = Navette_ws.Text (Printf.sprintf "srv:msg-%d" i))
             (List.init n (fun i -> i + 1))
        && List.nth msgs n = Navette_ws.Binary (String.make 32768 '\xab')
      in
      print "proto=%s msgs_ok=%b pongs=%d close_code=%s"
        (Option.value (Ws_client.protocol ws) ~default:"none")
        texts_ok !pongs
        (match Ws_client.close_code ws with
        | Some c -> string_of_int c
        | None -> "none")
  | Ok (`Rejected resp) ->
      print "unexpected reject %d" resp.status;
      Httpc_eio.Body.abort resp.body
  | Error e -> print "connect err: %s" (Ws_client.error_to_string e));
  Httpc_eio.close client;
  Httpd_eio.close server;
  Eio.Promise.await listen_done

(* The time limits over real sockets: the closing handshake, a Close
   behind a full socket on either side, the keep-alive, and the end of a
   handler. *)
let run_timeouts ~net ~clock =
  print "== eio time limits";
  Eio.Switch.run @@ fun sw ->
  let flood_close, set_flood_close = Eio.Promise.create () in
  let flood ws =
    (* Writes until the client, which does not read, stops taking. *)
    let piece = String.make 65536 'x' in
    let rec loop () =
      match
        Eio.Time.with_timeout clock 0.5 (fun () ->
            Ok (Ws_server.send_binary ws piece))
      with
      | Ok (Ok ()) -> loop ()
      | _ -> ()
    in
    loop ();
    let t0 = Unix.gettimeofday () in
    let _ = Ws_server.close ws in
    Eio.Promise.resolve set_flood_close (Unix.gettimeofday () -. t0)
  in
  let handler (req : Httpd_eio.request) =
    Ws_server.upgrade
      ~config:{ Navette_ws.default_config with close_timeout = 0.2 } req
      (fun ws ->
        match req.target with
        | "/end" -> ignore (Ws_server.send_text ws "bye")
        | "/flood" -> flood ws
        | _ -> Eio.Fiber.await_cancel ())
  in
  let server = Httpd_eio.create ~sw ~clock handler in
  let sock =
    Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr sock with
    | `Tcp (_, p) -> p
    | _ -> assert false
  in
  let listen_done, set_done = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Httpd_eio.listen server sock;
      Eio.Promise.resolve set_done ());
  let client = Httpc_eio.create ~sw ~net ~clock ~tls:C.No_tls () in
  let connect ?ping_interval path =
    match
      Ws_client.connect client
        ~config:
          { Navette_ws.default_config with close_timeout = 0.2; ping_interval }
        (Printf.sprintf "ws://127.0.0.1:%d%s" port path)
    with
    | Ok (`Connected ws) -> ws
    | _ -> failwith "connect"
  in
  let timed f =
    let t0 = Unix.gettimeofday () in
    let r = f () in
    (r, Unix.gettimeofday () -. t0)
  in
  let show = function
    | Ok (Some _) -> "message"
    | Ok None -> "end"
    | Error e -> Ws_client.error_to_string e
  in
  (* A handler that returns closes with 1000. *)
  let ws = connect "/end" in
  let m = Ws_client.receive ws in
  let e = Ws_client.receive ws in
  print "  handler returns: %s, %s, code %s" (show m) (show e)
    (match Ws_client.close_code ws with
    | Some c -> string_of_int c
    | None -> "none");
  (* A server that never answers the Close. *)
  let ws = connect "/mute" in
  let r, d = timed (fun () -> Ws_client.close ws) in
  print "  close, no answer: %s, in time: %b"
    (match r with Ok () -> "ok" | Error e -> Ws_client.error_to_string e)
    (d >= 0.1 && d < 10.);
  (* Nor pings, while a receive waits. *)
  let ws = connect ~ping_interval:0.1 "/mute" in
  let r, d = timed (fun () -> Ws_client.receive ws) in
  print "  keep-alive, no answer: %s, in time: %b" (show r)
    (d >= 0.05 && d < 10.);
  (* A Close behind writes that the server does not read. *)
  let ws = connect "/mute" in
  let piece = String.make 65536 'x' in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec loop () =
        match Ws_client.send_binary ws piece with
        | Ok () -> loop ()
        | Error _ -> `Stop_daemon
      in
      loop ());
  Eio.Time.sleep clock 0.5;
  let _, d = timed (fun () -> Ws_client.close ws) in
  print "  client's close behind a full socket returned in time: %b" (d < 10.);
  Ws_client.abort ws;
  (* The server's, behind writes that the client does not read. *)
  let ws = connect "/flood" in
  print "  server's close behind a full socket returned in time: %b"
    (match
       Eio.Time.with_timeout clock 30. (fun () ->
           Ok (Eio.Promise.await flood_close))
     with
    | Ok d -> d < 10.
    | Error `Timeout -> false);
  Ws_client.abort ws;
  Httpc_eio.close client;
  Httpd_eio.close server;
  Eio.Promise.await listen_done

let () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  run_case ~net ~clock "eio ws" ~tls:false;
  run_case ~net ~clock "eio wss" ~tls:true;
  run_timeouts ~net ~clock
