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

let () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  run_case ~net ~clock "eio ws" ~tls:false;
  run_case ~net ~clock "eio wss" ~tls:true
