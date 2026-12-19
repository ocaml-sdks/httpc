(* Real-socket full-duplex WebSocket integration test on Lwt (ws:// and wss://). *)

open Httpc_test_support
module C = Httpc.Client
module Ws_client = Navette_ws.Client.Make (Httpc_lwt)
module Ws_server = Navette_ws.Server.Make (Httpd_lwt)

let ( let* ) = Lwt.bind
let print fmt = Printf.printf (fmt ^^ "\n%!")

let server_tls () =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:[ "http/1.1" ] ())

let ws_handler req =
  Lwt.return
    (Ws_server.upgrade
       ~select_protocol:(fun ps ->
         if List.mem "realtime.v1" ps then Some "realtime.v1" else None)
       req
       (fun ws ->
         let rec loop () =
           let* r = Ws_server.receive ws in
           match r with
           | Ok (Some (Text s)) ->
               let* _ = Ws_server.send_text ws ("srv:" ^ s) in
               loop ()
           | Ok (Some (Binary b)) ->
               let* _ = Ws_server.send_binary ws b in
               loop ()
           | Ok None | Error _ -> Lwt.return ()
         in
         loop ()))

let run_case label ~tls =
  print "== %s" label;
  let srv_tls = if tls then Some (server_tls ()) else None in
  let server = Httpd_lwt.create ?tls:srv_tls ws_handler in
  let sock = Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.setsockopt sock Unix.SO_REUSEADDR true;
  let* () = Lwt_unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
  Lwt_unix.listen sock 16;
  let port =
    match Lwt_unix.getsockname sock with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> assert false
  in
  let listening = Httpd_lwt.listen server sock in
  Lwt.finalize
    (fun () ->
      let authenticator =
        X509.Authenticator.chain_of_trust
          ~time:(fun () -> Some (Ptime_clock.now ()))
          [ Certs.ca ]
      in
      let cli_tls = if tls then C.Ocaml_tls authenticator else C.No_tls in
      let client = Httpc_lwt.create ~tls:cli_tls () in
      let scheme = if tls then "wss" else "ws" in
      let url = Printf.sprintf "%s://127.0.0.1:%d/ws" scheme port in
      let pongs = ref 0 in
      let* r =
        Ws_client.connect client ~protocols:[ "realtime.v1" ]
          ~on_pong:(fun _ -> incr pongs)
          url
      in
      let* () =
        match r with
        | Ok (`Connected ws) ->
            let n = 40 in
            let received = ref [] in
            let sender () =
              let rec go i =
                if i > n then
                  let* _ =
                    Ws_client.send_binary ws (String.make 32768 '\xab')
                  in
                  let* _ = Ws_client.send_close ~code:1000 ~reason:"bye" ws in
                  Lwt.return ()
                else
                  let* () =
                    if i mod 10 = 0 then
                      let* _ = Ws_client.ping ~payload:"p" ws in
                      Lwt.return ()
                    else Lwt.return ()
                  in
                  let* _ = Ws_client.send_text ws (Printf.sprintf "msg-%d" i) in
                  go (i + 1)
              in
              go 1
            in
            let receiver () =
              let rec loop () =
                let* r = Ws_client.receive ws in
                match r with
                | Ok (Some m) ->
                    received := m :: !received;
                    loop ()
                | Ok None -> Lwt.return ()
                | Error e ->
                    print "  recv err: %s" (Ws_client.error_to_string e);
                    Lwt.return ()
              in
              loop ()
            in
            let* () = Lwt.join [ sender (); receiver () ] in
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
              | None -> "none");
            Lwt.return ()
        | Ok (`Rejected resp) ->
            print "unexpected reject %d" resp.status;
            Httpc_lwt.Body.abort resp.body;
            Lwt.return ()
        | Error e ->
            print "connect err: %s" (Ws_client.error_to_string e);
            Lwt.return ()
      in
      Httpc_lwt.close client;
      Httpd_lwt.close server;
      listening)
    (fun () ->
      Lwt.catch (fun () -> Lwt_unix.close sock) (fun _ -> Lwt.return ()))

let () =
  Lwt_main.run
    (let* () = run_case "lwt ws" ~tls:false in
     run_case "lwt wss" ~tls:true)
