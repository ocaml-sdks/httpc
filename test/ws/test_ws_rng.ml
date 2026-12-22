(* navette-ws over a runner that sets no default generator, in a program
   where nothing else sets one: [connect] must set it itself. *)

module C = Httpc.Client
module Client = C.Make (Vrun)
module S = Httpd.Server.Make (Vrun)
module Ws_client = Navette_ws.Client.Make (Client)
module Ws_server = Navette_ws.Server.Make (S)

let ( let* ) = Vrun.bind
let return = Vrun.return
let print fmt = Printf.printf (fmt ^^ "\n%!")

let () =
  print "== connect without a default generator";
  Vrun.reset ();
  let srv =
    S.create () (fun req ->
        return
          (Ws_server.upgrade req (fun ws ->
               let* _ = Ws_server.send_text ws "hi" in
               let* _ = Ws_server.close ws in
               return ())))
  in
  (Vrun.hosts :=
     fun _ -> Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve srv sock)));
  Vrun.run (fun () ->
      let client =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with cleartext = C.Cleartext_anywhere }
          ()
      in
      let* r =
        Vrun.catch
          (fun () -> Ws_client.connect client "ws://rng.test/ws")
          (fun e ->
            print "  connect raised %s" (Printexc.to_string e);
            return (Error (`Handshake "raised")))
      in
      let* () =
        match r with
        | Ok (`Connected ws) ->
            let* m = Ws_client.receive ws in
            print "  connected, got %s"
              (match m with
              | Ok (Some (Navette_ws.Text s)) -> s
              | _ -> "something else");
            let* _ = Ws_client.close ws in
            return ()
        | Ok (`Rejected resp) ->
            print "  rejected %d" resp.status;
            return ()
        | Error e ->
            print "  error: %s" (Ws_client.error_to_string e);
            return ()
      in
      Client.close client;
      S.close srv;
      return ())
