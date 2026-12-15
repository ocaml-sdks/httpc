(* httpc-eio on real sockets: the test server (Server) behind a TCP
   listener on 127.0.0.1. Reuse, the cap per host, cancellation of a
   fibre, a timeout, idle connections, ocaml-tls, and HTTP/2. *)

open Httpc_test_support
module C = Httpc.Client
module H = Httpun

let print fmt = Printf.printf (fmt ^^ "\n%!")

let respond ?(headers = []) reqd status body =
  H.Reqd.respond_with_string reqd
    (H.Response.create
       ~headers:
         (H.Headers.of_list
            (("Content-Length", string_of_int (String.length body)) :: headers))
       status)
    body

(* A listener whose connections each get a Server. [handler] gets a
   function that wakes the writer, for responses made later. *)
type listener = { port : int; mutable accepted : int }

let listen ~sw ~net ~clock ?tls ?h2 handler =
  let socket =
    Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> port
    | _ -> assert false
  in
  let l = { port; accepted = 0 } in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec accept () =
        Eio.Net.accept_fork ~sw socket ~on_error:ignore (fun flow _ ->
            l.accepted <- l.accepted + 1;
            let changed = Eio.Condition.create () in
            let wake () = Eio.Condition.broadcast changed in
            let server =
              Server.create ?tls
                ?h2:(Option.map (fun h reqd -> h ~wake reqd) h2)
                (fun reqd -> handler ~clock ~wake reqd)
            in
            Eio.Fiber.both
              (fun () ->
                let buf = Cstruct.create 4096 in
                let rec read () =
                  match Eio.Flow.single_read flow buf with
                  | n ->
                      Server.input server (Cstruct.to_string ~len:n buf);
                      wake ();
                      read ()
                  | exception (End_of_file | Eio.Io _) ->
                      Server.input_eof server;
                      wake ()
                in
                read ())
              (fun () ->
                let rec write () =
                  if Server.has_output server then (
                    let data = Server.take server max_int in
                    (try Eio.Flow.copy_string data flow with Eio.Io _ -> ());
                    write ())
                  else if server.out_closed then
                    try Eio.Flow.shutdown flow `Send with Eio.Io _ -> ()
                  else (
                    Eio.Condition.await_no_mutex changed;
                    write ())
                in
                write ()));
        accept ()
      in
      accept ());
  l

let fetch ?timeout ?(label = "") client url =
  match
    Httpc_eio.send client ?timeout
      { meth = "GET"; url; headers = []; body = Empty }
  with
  | Error e -> print "%s%s" label (C.error_to_string e)
  | Ok resp -> (
      match Httpc_eio.Body.to_string resp.body with
      | Ok body -> print "%s%d %s" label resp.status body
      | Error e -> print "%sbody: %s" label (C.error_to_string e))

let config = { C.default_config with idle_timeout = 2. }

let () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  let handler ~clock ~wake reqd =
    match (H.Reqd.request reqd).target with
    | "/slow" ->
        Eio.Fiber.fork ~sw (fun () ->
            Eio.Time.sleep clock 1.;
            respond reqd `OK "slow";
            wake ())
    | target -> respond reqd `OK ("you asked for " ^ target)
  in
  let l =
    match listen ~sw ~net ~clock handler with
    | l -> l
    | exception Eio.Io (Eio.Net.E (Connection_failure _), _) ->
        print "cannot listen: skipped";
        exit 0
  in
  let url path = Printf.sprintf "http://127.0.0.1:%d%s" l.port path in
  let client = Httpc_eio.create ~config ~sw ~net ~clock () in
  (* [counted l clients f]: [f ()], then the connections the clients opened
     and those [l] accepted meanwhile, once [l] has caught up (its fibre
     may accept a connection after the requests are done). *)
  let counted ?(note = "") l clients f =
    let opened () =
      List.fold_left (fun n c -> n + Httpc_eio.opened c) 0 clients
    in
    let opened_before = opened () and accepted_before = l.accepted in
    f ();
    let opened = opened () - opened_before in
    let rec settle tries =
      if l.accepted - accepted_before < opened && tries > 0 then begin
        Eio.Time.sleep clock 0.01;
        settle (tries - 1)
      end
    in
    settle 500;
    print "connections opened: %d, accepted: %d%s" opened
      (l.accepted - accepted_before)
      note
  in
  print "== three requests, one after the other";
  counted l [ client ] (fun () ->
      List.iter (fun p -> fetch client (url p)) [ "/a"; "/b"; "/c" ]);

  print "== four at once, at most two connections";
  let capped =
    Httpc_eio.create
      ~config:{ config with max_connections = 2 }
      ~sw ~net ~clock ()
  in
  counted l [ capped ] (fun () ->
      Eio.Fiber.List.iter
        (fun p -> fetch capped (url p))
        [ "/1"; "/2"; "/3"; "/4" ]);

  print "== a request cancelled with its fibre";
  counted ~note:" (the cancelled one closed)" l [ client ] (fun () ->
      Eio.Fiber.first
        (fun () -> fetch client (url "/slow"))
        (fun () ->
          Eio.Time.sleep clock 0.1;
          print "cancelled");
      fetch client (url "/after"));

  print "== a timeout";
  fetch ~timeout:0.1 client (url "/slow");

  print "== idle connections close";
  fetch client (url "/idle");
  print "open: %d" (Httpc_eio.connections client);
  Eio.Time.sleep clock 2.5;
  print "open after 2.5 s: %d" (Httpc_eio.connections client);

  print "== https with ocaml-tls";
  let server_tls =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ Certs.cert ], Certs.key))
         ~alpn_protocols:[ "http/1.1" ] ())
  in
  let ls = listen ~sw ~net ~clock ~tls:server_tls handler in
  let authenticator =
    X509.Authenticator.chain_of_trust
      ~time:(fun () -> Some (Ptime_clock.now ()))
      [ Certs.ca ]
  in
  let secure =
    Httpc_eio.create
      ~config:{ config with tls = Ocaml_tls authenticator }
      ~sw ~net ~clock ()
  in
  (* The certificate names 127.0.0.1 too. *)
  counted ls [ secure ] (fun () ->
      fetch secure (Printf.sprintf "https://127.0.0.1:%d/a" ls.port);
      fetch secure (Printf.sprintf "https://127.0.0.1:%d/b" ls.port));
  print "== HTTP/2 over ocaml-tls: four at once";
  let server_tls2 =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ Certs.cert ], Certs.key))
         ~alpn_protocols:[ "h2"; "http/1.1" ] ())
  in
  let h2 ~wake reqd =
    (* The answer comes later, so that the four are in progress at once. *)
    Eio.Fiber.fork ~sw (fun () ->
        Eio.Time.sleep clock 0.2;
        let body = "HTTP/2, you asked for " ^ (H2.Reqd.request reqd).target in
        H2.Reqd.respond_with_string reqd
          (H2.Response.create
             ~headers:
               (H2.Headers.of_list
                  [ ("content-length", string_of_int (String.length body)) ])
             `OK)
          body;
        wake ())
  in
  let l2 = listen ~sw ~net ~clock ~tls:server_tls2 ~h2 handler in
  let secure2 =
    Httpc_eio.create
      ~config:{ config with tls = Ocaml_tls authenticator }
      ~sw ~net ~clock ()
  in
  counted l2 [ secure2 ] (fun () ->
      (* Sorted: they end at about the same time. *)
      Eio.Fiber.List.map
        (fun p ->
          match
            Httpc_eio.send secure2
              {
                meth = "GET";
                url = Printf.sprintf "https://127.0.0.1:%d%s" l2.port p;
                headers = [];
                body = Empty;
              }
          with
          | Error e -> C.error_to_string e
          | Ok resp -> (
              match Httpc_eio.Body.to_string resp.body with
              | Ok body -> Printf.sprintf "%d %s" resp.status body
              | Error e -> "body: " ^ C.error_to_string e))
        [ "/1"; "/2"; "/3"; "/4" ]
      |> List.sort compare
      |> List.iter (print "%s"));
  Httpc_eio.close client;
  Httpc_eio.close capped;
  Httpc_eio.close secure;
  Httpc_eio.close secure2;
  exit 0
