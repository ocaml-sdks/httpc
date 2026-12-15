(* httpc-eio on real sockets: the test server (Server) behind a TCP
   listener on 127.0.0.1. Reuse, the cap per host, cancellation of a
   fibre, a timeout, idle connections, and ocaml-tls. *)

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

let listen ~sw ~net ~clock ?tls handler =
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
              Server.create ?tls (fun reqd -> handler ~clock ~wake reqd)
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
  print "== three requests, one after the other";
  List.iter (fun p -> fetch client (url p)) [ "/a"; "/b"; "/c" ];
  print "connections accepted: %d" l.accepted;

  print "== four at once, at most two connections";
  let capped =
    Httpc_eio.create
      ~config:{ config with max_connections = 2 }
      ~sw ~net ~clock ()
  in
  let before = l.accepted in
  Eio.Fiber.List.iter (fun p -> fetch capped (url p)) [ "/1"; "/2"; "/3"; "/4" ];
  print "connections accepted: %d" (l.accepted - before);

  print "== a request cancelled with its fibre";
  let before = l.accepted in
  Eio.Fiber.first
    (fun () -> fetch client (url "/slow"))
    (fun () ->
      Eio.Time.sleep clock 0.1;
      print "cancelled");
  fetch client (url "/after");
  print "connections accepted: %d (the cancelled one closed)"
    (l.accepted - before);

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
  fetch secure (Printf.sprintf "https://127.0.0.1:%d/a" ls.port);
  fetch secure (Printf.sprintf "https://127.0.0.1:%d/b" ls.port);
  print "connections accepted: %d" ls.accepted;
  Httpc_eio.close client;
  Httpc_eio.close capped;
  Httpc_eio.close secure;
  exit 0
