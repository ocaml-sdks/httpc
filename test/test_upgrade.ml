open Httpc_test_support
(* Httpc.Client.upgrade on the virtual runner (Vrun): the request that asks
   to switch protocols, the connection handed over after the 101, in clear
   and over both kinds of TLS, and the answers that do not switch. *)

module C = Httpc.Client
module Client = C.Make (Vrun)

let print fmt = Printf.printf (fmt ^^ "\n%!")
let ( let* ) = Vrun.bind

let head_end s =
  let n = String.length s in
  let rec go i =
    if i + 4 > n then None
    else if String.sub s i 4 = "\r\n\r\n" then Some (i + 4)
    else go (i + 1)
  in
  go 0

let switch protocol =
  Printf.sprintf
    "HTTP/1.1 101 Switching Protocols\r\n\
     Upgrade: %s\r\n\
     Connection: Upgrade\r\n\
     \r\n"
    protocol

(* What the server received: the request's head, then the rest. *)
let heads = ref []

(* A server that, once it has the request's head, sends [answer] then
   [first]; after that, it sends back what it receives, in upper case. *)
let switching ?tls ?(answer = switch "websocket") ?(first = "") () =
  Vrun.hosts :=
    fun _ ->
      Vrun.Serve
        (fun () ->
          let received = Buffer.create 100 and switched = ref false in
          let rec s =
            lazy
              (Server.raw ?tls (fun data ->
                   let t = Lazy.force s in
                   if !switched then Server.send t (String.uppercase_ascii data)
                   else (
                     Buffer.add_string received data;
                     let r = Buffer.contents received in
                     match head_end r with
                     | None -> ()
                     | Some i
                       when not
                              (List.exists
                                 (fun l ->
                                   String.length l > 8
                                   && String.lowercase_ascii (String.sub l 0 8)
                                      = "upgrade:")
                                 (String.split_on_char '\n' (String.sub r 0 i)))
                       ->
                         (* Not asked to switch: an ordinary response. *)
                         heads := String.sub r 0 i :: !heads;
                         Buffer.clear received;
                         Server.send t
                           "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nplain"
                     | Some i ->
                         switched := true;
                         heads := String.sub r 0 i :: !heads;
                         Server.send t (answer ^ first);
                         let rest = String.sub r i (String.length r - i) in
                         if rest <> "" then
                           Server.send t (String.uppercase_ascii rest))))
          in
          Lazy.force s)

let test name ?(tls = C.No_tls) ?certificate ?(config = C.default_config) f =
  print "== %s" name;
  Vrun.reset ();
  heads := [];
  let last = ref 0 in
  let on_event (e : C.event) =
    match e.what with
    | `Closed _ | `Connect_failed _ | `Connect_timeout _ -> incr last
    | _ -> ()
  in
  let client = Client.create ~tls ?certificate ~config ~on_event () in
  (match Vrun.run (fun () -> f client) with
  | () -> ()
  | exception e -> print "the run failed: %s" (Printexc.to_string e));
  Vrun.settle ~d:100. ();
  List.iter
    (fun h ->
      print "  the server got:";
      List.iter
        (fun l -> if l <> "" then print "    %s" l)
        (String.split_on_char '\n'
           (String.concat "" (String.split_on_char '\r' h))))
    (List.rev !heads);
  Client.close client;
  Vrun.settle ~d:100. ();
  print "  sockets closed: %b, timers left: %d, opened: %d"
    (List.for_all (fun s -> s.Vrun.closed) !Vrun.sockets)
    (List.length !Vrun.timers) (Client.stats client).Httpc.Client.opened;
  if !last <> (Client.stats client).opened then print "  last events: %d" !last

let upgrade client ?read_timeout ?(meth = `GET)
    ?(headers = [ ("Sec-WebSocket-Version", "13") ]) ~protocol url =
  Client.upgrade client ?read_timeout ~headers ~protocol meth url

let show_error what e =
  print "%s: %s" what (C.error_to_string e);
  Vrun.return ()

(* Reads what the server sends, until it has [n] bytes. *)
let read_n u n =
  let b = Buffer.create 100 in
  let rec go () =
    if Buffer.length b >= n then Vrun.return (Ok (Buffer.contents b))
    else
      let* r = Client.Upgraded.read u in
      match r with
      | Ok (Some s) ->
          Buffer.add_string b s;
          go ()
      | Ok None -> Vrun.return (Ok (Buffer.contents b ^ " (the end)"))
      | Error e -> Vrun.return (Error e)
  in
  go ()

(* Writes [data], reads its echo, prints both. *)
let exchange u data =
  let* w = Client.Upgraded.write u data in
  match w with
  | Error e -> show_error "write" e
  | Ok () -> (
      let* r = read_n u (String.length data) in
      match r with
      | Ok s ->
          print "sent %s, got %s" data s;
          Vrun.return ()
      | Error e -> show_error "read" e)

let upgraded client ?headers url k =
  let* r = upgrade client ?headers ~protocol:"websocket" url in
  match r with
  | Error e -> show_error "upgrade" e
  | Ok (`Response resp) -> (
      let* body = Client.Body.to_string resp.body in
      match body with
      | Ok b ->
          print "no switch: %d %s" resp.status b;
          Vrun.return ()
      | Error e -> show_error "body" e)
  | Ok (`Upgraded u) ->
      print "switched: %s"
        (String.concat ", "
           (List.map (fun (n, v) -> n ^ ": " ^ v) (Client.Upgraded.headers u)));
      k u

let () =
  test "ws: the bytes both ways, the first ones with the 101" (fun client ->
      switching ~first:"hi" ();
      upgraded client "ws://example.test/chat" (fun u ->
          let* r = read_n u 2 in
          (match r with
          | Ok s -> print "first: %s" s
          | Error e -> print "first: %s" (C.error_to_string e));
          let* () = exchange u "hello" in
          let* () = exchange u "again" in
          print "pool: %d connection(s)" (Client.connections client);
          Client.Upgraded.close u;
          let* w = Client.Upgraded.write u "late" in
          (match w with
          | Ok () -> print "write after close: ok"
          | Error e -> print "write after close: %s" (C.error_to_string e));
          Vrun.return ()))

let () =
  test "the caller's Connection and Upgrade headers are replaced" (fun client ->
      switching ();
      upgraded client
        ~headers:[ ("Connection", "keep-alive"); ("upgrade", "h2c") ]
        "http://example.test/"
        (fun u ->
          Client.Upgraded.close u;
          Vrun.return ()))

let () =
  test "a session goes on, and requests to the host open their own"
    (fun client ->
      switching ();
      upgraded client "ws://example.test/chat" (fun u ->
          let* r = Client.send client `GET "http://example.test/plain" in
          let* () =
            match r with
            | Ok resp ->
                let* body = Client.Body.to_string resp.body in
                print "a plain request: %d %s" resp.status
                  (match body with Ok b -> b | Error e -> C.error_to_string e);
                Vrun.return ()
            | Error e ->
                print "a plain request: %s" (C.error_to_string e);
                Vrun.return ()
          in
          let* () = exchange u "still here" in
          Client.Upgraded.close u;
          Vrun.return ()))

let () =
  test "the server refuses: an ordinary response" (fun client ->
      switching
        ~answer:"HTTP/1.1 401 Unauthorized\r\nContent-Length: 7\r\n\r\nwho are"
        ();
      upgraded client "ws://example.test/chat" (fun _ -> Vrun.return ()))

let () =
  test "a 101 to another protocol" (fun client ->
      switching ~answer:(switch "h2c") ();
      upgraded client "ws://example.test/chat" (fun _ -> Vrun.return ()))

let () =
  test "a 101 that names no protocol" (fun client ->
      switching ~answer:"HTTP/1.1 101 Switching Protocols\r\n\r\n" ();
      upgraded client "ws://example.test/chat" (fun _ -> Vrun.return ()))

let () =
  test "the server closes: the end, then writes fail" (fun client ->
      switching ();
      upgraded client "ws://example.test/chat" (fun u ->
          let s = List.hd !Vrun.sockets in
          Server.close s.Vrun.server;
          let* r = Client.Upgraded.read u in
          (match r with
          | Ok None -> print "read: the end"
          | Ok (Some s) -> print "read: %S" s
          | Error e -> print "read: %s" (C.error_to_string e));
          let* w = Client.Upgraded.write u "late" in
          (match w with
          | Ok () -> print "write: ok"
          | Error e -> print "write: %s" (C.error_to_string e));
          Vrun.return ()))

let () =
  test "a protocol that is not a token" (fun client ->
      let* r = upgrade client ~protocol:"web socket" "ws://example.test/" in
      match r with Error e -> show_error "upgrade" e | Ok _ -> Vrun.return ())

let server_tls =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:[ "http/1.1" ] ())

let authenticator =
  X509.Authenticator.chain_of_trust
    ~time:(fun () -> Some (Ptime_clock.now ()))
    [ Certs.ca ]

let () =
  test "wss with ocaml-tls" ~tls:(Ocaml_tls authenticator) (fun client ->
      switching ~tls:server_tls ~first:"hi" ();
      upgraded client "wss://example.test/chat" (fun u ->
          let* r = read_n u 2 in
          (match r with
          | Ok s -> print "first: %s" s
          | Error e -> print "first: %s" (C.error_to_string e));
          let* () = exchange u "secret" in
          Client.Upgraded.close u;
          Vrun.settle ();
          print "close_notify: %b"
            (List.hd !Vrun.sockets).Vrun.server.Server.close_notify;
          Vrun.return ()))

let () =
  test "wss with the runner's TLS, HTTP/2 not offered" ~tls:Runner_tls
    (fun client ->
      switching ();
      upgraded client "wss://example.test/chat" (fun u ->
          print "the server's protocol: %s"
            (match Server.protocol (List.hd !Vrun.sockets).Vrun.server with
            | Some `Http1 -> "HTTP/1.1"
            | Some `Http2 -> "HTTP/2"
            | None -> "none");
          let* () = exchange u "runner" in
          Client.Upgraded.close u;
          Vrun.return ()))

let () =
  test "a quiet session: no read timeout"
    ~config:{ C.default_config with read_timeout = 1. } (fun client ->
      switching ();
      upgraded client "ws://example.test/chat" (fun u ->
          Vrun.after 5. (fun () ->
              Server.send (List.hd !Vrun.sockets).Vrun.server "late");
          let* r = Client.Upgraded.read u in
          (match r with
          | Ok (Some s) -> print "read at %gs: %s" (Vrun.now ()) s
          | Ok None -> print "read: the end"
          | Error e -> print "read: %s" (C.error_to_string e));
          Client.Upgraded.close u;
          Vrun.return ()))

let () =
  test "a read cancelled: the session goes on, and the next read gets the bytes"
    (fun client ->
      switching ();
      upgraded client "ws://example.test/chat" (fun u ->
          let p = Client.Upgraded.read u in
          Vrun.after 1. (fun () -> Vrun.cancel p);
          Vrun.after 3. (fun () ->
              Server.send (List.hd !Vrun.sockets).Vrun.server "kept");
          let* () =
            Vrun.catch
              (fun () ->
                let* _ = p in
                print "not cancelled?";
                Vrun.return ())
              (fun e ->
                print "first read: %s"
                  (match e with
                  | Vrun.Cancelled -> "cancelled"
                  | e -> Printexc.to_string e);
                Vrun.return ())
          in
          let* r = Client.Upgraded.read u in
          (match r with
          | Ok (Some s) -> print "next read at %gs: %s" (Vrun.now ()) s
          | Ok None -> print "next read: the end"
          | Error e -> print "next read: %s" (C.error_to_string e));
          let* () = exchange u "alive" in
          Client.Upgraded.close u;
          Vrun.return ()))

(* The connections of upgrades present the client's certificate too, and a
   server that refuses it fails the upgrade before anything is sent. *)
let () =
  List.iter
    (fun (label, certificate) ->
      test
        ("wss with ocaml-tls, to a server that asks for a certificate: " ^ label)
        ~tls:(Ocaml_tls authenticator) ?certificate (fun client ->
          switching ~tls:(Certs.asking [ "h2"; "http/1.1" ]) ();
          let* r =
            upgrade client ~protocol:"websocket" "wss://example.test/chat"
          in
          match r with
          | Error e ->
              print "upgrade: %s (sent: %b)" (C.error_to_string e) e.sent;
              Vrun.return ()
          | Ok (`Response resp) ->
              print "no switch: %d" resp.status;
              Vrun.return ()
          | Ok (`Upgraded u) ->
              let* () = exchange u "with a certificate" in
              Client.Upgraded.close u;
              Vrun.return ()))
    [
      ( "the right one",
        Some { C.chain = [ Certs.client_cert ]; key = Certs.client_key } );
      ("none", None);
    ]

(* The writes fail, as when the peer has reset the connection, but its last
   bytes are still to be read. *)
let () =
  List.iter
    (fun (how, read_first) ->
      test ("a write fails, then the server's last bytes, " ^ how)
        (fun client ->
          switching ();
          upgraded client "ws://example.test/chat" (fun u ->
              let socket = List.hd !Vrun.sockets in
              let read () =
                let* r = Client.Upgraded.read u in
                (match r with
                | Ok (Some s) -> print "read at %gs: %s" (Vrun.now ()) s
                | Ok None -> print "read at %gs: the end" (Vrun.now ())
                | Error e -> print "read: %s" (C.error_to_string e));
                Vrun.return ()
              in
              let wait d =
                Vrun.wait (fun k ->
                    Vrun.after d k;
                    ignore)
              in
              if read_first then Vrun.spawn () read;
              let* () = wait 0.1 in
              Vrun.break socket;
              let* w = Client.Upgraded.write u "lost" in
              print "write: %s"
                (match w with
                | Ok () -> "done"
                | Error e -> C.error_to_string e);
              Vrun.after 1. (fun () ->
                  Server.send socket.server "goodbye";
                  Server.close socket.server);
              let* () = if read_first then wait 2. else read () in
              read ())))
    [ ("to a read that waits", true); ("to a read made later", false) ]

(* Writes that wait on a server that reads nothing: the connection's close
   ends each of them, the one at the socket and the one queued behind. *)
let () =
  test "writes that wait, then close" (fun client ->
      switching ();
      upgraded client "ws://example.test/chat" (fun u ->
          let socket = List.hd !Vrun.sockets in
          Vrun.faults := [ (socket, Vrun.Stall) ];
          let write name =
            Vrun.spawn () (fun () ->
                let* w = Client.Upgraded.write u (String.make 100_000 'x') in
                print "write %s at %gs: %s" name (Vrun.now ())
                  (match w with
                  | Ok () -> "done"
                  | Error e -> C.error_to_string e);
                Vrun.return ())
          in
          write "first";
          write "second";
          Vrun.after 1. (fun () ->
              print "close at %gs" (Vrun.now ());
              Client.Upgraded.close u);
          Vrun.wait (fun k ->
              Vrun.after 2. k;
              ignore)))
