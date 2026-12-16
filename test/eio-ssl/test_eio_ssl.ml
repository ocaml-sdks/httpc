(* httpc-eio-ssl: OpenSSL as the client's TLS, against the test server
   behind ocaml-tls. HTTP/1.1 and HTTP/2, chosen by ALPN; the server's
   certificate checked: an unknown CA, and a name that the certificate
   does not give; and what closes a connection: a cancelled fibre, a
   timeout, the server in the middle of a response, an idle connection. *)

open Httpc_test_support
open Listener
module C = Httpc.Client
module H = Httpun

let fetch ?timeout client url =
  match
    Httpc_eio_ssl.send client ?timeout
      { meth = "GET"; url; headers = []; body = Empty }
  with
  | Error { reason = `Connect m; _ } ->
      (* OpenSSL's messages change between versions: the start only. *)
      let m = String.sub m 0 (min 4 (String.length m)) in
      Printf.sprintf "connect failed: %s..." m
  | Error e -> C.error_to_string e
  | Ok resp -> (
      match Httpc_eio_ssl.Body.to_string resp.body with
      | Ok body -> Printf.sprintf "%d %s" resp.status body
      | Error e -> "body: " ^ C.error_to_string e)

let () =
  let ca_file = Filename.temp_file "httpc" ".pem" in
  Out_channel.with_open_bin ca_file (fun oc ->
      output_string oc (X509.Certificate.encode_pem Certs.ca));
  at_exit (fun () -> Sys.remove ca_file);
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  let handler ~clock ~wake ~close reqd =
    match (H.Reqd.request reqd).target with
    | "/slow" ->
        Eio.Fiber.fork ~sw (fun () ->
            Eio.Time.sleep clock 1.;
            respond reqd `OK "slow";
            wake ())
    | "/cut" ->
        (* 7 bytes of 100, then the server closes. *)
        let body =
          H.Reqd.respond_with_streaming reqd
            (H.Response.create
               ~headers:(H.Headers.of_list [ ("Content-Length", "100") ])
               `OK)
        in
        H.Body.Writer.write_string body "partial";
        H.Body.Writer.flush body ignore;
        wake ();
        Eio.Fiber.fork ~sw (fun () ->
            Eio.Time.sleep clock 0.1;
            close ())
    | target -> respond reqd `OK ("HTTP/1.1, you asked for " ^ target)
  in
  let h2 ~wake ~silence reqd =
    if (H2.Reqd.request reqd).target = "/silent" then silence ()
    else
      (* Later, so that the requests are in progress at once. *)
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
  let server_tls alpn =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ Certs.cert ], Certs.key))
         ~alpn_protocols:alpn ())
  in
  let l1 = listen ~sw ~net ~clock ~tls:(server_tls [ "http/1.1" ]) handler in
  let l2 =
    listen ~sw ~net ~clock ~tls:(server_tls [ "h2"; "http/1.1" ]) ~h2 handler
  in
  let context = Httpc_eio_ssl.context ~ca_file () in
  let config =
    {
      Httpc_eio_ssl.default_config with
      idle_timeout = 2.;
      http2_idle_timeout = 2.;
    }
  in
  let client = Httpc_eio_ssl.create ~config ~context ~sw ~net ~clock () in
  let url (l : listener) host p =
    Printf.sprintf "https://%s:%d%s" host l.port p
  in
  print "== HTTP/1.1, one after the other";
  List.iter
    (fun p -> print "%s" (fetch client (url l1 "127.0.0.1" p)))
    [ "/a"; "/b" ];
  print "connections opened: %d" (Httpc_eio_ssl.opened client);
  print "== HTTP/2, four at once";
  Eio.Fiber.List.map
    (fun p -> fetch client (url l2 "127.0.0.1" p))
    [ "/1"; "/2"; "/3"; "/4" ]
  |> List.sort compare
  |> List.iter (print "%s");
  print "connections opened: %d" (Httpc_eio_ssl.opened client);
  print "== HTTP/2: a timeout, then no answer to the PING";
  let pinging =
    Httpc_eio_ssl.create
      ~config:{ config with ping_timeout = 0.5 }
      ~context ~sw ~net ~clock ()
  in
  List.iter
    (fun (timeout, p) ->
      print "%s" (fetch ?timeout pinging (url l2 "127.0.0.1" p)))
    [ (None, "/before"); (Some 0.3, "/silent"); (None, "/after") ];
  print "connections opened: %d, open: %d"
    (Httpc_eio_ssl.opened pinging)
    (Httpc_eio_ssl.connections pinging);
  Httpc_eio_ssl.close pinging;
  print "== a CA that the client does not know";
  let stranger = Httpc_eio_ssl.create ~sw ~net ~clock () in
  print "%s" (fetch stranger (url l1 "127.0.0.1" "/a"));
  print "== a name that the certificate does not give";
  print "%s" (fetch client (url l1 "localhost" "/a"));
  print "== a request cancelled with its fibre";
  Eio.Fiber.first
    (fun () -> print "%s" (fetch client (url l1 "127.0.0.1" "/slow")))
    (fun () ->
      Eio.Time.sleep clock 0.1;
      print "cancelled");
  print "%s" (fetch client (url l1 "127.0.0.1" "/after"));
  print "== a timeout";
  print "%s" (fetch ~timeout:0.1 client (url l1 "127.0.0.1" "/slow"));
  print "== the server closes in the middle of a response";
  print "%s" (fetch client (url l1 "127.0.0.1" "/cut"));
  print "%s" (fetch client (url l1 "127.0.0.1" "/after"));
  (* ocaml-tls gives no new ticket on a resumed connection, and a TLS 1.3
     session is offered once: every other connection is resumed. *)
  print "== sessions resumed, a connection for each request";
  let tickets = Tickets.server () in
  let l3 =
    listen ~sw ~net ~clock ~tls:tickets.config
      (fun ~clock:_ ~wake:_ ~close:_ reqd ->
        respond ~headers:[ ("Connection", "close") ] reqd `OK "once")
  in
  let resuming = Httpc_eio_ssl.create ~config ~context ~sw ~net ~clock () in
  List.iter
    (fun p -> print "%s" (fetch resuming (url l3 "127.0.0.1" p)))
    [ "/1"; "/2"; "/3"; "/4" ];
  print "connections: %d, resumed: %d" l3.accepted tickets.resumed;
  Httpc_eio_ssl.close resuming;
  print "== idle connections close";
  (* Both connections used just now: how long the steps above took, with
     idle connections closed after 2 s, doesn't matter. *)
  print "%s" (fetch client (url l1 "127.0.0.1" "/a"));
  print "%s" (fetch client (url l2 "127.0.0.1" "/1"));
  print "open: %d" (Httpc_eio_ssl.connections client);
  Eio.Time.sleep clock 2.5;
  print "open after 2.5 s: %d" (Httpc_eio_ssl.connections client);
  print "== through a proxy's tunnel, HTTP/1.1 and HTTP/2";
  let r = relay ~sw ~net in
  let proxied =
    Httpc_eio_ssl.create
      ~config:
        {
          config with
          proxy =
            Proxy
              {
                url = Printf.sprintf "http://127.0.0.1:%d" r.relay_port;
                no_proxy = "";
              };
        }
      ~context ~sw ~net ~clock ()
  in
  List.iter
    (fun (l, p) -> print "%s" (fetch proxied (url l "127.0.0.1" p)))
    [ (l1, "/a"); (l1, "/b"); (l2, "/1"); (l2, "/2") ];
  print "tunnels: %d, connections opened: %d" (List.length r.requests)
    (Httpc_eio_ssl.opened proxied);
  print "== through a proxy's tunnel, a name that the certificate does not give";
  print "%s" (fetch proxied (url l1 "localhost" "/a"));
  Httpc_eio_ssl.close proxied;
  print "== a server that never answers the handshake";
  (* The socket closes at the connect timeout, which the server sees. *)
  let silent =
    Eio.Net.listen ~sw ~backlog:4 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let silent_port =
    match Eio.Net.listening_addr silent with
    | `Tcp (_, port) -> port
    | _ -> assert false
  in
  let seen_close = ref false in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Net.accept_fork ~sw silent ~on_error:ignore (fun flow _ ->
          let b = Cstruct.create 4096 in
          let rec drain () =
            match Eio.Flow.single_read flow b with
            | _ -> drain ()
            | exception (End_of_file | Eio.Io _) -> seen_close := true
          in
          drain ());
      `Stop_daemon);
  let stalled =
    Httpc_eio_ssl.create
      ~config:{ config with connect_timeout = 0.5 }
      ~context ~sw ~net ~clock ()
  in
  print "%s"
    (fetch stalled (Printf.sprintf "https://127.0.0.1:%d/" silent_port));
  Eio.Time.sleep clock 0.5;
  print "the server saw the connection close: %b" !seen_close;
  Httpc_eio_ssl.close client;
  Httpc_eio_ssl.close stranger;
  (* The servers' connections would keep the switch open. *)
  exit 0
