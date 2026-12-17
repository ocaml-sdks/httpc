(* httpc-lwt-ssl: OpenSSL as the client's TLS, against the test server
   behind ocaml-tls. HTTP/1.1 and HTTP/2, chosen by ALPN; the server's
   certificate checked: an unknown CA, and a name that the certificate
   does not give; and what closes a connection: a cancelled request, a
   timeout, the server in the middle of a response, an idle connection,
   a PING without an answer. *)

open Httpc_test_support
open Lwt_listener
module C = Httpc.Client
module H = Httpun

let fetch ?timeout client url =
  let* r =
    Httpc_lwt_ssl.send client ?timeout
      { meth = "GET"; url; headers = []; body = Empty }
  in
  match r with
  | Error { reason = `Connect m; _ } ->
      (* OpenSSL's messages change between versions: the start only. *)
      let m = String.sub m 0 (min 4 (String.length m)) in
      Lwt.return (Printf.sprintf "connect failed: %s..." m)
  | Error e -> Lwt.return (C.error_to_string e)
  | Ok resp -> (
      let* b = Httpc_lwt_ssl.Body.to_string resp.body in
      match b with
      | Ok body -> Lwt.return (Printf.sprintf "%d %s" resp.status body)
      | Error e -> Lwt.return ("body: " ^ C.error_to_string e))

let show ?timeout client url =
  let* line = fetch ?timeout client url in
  print "%s" line;
  Lwt.return ()

let main ca_file =
  let handler ~wake ~close reqd =
    match (H.Reqd.request reqd).target with
    | "/slow" ->
        Lwt.async (fun () ->
            let* () = Lwt_unix.sleep 1. in
            respond reqd `OK "slow";
            wake ();
            Lwt.return ())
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
        Lwt.async (fun () ->
            let* () = Lwt_unix.sleep 0.1 in
            close ();
            Lwt.return ())
    | target -> respond reqd `OK ("HTTP/1.1, you asked for " ^ target)
  in
  let h2 ~wake ~silence reqd =
    if (H2.Reqd.request reqd).target = "/silent" then silence ()
    else
      Lwt.async (fun () ->
          let* () = Lwt_unix.sleep 0.2 in
          respond2 reqd `OK
            ("HTTP/2, you asked for " ^ (H2.Reqd.request reqd).target);
          wake ();
          Lwt.return ())
  in
  let server_tls alpn =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ Certs.cert ], Certs.key))
         ~alpn_protocols:alpn ())
  in
  let* l1 = listen ~tls:(server_tls [ "http/1.1" ]) handler in
  let* l2 = listen ~tls:(server_tls [ "h2"; "http/1.1" ]) ~h2 handler in
  let context = Httpc_lwt_ssl.context ~ca_file () in
  let config =
    {
      Httpc.Client.default_config with
      idle_timeout = 2.;
      http2_idle_timeout = 2.;
    }
  in
  let client = Httpc_lwt_ssl.create ~config ~context () in
  let url (l : listener) host p =
    Printf.sprintf "https://%s:%d%s" host l.port p
  in
  print "== HTTP/1.1, one after the other";
  let* () = show client (url l1 "127.0.0.1" "/a") in
  let* () = show client (url l1 "127.0.0.1" "/b") in
  print "connections opened: %d" (Httpc_lwt_ssl.opened client);
  print "== HTTP/2, four at once";
  let* lines =
    Lwt_list.map_p
      (fun p -> fetch client (url l2 "127.0.0.1" p))
      [ "/1"; "/2"; "/3"; "/4" ]
  in
  List.iter (print "%s") (List.sort compare lines);
  print "connections opened: %d" (Httpc_lwt_ssl.opened client);
  print "== HTTP/2: a timeout, then no answer to the PING";
  let pinging =
    Httpc_lwt_ssl.create ~config:{ config with ping_timeout = 0.5 } ~context ()
  in
  let* () = show pinging (url l2 "127.0.0.1" "/before") in
  let* () = show ~timeout:0.3 pinging (url l2 "127.0.0.1" "/silent") in
  let* () = show pinging (url l2 "127.0.0.1" "/after") in
  print "connections opened: %d, open: %d"
    (Httpc_lwt_ssl.opened pinging)
    (Httpc_lwt_ssl.connections pinging);
  print "== a CA that the client does not know";
  let stranger = Httpc_lwt_ssl.create () in
  let* () = show stranger (url l1 "127.0.0.1" "/a") in
  print "== a name that the certificate does not give";
  let* () = show client (url l1 "localhost" "/a") in
  (* A context of one's own that does not verify the peer: httpc checks
     the result of OpenSSL's verification all the same. *)
  print "== a context of one's own that verifies nothing";
  let bare () =
    Ssl.create_context (Ssl.SSLv23 [@alert "-deprecated"]) Ssl.Client_context
  in
  let checked url ctx =
    let c = Httpc_lwt_ssl.create ~config ~context:ctx () in
    let* r =
      Httpc_lwt_ssl.send c { meth = "GET"; url; headers = []; body = Empty }
    in
    let* r =
      match r with
      | Error { reason = `Connect m; _ } ->
          let start = "TLS: the server's certificate: " in
          Lwt.return
            (if String.starts_with ~prefix:start m then start ^ "..."
             else "connect failed, otherwise: " ^ m)
      | Error e -> Lwt.return (Httpc.Client.error_to_string e)
      | Ok resp ->
          Httpc_lwt_ssl.Body.abort resp.body;
          Lwt.return (string_of_int resp.status)
    in
    Httpc_lwt_ssl.close c;
    Lwt.return r
  in
  let* r = checked (url l1 "127.0.0.1" "/a") (bare ()) in
  print "no CA certificates: %s" r;
  let with_ca = bare () in
  Ssl.load_verify_locations with_ca ca_file "";
  let* r = checked (url l1 "localhost" "/a") with_ca in
  print "the CA, another name: %s" r;
  let* r = checked (url l1 "127.0.0.1" "/a") with_ca in
  print "the CA, the right name: %s" r;
  let configured = bare () in
  Httpc_lwt_ssl.configure ~ca_file configured;
  let* r = checked (url l1 "127.0.0.1" "/a") configured in
  print "configured: %s" r;
  print "== a request cancelled with its promise";
  let* () =
    Lwt.pick
      [
        show client (url l1 "127.0.0.1" "/slow");
        (let* () = Lwt_unix.sleep 0.1 in
         print "cancelled";
         Lwt.return ());
      ]
  in
  let* () = show client (url l1 "127.0.0.1" "/after") in
  print "== a timeout";
  let* () = show ~timeout:0.1 client (url l1 "127.0.0.1" "/slow") in
  print "== the server closes in the middle of a response";
  let* () = show client (url l1 "127.0.0.1" "/cut") in
  let* () = show client (url l1 "127.0.0.1" "/after") in
  (* No session is resumed: the functions that resumption needs are not in
     a release of ocaml-ssl yet. *)
  print "== sessions not resumed, a connection for each request";
  let tickets = Tickets.server () in
  let* l3 =
    listen ~tls:tickets.config (fun ~wake:_ ~close:_ reqd ->
        respond ~headers:[ ("Connection", "close") ] reqd `OK "once")
  in
  let resuming = Httpc_lwt_ssl.create ~config ~context () in
  let* () =
    Lwt_list.iter_s
      (fun p -> show resuming (url l3 "127.0.0.1" p))
      [ "/1"; "/2"; "/3"; "/4" ]
  in
  print "connections: %d, resumed: %d" l3.accepted tickets.resumed;
  Httpc_lwt_ssl.close resuming;
  print "== idle connections close";
  (* Both connections used just now: how long the steps above took, with
     idle connections closed after 2 s, doesn't matter. *)
  let* () = show client (url l1 "127.0.0.1" "/a") in
  let* () = show client (url l2 "127.0.0.1" "/1") in
  print "open: %d" (Httpc_lwt_ssl.connections client);
  let* () = Lwt_unix.sleep 2.5 in
  print "open after 2.5 s: %d" (Httpc_lwt_ssl.connections client);
  List.iter Httpc_lwt_ssl.close [ client; pinging; stranger ];
  print "== client certificates";
  let h2_ok ~wake ~silence:_ reqd =
    H2.Reqd.respond_with_string reqd
      (H2.Response.create
         ~headers:(H2.Headers.of_list [ ("content-length", "6") ])
         `OK)
      "HTTP/2";
    wake ()
  in
  let ok ~wake:_ ~close:_ reqd = respond reqd `OK "HTTP/1.1" in
  let* asking1 = listen ~tls:(Certs.asking [ "http/1.1" ]) ok in
  let* asking2 = listen ~tls:(Certs.asking [ "h2"; "http/1.1" ]) ~h2:h2_ok ok in
  let right = { C.chain = [ Certs.client_cert ]; key = Certs.client_key }
  and wrong =
    { C.chain = [ Certs.other_client_cert ]; key = Certs.other_client_key }
  in
  let show_sent client url =
    let* r =
      Httpc_lwt_ssl.send client
        { meth = "GET"; url; headers = []; body = Empty }
    in
    match r with
    | Error ({ reason = `Connect m; _ } as e) ->
        (* OpenSSL's messages change between versions: the start, and
           whether they name the alert. *)
        print "connect failed: %s... (sent: %b, bad certificate: %b)"
          (String.sub m 0 (min 4 (String.length m)))
          e.sent
          (Str.string_match (Str.regexp ".*bad certificate") m 0);
        Lwt.return ()
    | Error e ->
        print "%s (sent: %b)" (C.error_to_string e) e.sent;
        Lwt.return ()
    | Ok resp -> (
        let* b = Httpc_lwt_ssl.Body.to_string resp.body in
        match b with
        | Ok body ->
            print "%d %s" resp.status body;
            Lwt.return ()
        | Error e ->
            print "body: %s" (C.error_to_string e);
            Lwt.return ())
  in
  Lwt_list.iter_s
    (fun (label, (l : listener)) ->
      Lwt_list.iter_s
        (fun (which, certificate) ->
          print "%s, %s:" label which;
          let context = Httpc_lwt_ssl.context ~ca_file ?certificate () in
          let c = Httpc_lwt_ssl.create ~config ~context () in
          let* () = show_sent c (url l "127.0.0.1" "/") in
          let* () = show_sent c (url l "127.0.0.1" "/") in
          Httpc_lwt_ssl.close c;
          Lwt.return ())
        [
          ("the right one", Some right);
          ("none", None);
          ("another CA's", Some wrong);
        ])
    [ ("HTTP/1.1, TLS 1.3", asking1); ("HTTP/2, TLS 1.3", asking2) ]

let () =
  let ca_file = Filename.temp_file "httpc" ".pem" in
  at_exit (fun () -> Sys.remove ca_file);
  Out_channel.with_open_bin ca_file (fun oc ->
      output_string oc (X509.Certificate.encode_pem Certs.ca));
  Lwt_main.run (main ca_file);
  exit 0
