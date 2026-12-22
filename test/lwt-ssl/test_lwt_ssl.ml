(* Httpc_lwt_ssl: OpenSSL as the client's TLS, against the test server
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
      { meth = `GET; url; headers = []; body = Empty }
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
      Httpc_lwt_ssl.send c { meth = `GET; url; headers = []; body = Empty }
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
      Httpc_lwt_ssl.send client { meth = `GET; url; headers = []; body = Empty }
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
  let* () =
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
  in
  print "== large (>128 KiB) OpenSSL upload & iter_slices (HTTP/1.1 and HTTP/2)";
  let big = String.init 150_000 (fun i -> Char.chr (65 + (i mod 26))) in
  let h1_big ~wake:_ ~close:_ reqd =
    let rb = H.Reqd.request_body reqd in
    let buf = Buffer.create 150_000 in
    let rec drain () =
      H.Body.Reader.schedule_read rb
        ~on_eof:(fun () -> respond reqd `OK (Buffer.contents buf))
        ~on_read:(fun bs ~off ~len ->
          Buffer.add_string buf (Bigstringaf.substring bs ~off ~len);
          drain ())
    in
    drain ()
  in
  let h2_big ~wake ~silence:_ reqd =
    let rb = H2.Reqd.request_body reqd in
    let buf = Buffer.create 150_000 in
    let rec drain () =
      H2.Body.Reader.schedule_read rb
        ~on_eof:(fun () ->
          respond2 reqd `OK (Buffer.contents buf);
          wake ())
        ~on_read:(fun bs ~off ~len ->
          Buffer.add_string buf (Bigstringaf.substring bs ~off ~len);
          drain ())
    in
    drain ()
  in
  let* lbig1 = listen ~tls:(server_tls [ "http/1.1" ]) h1_big in
  let* lbig2 =
    listen ~tls:(server_tls [ "h2"; "http/1.1" ]) ~h2:h2_big h1_big
  in
  let c_big = Httpc_lwt_ssl.create ~config ~context () in
  let check_big label l =
    let* r =
      Httpc_lwt_ssl.with_response c_big
        {
          meth = `POST;
          url = url l "127.0.0.1" "/echo";
          headers = [];
          body = String big;
        }
        (fun resp ->
          let buf = Buffer.create 150_000 in
          let* res =
            Httpc_lwt_ssl.Body.iter_slices resp.body
              (fun { buf = b; off; len } ->
                Buffer.add_string buf (Bigstringaf.substring b ~off ~len))
          in
          Lwt.return (resp.status, res, Buffer.contents buf))
    in
    (match r with
    | Ok (st, Ok (), s) ->
        print "%s: %d len=%d match=%b" label st (String.length s) (s = big)
    | Ok (_, Error e, _) | Error e -> print "%s: %s" label (C.error_to_string e));
    Lwt.return ()
  in
  let* () = check_big "h1" lbig1 in
  let* () = check_big "h2" lbig2 in
  Httpc_lwt_ssl.close c_big;
  print "== through HTTP CONNECT and SOCKS5 proxies (HTTP/1.1 and HTTP/2)";
  let* p_http = connect_proxy () in
  let* sr = socks_relay () in
  let c_http =
    Httpc_lwt_ssl.create ~context
      ~config:
        {
          config with
          proxy =
            Proxy
              {
                url = Printf.sprintf "http://127.0.0.1:%d" p_http;
                no_proxy = "";
              };
        }
      ()
  in
  let c_socks =
    Httpc_lwt_ssl.create ~context
      ~config:
        {
          config with
          proxy =
            Proxy
              {
                url = Printf.sprintf "socks5://127.0.0.1:%d" sr.socks_port;
                no_proxy = "";
              };
        }
      ()
  in
  let* () = show c_http (url l1 "127.0.0.1" "/connect-h1") in
  let* () = show c_http (url l2 "127.0.0.1" "/connect-h2") in
  let* () = show c_socks (url l1 "127.0.0.1" "/socks-h1") in
  let* () = show c_socks (url l2 "127.0.0.1" "/socks-h2") in
  Httpc_lwt_ssl.close c_http;
  Httpc_lwt_ssl.close c_socks;
  Lwt.return ()

(* A blocking server of OpenSSL's, in a thread: [f] gets each connection's
   descriptor and TLS. *)
let ssl_server f =
  let ctx =
    Ssl.create_context (Ssl.SSLv23 [@alert "-deprecated"]) Ssl.Server_context
  in
  Ssl.use_certificate_from_string ctx
    (X509.Certificate.encode_pem Certs.cert)
    (X509.Private_key.encode_pem Certs.key);
  let sock = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 16;
  let rec accept () =
    let fd, _ = Unix.accept ~cloexec:true sock in
    Unix.setsockopt fd Unix.TCP_NODELAY true;
    (try
       let ssl = Ssl.embed_socket fd ctx in
       Ssl.accept ssl;
       f fd ssl
     with Ssl.Accept_error _ | Ssl.Read_error _ | Ssl.Write_error _ -> ());
    Unix.close fd;
    accept ()
  in
  ignore (Thread.create accept () : Thread.t);
  match Unix.getsockname sock with
  | Unix.ADDR_INET (_, p) -> p
  | _ -> assert false

let ssl_write ssl s =
  ignore (Ssl.write_substring ssl s 0 (String.length s) : int)

(* What OpenSSL reads until the end, and how it ends. *)
let ssl_read_all ssl =
  let buf = Bytes.create 4096 and all = Buffer.create 100 in
  let rec loop () =
    match Ssl.read ssl buf 0 4096 with
    | n ->
        Buffer.add_subbytes all buf 0 n;
        loop ()
    | exception Ssl.Read_error Ssl.Error_zero_return ->
        (Buffer.contents all, "close_notify")
    | exception Ssl.Read_error _ -> (Buffer.contents all, "no close_notify")
  in
  loop ()

(* A response whose last record is full, and then the end of TCP without
   TLS's, all there when the client reads. *)
let test_last_record context =
  print "== a response whose last TLS record is full, then TCP's end";
  let size = 3 * 16384 in
  let ready = Atomic.make false and sent = Atomic.make false in
  let wait flag =
    while not (Atomic.get flag) do
      Thread.delay 0.001
    done
  in
  let port =
    ssl_server (fun fd ssl ->
        ignore (Ssl.read ssl (Bytes.create 4096) 0 4096 : int);
        ssl_write ssl
          (Printf.sprintf "HTTP/1.1 200 OK\r\nContent-Length: %d\r\n\r\n" size);
        wait ready;
        ssl_write ssl (String.make size 'x');
        Unix.shutdown fd Unix.SHUTDOWN_SEND;
        Atomic.set sent true;
        ignore (ssl_read_all ssl : string * string))
  in
  let client = Httpc_lwt_ssl.create ~context () in
  let* r =
    Httpc_lwt_ssl.with_response client
      {
        meth = `GET;
        url = Printf.sprintf "https://127.0.0.1:%d/" port;
        headers = [];
        body = Empty;
      }
      (fun resp ->
        Atomic.set ready true;
        (* Blocks the thread that reads. *)
        wait sent;
        Httpc_lwt_ssl.Body.to_string resp.body)
  in
  (match r with
  | Ok (Ok s) -> print "%d bytes" (String.length s)
  | Ok (Error e) | Error e -> print "%s" (C.error_to_string e));
  Httpc_lwt_ssl.close client;
  Lwt.return ()

(* The output ends with close_notify and TCP's end, and the input goes
   on. *)
let test_shutdown_write context =
  print "== the output ends, the input goes on";
  let module R = Httpc_lwt_ssl.Runner in
  let seen = Atomic.make "" in
  let port =
    ssl_server (fun fd ssl ->
        let read, how = ssl_read_all ssl in
        let tcp_end = Unix.read fd (Bytes.create 1) 0 1 = 0 in
        Atomic.set seen
          (Printf.sprintf "the peer read %S, %s, TCP's end: %b" read how tcp_end);
        ssl_write ssl "bye")
  in
  let scope = { R.tls = Httpc_lwt_ssl.openssl context } in
  let host = "127.0.0.1" in
  let* s = R.connect scope ~host ~port ~local_only:true ~on_cancel:ignore in
  let* s, _ = R.start_tls scope s ~host ~port ~alpn:[] in
  let* () = R.write s [ "hello" ] in
  let* () = R.shutdown_write s in
  let buf = Bigstringaf.create 100 in
  let* n = R.read s buf ~off:0 ~len:100 in
  print "%s" (Atomic.get seen);
  print "it answered %S" (Bigstringaf.substring buf ~off:0 ~len:n);
  R.close s;
  Lwt.return ()

(* A body that lasts until the connection's end, which close_notify tells from
   a cut by someone on the path; one with a length, which needs none; and a
   connection that ends before any response. Only the cut body fails, and
   only it counts as a failure. *)
let test_cut context =
  print "== the connection's end, with and without close_notify";
  let port =
    ssl_server (fun _ ssl ->
        let buf = Bytes.create 4096 in
        let n = Ssl.read ssl buf 0 4096 in
        let path =
          List.nth (String.split_on_char ' ' (Bytes.sub_string buf 0 n)) 1
        in
        if path <> "/nothing" then
          ssl_write ssl
            (if path = "/length" then
               "HTTP/1.1 200 OK\r\n\
                Content-Length: 4\r\n\
                Connection: close\r\n\
                \r\n\
                some"
             else "HTTP/1.1 200 OK\r\n\r\nsome");
        if path = "/closed" then ignore (Ssl.close_notify ssl : bool))
  in
  let client = Httpc_lwt_ssl.create ~context () in
  let* () =
    Lwt_list.iter_s
      (fun path ->
        let* r =
          fetch client (Printf.sprintf "https://127.0.0.1:%d%s" port path)
        in
        let st = Httpc_lwt_ssl.stats client in
        print "%s: %s (failures %d)" path r st.failures;
        Lwt.return ())
      [ "/closed"; "/cut"; "/length"; "/nothing"; "/closed" ]
  in
  Httpc_lwt_ssl.close client;
  Lwt.return ()

let () =
  let ca_file = Filename.temp_file "httpc" ".pem" in
  at_exit (fun () -> Sys.remove ca_file);
  Out_channel.with_open_bin ca_file (fun oc ->
      output_string oc (X509.Certificate.encode_pem Certs.ca));
  Lwt_main.run
    (let* () = main ca_file in
     let context = Httpc_lwt_ssl.context ~ca_file () in
     let* () = test_last_record context in
     let* () = test_shutdown_write context in
     test_cut context);
  exit 0
