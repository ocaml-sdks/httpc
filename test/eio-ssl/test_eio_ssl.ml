(* Httpc_eio_ssl: OpenSSL as the client's TLS, against the test server
   behind ocaml-tls. HTTP/1.1 and HTTP/2, chosen by ALPN; the server's
   certificate checked: an unknown CA, and a name that the certificate
   does not give; and what closes a connection: a cancelled fibre, a
   timeout, the server in the middle of a response, an idle connection.
   Then servers that https must refuse (test/support/refusals.ml), served
   by OpenSSL, with both TLS libraries as the client's. *)

open Httpc_test_support
open Listener
module C = Httpc.Client
module H = Httpun

let fetch ?timeout client url =
  match
    Httpc_eio_ssl.send client ?timeout
      { meth = `GET; url; headers = []; body = Empty }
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

let backend = Option.value ~default:"" (Sys.getenv_opt "EIO_BACKEND")

(* On Eio's default backend, and on eio_posix. *)
let on_backends f =
  List.iter
    (fun (name, b) ->
      print "%s:" name;
      Unix.putenv "EIO_BACKEND" b;
      Eio_main.run f)
    [ ("the default backend", backend); ("eio_posix", "posix") ];
  Unix.putenv "EIO_BACKEND" backend

(* A read of a body given up, which closes the connection, and files
   opened at once: one takes the socket's descriptor, before the client's
   reading task has run again. It must not read the file, whose offset
   would then move. *)
let test_descriptor context (env : Eio_unix.Stdenv.base) =
  Eio.Switch.run @@ fun sw ->
  let clock = env#clock in
  let port =
    ssl_server (fun _ ssl ->
        ignore (Ssl.read ssl (Bytes.create 4096) 0 4096 : int);
        ssl_write ssl "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\nabc";
        ignore (ssl_read_all ssl : string * string))
  in
  let client = Httpc_eio_ssl.create ~context ~sw ~net:env#net ~clock () in
  let file = Sys.executable_name in
  let moved = ref 0 in
  for i = 0 to 23 do
    ignore
      (Httpc_eio_ssl.with_response client
         {
           meth = `GET;
           url = Printf.sprintf "https://127.0.0.1:%d/" port;
           headers = [];
           body = Empty;
         }
         (fun resp ->
           ignore (Httpc_eio_ssl.Body.next resp.body);
           ignore
             (Eio.Time.with_timeout clock 0.005 (fun () ->
                  Ok (Httpc_eio_ssl.Body.next resp.body)))));
    for _ = 1 to i mod 4 do
      Eio.Fiber.yield ()
    done;
    let fds =
      List.init 3 (fun _ ->
          Unix.openfile file [ Unix.O_RDONLY; Unix.O_CLOEXEC ] 0)
    in
    Eio.Time.sleep clock 0.005;
    List.iter
      (fun fd ->
        if Unix.lseek fd 0 Unix.SEEK_CUR <> 0 then incr moved;
        Unix.close fd)
      fds
  done;
  print "files read by the client: %d" !moved;
  Httpc_eio_ssl.close client

(* The output ends with close_notify and TCP's end, and the input goes
   on. *)
let test_shutdown_write context (env : Eio_unix.Stdenv.base) =
  Eio.Switch.run @@ fun sw ->
  let module R = Httpc_eio_ssl.Runner in
  let seen = Atomic.make "" in
  let port =
    ssl_server (fun fd ssl ->
        let read, how = ssl_read_all ssl in
        let tcp_end = Unix.read fd (Bytes.create 1) 0 1 = 0 in
        Atomic.set seen
          (Printf.sprintf "the peer read %S, %s, TCP's end: %b" read how tcp_end);
        ssl_write ssl "bye")
  in
  let scope =
    {
      R.sw;
      net = (env#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t);
      clock = (env#clock :> float Eio.Time.clock_ty Eio.Resource.t);
      tls = Httpc_eio_ssl.openssl context;
    }
  in
  let host = "127.0.0.1" in
  let s = R.connect scope ~host ~port ~local_only:true ~on_cancel:ignore in
  let s, _ = R.start_tls scope s ~host ~port ~alpn:[] in
  R.write s [ "hello" ];
  R.shutdown_write s;
  let buf = Bigstringaf.create 100 in
  let n = R.read s buf ~off:0 ~len:100 in
  print "%s" (Atomic.get seen);
  print "it answered %S" (Bigstringaf.substring buf ~off:0 ~len:n);
  R.close s

(* A body that lasts until the connection's end, which close_notify tells from
   a cut by someone on the path; and one with a length, which needs none. The
   last request shows that the cuts leave no error behind for the next
   connections. *)
let test_cut context (env : Eio_unix.Stdenv.base) =
  Eio.Switch.run @@ fun sw ->
  let port =
    ssl_server (fun _ ssl ->
        let buf = Bytes.create 4096 in
        let n = Ssl.read ssl buf 0 4096 in
        let path =
          List.nth (String.split_on_char ' ' (Bytes.sub_string buf 0 n)) 1
        in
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
  let client =
    Httpc_eio_ssl.create ~context ~sw ~net:env#net ~clock:env#clock ()
  in
  List.iter
    (fun path ->
      print "%s: %s" path
        (fetch client (Printf.sprintf "https://127.0.0.1:%d%s" port path)))
    [ "/closed"; "/cut"; "/length"; "/cut"; "/closed" ];
  Httpc_eio_ssl.close client

let () =
  let ca_file = Filename.temp_file "httpc" ".pem" in
  Out_channel.with_open_bin ca_file (fun oc ->
      output_string oc (X509.Certificate.encode_pem Certs.ca));
  at_exit (fun () -> Sys.remove ca_file);
  (let context = Httpc_eio_ssl.context ~ca_file () in
   print "== a connection closed during a read, its descriptor reused";
   on_backends (test_descriptor context);
   print "== the output ends, the input goes on";
   on_backends (test_shutdown_write context);
   print "== the connection's end, with and without close_notify";
   on_backends (test_cut context));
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
      Httpc.Client.default_config with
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
  (* A context of one's own that does not verify the peer: httpc checks
     the result of OpenSSL's verification all the same. *)
  print "== a context of one's own that verifies nothing";
  let bare () =
    Ssl.create_context (Ssl.SSLv23 [@alert "-deprecated"]) Ssl.Client_context
  in
  let checked url ctx =
    let c = Httpc_eio_ssl.create ~config ~context:ctx ~sw ~net ~clock () in
    let r =
      match
        Httpc_eio_ssl.send c { meth = `GET; url; headers = []; body = Empty }
      with
      | Error { reason = `Connect m; _ } ->
          let start = "TLS: the server's certificate: " in
          if String.starts_with ~prefix:start m then start ^ "..."
          else "connect failed, otherwise: " ^ m
      | Error e -> C.error_to_string e
      | Ok resp ->
          Httpc_eio_ssl.Body.abort resp.body;
          string_of_int resp.status
    in
    Httpc_eio_ssl.close c;
    r
  in
  print "no CA certificates: %s" (checked (url l1 "127.0.0.1" "/a") (bare ()));
  let with_ca = bare () in
  Ssl.load_verify_locations with_ca ca_file "";
  print "the CA, another name: %s" (checked (url l1 "localhost" "/a") with_ca);
  print "the CA, the right name: %s" (checked (url l1 "127.0.0.1" "/a") with_ca);
  let configured = bare () in
  Httpc_eio_ssl.configure ~ca_file configured;
  print "configured: %s" (checked (url l1 "127.0.0.1" "/a") configured);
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
  (* No session is resumed: the functions that resumption needs are not in
     a release of ocaml-ssl yet. *)
  print "== sessions not resumed, a connection for each request";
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
  print "== an https:// proxy: http in absolute form, https refused";
  let no_ports s = Str.global_replace (Str.regexp ":[0-9]+") ":<port>" s in
  let plain = listen ~sw ~net ~clock handler in
  let proxy_tls =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ Certs.proxy_cert ], Certs.proxy_key))
         ~alpn_protocols:[ "http/1.1" ] ())
  in
  let tr = tls_relay ~sw ~net proxy_tls in
  let over_tls =
    Httpc_eio_ssl.create
      ~config:
        {
          config with
          proxy =
            Proxy
              {
                url = Printf.sprintf "https://127.0.0.1:%d" tr.relay_port;
                no_proxy = "";
              };
        }
      ~context ~sw ~net ~clock ()
  in
  print "%s"
    (fetch over_tls (Printf.sprintf "http://127.0.0.1:%d/plain" plain.port));
  (match
     Httpc_eio_ssl.send over_tls
       {
         meth = `GET;
         url = url l1 "127.0.0.1" "/a";
         headers = [];
         body = Empty;
       }
   with
  | Error e -> print "%s" (no_ports (C.error_to_string e))
  | Ok resp -> print "%d" resp.status);
  List.iter
    (fun h -> print "the proxy got: %S" (no_ports h))
    (List.rev tr.requests);
  Httpc_eio_ssl.close over_tls;
  print "== through a SOCKS5 proxy, HTTP/1.1 and HTTP/2";
  let sr = socks_relay ~sw ~net () in
  let socks =
    Httpc_eio_ssl.create
      ~config:
        {
          config with
          proxy =
            Proxy
              {
                url = Printf.sprintf "socks5h://127.0.0.1:%d" sr.socks_port;
                no_proxy = "";
              };
        }
      ~context ~sw ~net ~clock ()
  in
  List.iter
    (fun (l, p) -> print "%s" (fetch socks (url l "127.0.0.1" p)))
    [ (l1, "/a"); (l2, "/1") ];
  List.iter (print "the proxy got: %s") (List.rev sr.socks_requests);
  Httpc_eio_ssl.close socks;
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
  print "== client certificates";
  let h2_ok ~wake ~silence:_ reqd =
    H2.Reqd.respond_with_string reqd
      (H2.Response.create
         ~headers:(H2.Headers.of_list [ ("content-length", "6") ])
         `OK)
      "HTTP/2";
    wake ()
  in
  let ok ~clock:_ ~wake:_ ~close:_ reqd = respond reqd `OK "HTTP/1.1" in
  let asking1 = listen ~sw ~net ~clock ~tls:(Certs.asking [ "http/1.1" ]) ok in
  let asking2 =
    listen ~sw ~net ~clock ~tls:(Certs.asking [ "h2"; "http/1.1" ]) ~h2:h2_ok ok
  in
  let asking12 =
    listen ~sw ~net ~clock
      ~tls:(Certs.asking ~version:(`TLS_1_2, `TLS_1_2) [ "http/1.1" ])
      ok
  in
  let right = { C.chain = [ Certs.client_cert ]; key = Certs.client_key }
  and wrong =
    { C.chain = [ Certs.other_client_cert ]; key = Certs.other_client_key }
  in
  let show client url =
    match
      Httpc_eio_ssl.send client { meth = `GET; url; headers = []; body = Empty }
    with
    | Error ({ reason = `Connect m; _ } as e) ->
        (* OpenSSL's messages change between versions: the start, and
           whether they name the alert. *)
        print "connect failed: %s... (sent: %b, bad certificate: %b)"
          (String.sub m 0 (min 4 (String.length m)))
          e.sent
          (Str.string_match (Str.regexp ".*bad certificate") m 0)
    | Error e -> print "%s (sent: %b)" (C.error_to_string e) e.sent
    | Ok resp -> (
        match Httpc_eio_ssl.Body.to_string resp.body with
        | Ok body -> print "%d %s" resp.status body
        | Error e -> print "body: %s" (C.error_to_string e))
  in
  List.iter
    (fun (label, (l : listener)) ->
      List.iter
        (fun (which, certificate) ->
          print "%s, %s:" label which;
          let context = Httpc_eio_ssl.context ~ca_file ?certificate () in
          let c = Httpc_eio_ssl.create ~config ~context ~sw ~net ~clock () in
          show c (url l "127.0.0.1" "/");
          show c (url l "127.0.0.1" "/");
          Httpc_eio_ssl.close c)
        [
          ("the right one", Some right);
          ("none", None);
          ("another CA's", Some wrong);
        ])
    [
      ("HTTP/1.1, TLS 1.3", asking1);
      ("HTTP/2, TLS 1.3", asking2);
      ("HTTP/1.1, TLS 1.2", asking12);
    ];
  print "from PEM files, with Ssl.use_certificate:";
  let cert_file = Filename.temp_file "httpc" ".pem"
  and key_file = Filename.temp_file "httpc" ".pem" in
  Out_channel.with_open_bin cert_file (fun oc ->
      output_string oc (X509.Certificate.encode_pem Certs.client_cert));
  Out_channel.with_open_bin key_file (fun oc ->
      output_string oc (X509.Private_key.encode_pem Certs.client_key));
  let context = Httpc_eio_ssl.context ~ca_file () in
  Ssl.use_certificate context cert_file key_file;
  Sys.remove cert_file;
  Sys.remove key_file;
  let c = Httpc_eio_ssl.create ~config ~context ~sw ~net ~clock () in
  show c (url asking1 "127.0.0.1" "/");
  Httpc_eio_ssl.close c;
  print "a key that is not the certificate's:";
  (match
     Httpc_eio_ssl.context ~ca_file
       ~certificate:{ right with key = Certs.other_client_key }
       ()
   with
  | _ -> print "a context?"
  | exception Failure m ->
      (* Then OpenSSL's message. *)
      let start = "Httpc_eio_ssl: the client certificate: " in
      print "%s..."
        (String.sub m 0 (min (String.length start) (String.length m))));
  print "in the configuration, with the default context:";
  (* The system's CA certificates, as OpenSSL finds them: the test CA. *)
  Unix.putenv "SSL_CERT_FILE" ca_file;
  let c = Httpc_eio_ssl.create ~certificate:right ~config ~sw ~net ~clock () in
  show c (url asking1 "127.0.0.1" "/");
  show c (url asking2 "127.0.0.1" "/");
  Httpc_eio_ssl.close c;
  print "== client certificates, against OpenSSL's server";
  (* A server behind OpenSSL, which wants a certificate signed by [trust],
     and answers each request with "OpenSSL". After a failed handshake, it
     closes its side, and reads until the client closes: closing at once,
     with the request unread, may make TCP reset the connection, and the
     client may then read the reset rather than the alert. *)
  (* With [trust], it wants a client certificate. [chain] and [key] are
     its own, [Certs.cert] by default. With [old], it speaks TLS 1.0 and
     1.1 only. It refuses nothing that OpenSSL can do (security level 0):
     the client is the one to refuse. *)
  let openssl_server ?(max = Ssl.TLSv1_3) ?(old = false) ?(dhe = false)
      ?(chain = [ Certs.cert ]) ?(key = Certs.key) trust =
    let ctx =
      Ssl.create_context (Ssl.SSLv23 [@alert "-deprecated"]) Ssl.Server_context
    in
    Ssl.set_cipher_list ctx
      (if dhe then "kDHE:@SECLEVEL=0" else "ALL:@SECLEVEL=0");
    if dhe then (
      let file = Filename.temp_file "httpc" ".pem" in
      Out_channel.with_open_bin file (fun oc ->
          output_string oc Refusals.ffdhe2048);
      Ssl.init_dh_from_file ctx file;
      Sys.remove file;
      Ssl.set_max_protocol_version ctx Ssl.TLSv1_2)
    else if old then (
      Ssl.set_min_protocol_version ctx (Ssl.TLSv1 [@alert "-deprecated"]);
      Ssl.set_max_protocol_version ctx (Ssl.TLSv1_1 [@alert "-deprecated"]))
    else Ssl.set_max_protocol_version ctx max;
    Ssl.use_certificate_from_string ctx
      (X509.Certificate.encode_pem (List.hd chain))
      (X509.Private_key.encode_pem key);
    List.iter
      (fun c -> Ssl.add_extra_chain_cert ctx (X509.Certificate.encode_pem c))
      (List.tl chain);
    Option.iter
      (fun trust ->
        Ssl.add_cert_to_store ctx (X509.Certificate.encode_pem trust);
        Ssl.set_verify ctx
          [ Ssl.Verify_peer; Ssl.Verify_fail_if_no_peer_cert ]
          None)
      trust;
    let socket =
      Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
    in
    Eio.Fiber.fork_daemon ~sw (fun () ->
        let rec accept () =
          Eio.Net.accept_fork ~sw socket ~on_error:ignore (fun flow _ ->
              let tcp =
                (flow :> Eio_unix.Net.stream_socket_ty Eio.Resource.t)
              in
              match Eio_ssl.accept (Eio_ssl.Context.create ~ctx tcp) with
              | tls ->
                  let buf = Cstruct.create 4096 in
                  let rec serve seen =
                    match Eio.Flow.single_read tls buf with
                    | n ->
                        let seen = seen ^ Cstruct.to_string ~len:n buf in
                        let rec answer seen =
                          match
                            Str.search_forward (Str.regexp "\r\n\r\n") seen 0
                          with
                          | i ->
                              Eio.Flow.copy_string
                                "HTTP/1.1 200 OK\r\n\
                                 Content-Length: 7\r\n\
                                 \r\n\
                                 OpenSSL"
                                tls;
                              answer
                                (String.sub seen (i + 4)
                                   (String.length seen - i - 4))
                          | exception Not_found -> seen
                        in
                        serve (answer seen)
                    | exception _ -> ()
                  in
                  serve ""
              | exception _ ->
                  (try Eio.Flow.shutdown tcp `Send with _ -> ());
                  let buf = Cstruct.create 4096 in
                  let rec drain () =
                    match Eio.Flow.single_read tcp buf with
                    | _ -> drain ()
                    | exception _ -> ()
                  in
                  drain ());
          accept ()
        in
        accept ());
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> port
    | _ -> assert false
  in
  (* The alert, as both name it, whatever OpenSSL's version. *)
  let alert m =
    let names a =
      match Str.search_forward (Str.regexp_string a) m 0 with
      | _ -> true
      | exception Not_found -> false
    in
    Option.value ~default:"another alert"
      (List.find_opt names
         [
           "certificate required";
           "unknown ca";
           "bad certificate";
           "decrypt error";
           "handshake failure";
         ])
  in
  let authenticator =
    X509.Authenticator.chain_of_trust
      ~time:(fun () -> Some (Ptime_clock.now ()))
      [ Certs.ca ]
  in
  let try_both port =
    let u = Printf.sprintf "https://127.0.0.1:%d/" port in
    let result r =
      match r with
      | Error ({ C.reason = `Connect m; _ } as e) ->
          Printf.sprintf "cannot connect, %s (sent: %b)" (alert m) e.sent
      | Error e -> Printf.sprintf "%s (sent: %b)" (C.error_to_string e) e.sent
      | Ok (resp : Httpc_eio_ssl.response) -> (
          match Httpc_eio_ssl.Body.to_string resp.body with
          | Ok body -> Printf.sprintf "%d %s" resp.status body
          | Error e -> "body: " ^ C.error_to_string e)
    in
    fun label certificate ->
      let openssl =
        Httpc_eio_ssl.create ~config
          ~context:(Httpc_eio_ssl.context ~ca_file ?certificate ())
          ~sw ~net ~clock ()
      and ocaml_tls =
        Httpc_eio_ssl.create ~tls:(Ocaml_tls authenticator) ?certificate ~config
          ~sw ~net ~clock ()
      in
      let get c =
        result
          (Httpc_eio_ssl.send c
             { meth = `GET; url = u; headers = []; body = Empty })
      in
      print "%s: OpenSSL: %s; ocaml-tls: %s" label (get openssl) (get ocaml_tls);
      Httpc_eio_ssl.close openssl;
      Httpc_eio_ssl.close ocaml_tls
  in
  let chained =
    Some { C.chain = Certs.client_chain; key = Certs.client_chain_key }
  in
  let tls13 = try_both (openssl_server (Some Certs.client_ca)) in
  print "TLS 1.3, HTTP/1.1:";
  tls13 "the right one" (Some right);
  tls13 "none" None;
  (* Its CA has the name of the one the server knows: OpenSSL takes it for
     its issuer, whose signature does not match. *)
  tls13 "another CA's" (Some wrong);
  tls13 "a stranger's"
    (Some { C.chain = [ Certs.stranger_cert ]; key = Certs.stranger_key });
  let tls12 =
    try_both (openssl_server ~max:Ssl.TLSv1_2 (Some Certs.client_ca))
  in
  print "TLS 1.2, HTTP/1.1:";
  tls12 "the right one" (Some right);
  tls12 "none" None;
  tls12 "another CA's" (Some wrong);
  let rooted = try_both (openssl_server (Some Certs.chain_root)) in
  print "from an intermediate CA, TLS 1.3:";
  rooted "with its chain" chained;
  print "in the configuration, and a context:";
  (match
     Httpc_eio_ssl.create ~certificate:right ~config
       ~context:(Httpc_eio_ssl.context ~ca_file ())
       ~sw ~net ~clock ()
   with
  | _ -> print "a client?"
  | exception Invalid_argument m -> print "%s" m);
  print "== servers that https must refuse";
  (* With each TLS: ocaml-tls, through Httpc_eio, and OpenSSL. *)
  let ocaml_tls =
    Httpc_eio.create
      ~tls:
        (Ocaml_tls
           (X509.Authenticator.chain_of_trust
              ~time:(fun () -> Some (Ptime_clock.now ()))
              [ Certs.ca ]))
      ~config ~sw ~net ~clock ()
  in
  let with_ocaml_tls url =
    Result.map
      (fun (resp : Httpc_eio.response) ->
        Httpc_eio.Body.abort resp.body;
        resp.status)
      (Httpc_eio.send ocaml_tls
         { meth = `GET; url; headers = []; body = Empty })
  and with_openssl url =
    Result.map
      (fun (resp : Httpc_eio_ssl.response) ->
        Httpc_eio_ssl.Body.abort resp.body;
        resp.status)
      (Httpc_eio_ssl.send client
         { meth = `GET; url; headers = []; body = Empty })
  in
  List.iter
    (fun (c : Refusals.case) ->
      let port =
        match c.server with
        | Plain -> (listen ~sw ~net ~clock handler).port
        | Tls { chain; key; old; dhe } ->
            openssl_server ~old ~dhe ~chain ~key None
      in
      let url = Printf.sprintf "https://%s:%d/" c.host port in
      print "%s: ocaml-tls %s, OpenSSL %s" c.label
        (Refusals.outcome (with_ocaml_tls url))
        (Refusals.outcome (with_openssl url)))
    (Refusals.cases ());
  Httpc_eio.close ocaml_tls;
  Httpc_eio_ssl.close client;
  Httpc_eio_ssl.close stranger;
  (* The servers' connections would keep the switch open. *)
  exit 0
