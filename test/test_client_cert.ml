open Httpc_test_support
(* Client certificates with ocaml-tls, on the virtual runner: a server that
   asks for one signed by its CA gets the right one, none, or another;
   over HTTP/1.1 and HTTP/2, TLS 1.3 and 1.2. Then the certificates that
   cannot be used: they fail before any connection, with messages that do
   not quote the key. *)

module C = Httpc.Client
module Client = C.Make (Vrun)
module H = Httpun

let print fmt = Printf.printf (fmt ^^ "\n%!")
let ( let* ) = Vrun.bind
let right = { C.chain = [ Certs.client_cert ]; key = Certs.client_key }

let wrong =
  { C.chain = [ Certs.other_client_cert ]; key = Certs.other_client_key }

let authenticator =
  X509.Authenticator.chain_of_trust
    ~time:(fun () -> Some (Ptime_clock.now ()))
    [ Certs.ca ]

let server_tls = Certs.asking

let respond reqd body =
  H.Reqd.respond_with_string reqd
    (H.Response.create
       ~headers:
         (H.Headers.of_list
            [ ("Content-Length", string_of_int (String.length body)) ])
       `OK)
    body

let respond2 reqd body =
  H2.Reqd.respond_with_string reqd
    (H2.Response.create
       ~headers:
         (H2.Headers.of_list
            [ ("content-length", string_of_int (String.length body)) ])
       `OK)
    body

let serve tls =
  Vrun.hosts :=
    fun _ ->
      Vrun.Serve
        (fun () ->
          Server.create ~tls
            ~h2:(fun reqd -> respond2 reqd "HTTP/2")
            (fun reqd -> respond reqd "HTTP/1.1"))

let first_line m =
  match String.index_opt m '\n' with Some i -> String.sub m 0 i | None -> m

let fetch client url =
  let* r =
    Client.send client { meth = "GET"; url; headers = []; body = Client.Empty }
  in
  match r with
  | Error e ->
      print "%s (sent: %b)" (first_line (C.error_to_string e)) e.sent;
      Vrun.return ()
  | Ok resp ->
      let* body = Client.Body.to_string resp.body in
      (match body with
      | Ok body -> print "%d %s" resp.status body
      | Error e -> print "body: %s" (C.error_to_string e));
      Vrun.return ()

let test name ?certificate ?version ?trust alpn =
  print "== %s" name;
  Vrun.reset ();
  serve (server_tls ?version ?trust alpn);
  let client =
    Client.create
      ~config:
        { C.default_config with tls = Ocaml_tls authenticator; certificate }
      ()
  in
  Vrun.run (fun () ->
      let* () = fetch client "https://example.test/" in
      fetch client "https://example.test/");
  Vrun.settle ();
  let s = Client.stats client in
  print "connections opened: %d, connect failures: %d, failures: %d" s.opened
    s.connect_failures s.failures

let () =
  List.iter
    (fun (proto, alpn) ->
      List.iter
        (fun (version, v) ->
          test
            (Printf.sprintf "%s, %s, the right certificate" proto version)
            ~certificate:right ?version:v alpn;
          test
            (Printf.sprintf "%s, %s, no certificate" proto version)
            ?version:v alpn;
          test
            (Printf.sprintf "%s, %s, a certificate of another CA" proto version)
            ~certificate:wrong ?version:v alpn)
        [ ("TLS 1.3", None); ("TLS 1.2", Some (`TLS_1_2, `TLS_1_2)) ])
    [ ("HTTP/1.1", [ "http/1.1" ]); ("HTTP/2", [ "h2"; "http/1.1" ]) ]

(* The server knows the root CA only: the client sends the intermediate CA
   after its certificate. *)
let () =
  test "a certificate from an intermediate CA, with its chain"
    ~certificate:{ C.chain = Certs.client_chain; key = Certs.client_chain_key }
    ~trust:Certs.chain_root [ "http/1.1" ];
  test "a certificate from an intermediate CA, without its chain"
    ~certificate:
      { C.chain = [ List.hd Certs.client_chain ]; key = Certs.client_chain_key }
    ~trust:Certs.chain_root [ "http/1.1" ]

(* The alert of a TLS 1.3 server that refuses the certificate, held until
   the client's request has come, as it may on a network: the request was
   written, but the server did not process it. *)
let () =
  print "== HTTP/1.1, TLS 1.3, the refusal comes after the request";
  Vrun.reset ();
  let after_alert = ref 0 in
  (Vrun.hosts :=
     fun _ ->
       Vrun.Serve
         (fun () ->
           let st =
             ref (Some (Tls.Engine.server (server_tls [ "http/1.1" ])))
           in
           let held = ref None in
           let rec server =
             lazy
               (Server.raw (fun data ->
                    let s = Lazy.force server in
                    match (!held, !st) with
                    | Some alert, _ ->
                        after_alert := !after_alert + String.length data;
                        held := None;
                        Server.send s alert;
                        s.out_closed <- true
                    | None, None -> ()
                    | None, Some engine -> (
                        match Tls.Engine.handle_tls engine data with
                        | Error (_, `Response alert) ->
                            st := None;
                            held := Some alert
                        | Ok (engine, _, `Response resp, _) ->
                            st := Some engine;
                            Option.iter (Server.send s) resp)))
           in
           Lazy.force server));
  let client =
    Client.create
      ~config:
        {
          C.default_config with
          tls = Ocaml_tls authenticator;
          certificate = Some wrong;
        }
      ()
  in
  Vrun.run (fun () -> fetch client "https://example.test/");
  Vrun.settle ();
  print "bytes the server got after its refusal: %b" (!after_alert > 0)

(* A record made by hand, whose key is not the certificate's: the
   connection fails before it connects, and does not go in clear. *)
let () =
  test "a key that is not the certificate's"
    ~certificate:
      { C.chain = [ Certs.client_cert ]; key = Certs.other_client_key }
    [ "http/1.1" ];
  print "connects: %d" !Vrun.connects

(* What cannot be read: the messages do not quote the key. *)
let () =
  print "== certificates that cannot be read";
  let pem_key = X509.Private_key.encode_pem Certs.client_key in
  let pem_other_key = X509.Private_key.encode_pem Certs.other_client_key in
  let pem_cert = X509.Certificate.encode_pem Certs.client_cert in
  (* The lines of base64 of the keys, which no message may hold. *)
  let secrets =
    List.concat_map
      (fun pem ->
        List.filter
          (fun l -> l <> "" && l.[0] <> '-')
          (String.split_on_char '\n' pem))
      [ pem_key; pem_other_key ]
  in
  let contains s sub =
    let n = String.length sub in
    let rec go i =
      i + n <= String.length s && (String.sub s i n = sub || go (i + 1))
    in
    go 0
  in
  let show label r =
    match r with
    | Ok _ -> print "%s: ok" label
    | Error (`Msg m) ->
        print "%s: %s" label (first_line m);
        if List.exists (contains m) secrets then print "  (the key is quoted!)"
  in
  show "the right key" (C.certificate_of_pem ~chain:pem_cert ~key:pem_key);
  show "another key" (C.certificate_of_pem ~chain:pem_cert ~key:pem_other_key);
  show "no certificate" (C.certificate_of_pem ~chain:"" ~key:pem_key);
  show "a key cut short"
    (C.certificate_of_pem ~chain:pem_cert
       ~key:(String.sub pem_key 0 60 ^ "\n-----END PRIVATE KEY-----\n"));
  let garbled =
    String.map (function
      | 'A' .. 'M' as c -> Char.chr (Char.code c + 1)
      | c -> c)
  in
  show "a garbled key"
    (C.certificate_of_pem ~chain:pem_cert
       ~key:
         (String.concat "\n"
            (List.map
               (fun l -> if l <> "" && l.[0] <> '-' then garbled l else l)
               (String.split_on_char '\n' pem_key))));
  show "an encrypted key"
    (C.certificate_of_pem ~chain:pem_cert
       ~key:
         "-----BEGIN ENCRYPTED PRIVATE KEY-----\n\
          MIGjMF8GCSqGSIb3DQEFDTBSMDEGCSqGSIb3DQEFDDAkBBDoF7c+Za7T9CnLOnnw\n\
          -----END ENCRYPTED PRIVATE KEY-----\n");
  let file = Filename.temp_file "httpc" ".pem" in
  Out_channel.with_open_bin file (fun oc ->
      output_string oc pem_cert;
      output_string oc pem_key);
  show "one file with both" (C.certificate_of_files ~chain:file ~key:file);
  show "a chain of two"
    (C.certificate_of_pem
       ~chain:(X509.Certificate.encode_pem_multiple Certs.client_chain)
       ~key:(X509.Private_key.encode_pem Certs.client_chain_key));
  show "a chain in the wrong order"
    (C.certificate_of_pem
       ~chain:
         (X509.Certificate.encode_pem_multiple (List.rev Certs.client_chain))
       ~key:(X509.Private_key.encode_pem Certs.client_chain_key));
  Sys.remove file;
  show "a file that is not there"
    (C.certificate_of_files ~chain:"/nonexistent/client.pem" ~key:file)

(* Names that ocaml-tls cannot check a certificate against, an underscore
   for instance: the request fails before it connects, rather than taking
   any certificate the CA signed. The server's is for example.test. *)
let () =
  print "== names that cannot be checked";
  Vrun.reset ();
  serve
    (Result.get_ok
       (Tls.Config.server
          ~certificates:(`Single ([ Certs.cert ], Certs.key))
          ~alpn_protocols:[ "http/1.1" ] ()));
  let client =
    Client.create
      ~config:{ C.default_config with tls = Ocaml_tls authenticator }
      ()
  in
  Vrun.run (fun () ->
      let* () = fetch client "https://example.test/" in
      let* () = fetch client "https://under_score.test/" in
      fetch client "https://my_bucket.example.test/");
  Vrun.settle ();
  print "connects: %d" !Vrun.connects
