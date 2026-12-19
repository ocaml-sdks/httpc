(* Writes the seeds of fuzz_x509, fuzz_tls_client and fuzz_tls_reader into
   the directory given, in x509/, tls_client/ and tls_reader/: the
   certificates of servers that the CA of tls_fixed.ml signs, what these
   servers send, in memory, to the client of tls_fixed.ml, and the messages
   of these conversations. The servers' random bytes come from a fixed
   seed too: the same seeds come out on every run, with the same versions
   of the libraries.

   dune exec fuzz/tls_seeds.exe -- fuzz/corpus *)

module R = Tls.Reader

let server_g =
  Mirage_crypto_rng.create ~seed:"httpc fuzz server"
    (module Mirage_crypto_rng.Fortuna)

let as_server f =
  Mirage_crypto_rng.set_default_generator server_g;
  f ()

let () = Mirage_crypto_rng.set_default_generator server_g

(* The CA's key: its certificate is in tls_fixed.ml. *)
let ca_key =
  `ED25519
    (Result.get_ok
       (Mirage_crypto_ec.Ed25519.priv_of_octets
          (let h =
             "f5f9c40b71013356be15fd537736eb324ae0e9edcff9068249a895a9e4449efe"
           in
           String.init 32 (fun i ->
               Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2))))))

let ca = Tls_fixed.ca
let date y = Option.get (Ptime.of_date (y, 1, 1))

let dn cn =
  X509.Distinguished_name.
    [ Relative_distinguished_name.singleton (CN (Common_name.v cn)) ]

let serial = ref 1

let sign ?(issuer = (ca_key, ca)) ~extensions key name =
  incr serial;
  let issuer_key, issuer = issuer in
  let csr = Result.get_ok (X509.Signing_request.create (dn name) key) in
  Result.get_ok
    (X509.Signing_request.sign csr ~valid_from:(date 2000)
       ~valid_until:(date 2100) ~serial:(string_of_int !serial) ~extensions
       issuer_key
       (X509.Certificate.subject issuer))

let leaf_extensions ?(names = [ "example.test" ]) key =
  let usage =
    match key with
    | `RSA _ -> [ `Digital_signature; `Key_encipherment ]
    | _ -> [ `Digital_signature ]
  in
  X509.Extension.(
    add Subject_alt_name
      (false, X509.General_name.(singleton DNS names))
      (add Ext_key_usage (false, [ `Server_auth ])
         (singleton Key_usage (true, usage))))

let leaf ?issuer ?names key =
  sign ?issuer ~extensions:(leaf_extensions ?names key) key "example.test"

let rsa = X509.Private_key.generate ~bits:2048 `RSA
let p256 = X509.Private_key.generate `P256
let p384 = X509.Private_key.generate `P384
let p521 = X509.Private_key.generate `P521
let ed25519 = X509.Private_key.generate `ED25519
let rsa_cert = leaf rsa
let p256_cert = leaf p256
let p384_cert = leaf p384
let p521_cert = leaf p521
let ed25519_cert = leaf ed25519
let other_cert = leaf ~names:[ "other.test" ] ed25519

(* An intermediate CA, limited to example.test, and the certificate it
   signs. *)
let intermediate_key = X509.Private_key.generate `P256

let intermediate =
  sign intermediate_key "httpc fuzz intermediate CA"
    ~extensions:
      X509.Extension.(
        add Basic_constraints
          (true, (true, Some 0))
          (add Name_constraints
             ( true,
               ( [ (X509.General_name.(B (DNS, [ "example.test" ])), 0, None) ],
                 [] ) )
             (singleton Key_usage (true, [ `Key_cert_sign; `CRL_sign ]))))

let intermediate_leaf = leaf ~issuer:(intermediate_key, intermediate) p256

(* A certificate with many extensions. *)
let rich =
  let key = X509.Private_key.public p384 in
  sign p384 "example.test"
    ~extensions:
      X509.Extension.(
        add Subject_alt_name
          ( false,
            X509.General_name.(
              add DNS
                [ "example.test"; "*.example.test" ]
                (add IP
                   [
                     Ipaddr.V4.to_octets Ipaddr.V4.localhost;
                     Ipaddr.V6.to_octets Ipaddr.V6.localhost;
                   ]
                   (add Rfc_822 [ "root@example.test" ]
                      (singleton URI [ "https://example.test/" ])))) )
          (add Subject_key_id
             (false, X509.Public_key.id key)
             (add Authority_key_id
                ( false,
                  ( Some (X509.Public_key.id (X509.Certificate.public_key ca)),
                    X509.General_name.empty,
                    None ) )
                (add Ext_key_usage
                   (false, [ `Server_auth; `Client_auth ])
                   (add Policies (false, [ `Any ])
                      (add CRL_distribution_points
                         ( false,
                           [
                             ( Some
                                 (`Full
                                    X509.General_name.(
                                      singleton URI
                                        [ "http://example.test/crl" ])),
                               None,
                               None );
                           ] )
                         (singleton Key_usage
                            (true, [ `Digital_signature; `Key_agreement ]))))))))

(* What a server does once established, before it closes. *)
type step = Data of string | Key_update | Reneg

let response = "HTTP/1.1 200 OK\r\ncontent-length: 2\r\n\r\nhi"

(* The conversation of the client of tls_fixed.ml with a server: the
   client's first hello, and what the server sends, in turn. *)
let converse ?(steps = [ Data response ]) ?(close = true) config =
  Tls_fixed.reset_rng ();
  let client_g = Mirage_crypto_rng.default_generator () in
  let as_client f =
    Mirage_crypto_rng.set_default_generator client_g;
    f ()
  in
  let client, hello =
    as_client (fun () -> Tls.Engine.client Tls_fixed.client_config)
  in
  let server = as_server (fun () -> Tls.Engine.server config) in
  let flights = ref [] in
  let send r = if r <> "" then flights := r :: !flights in
  let rec loop client server to_server =
    if to_server = "" then Some server
    else
      match as_server (fun () -> Tls.Engine.handle_tls server to_server) with
      | Error (_, `Response r) ->
          send r;
          None
      | Ok (server, _, `Response r, _) -> (
          let r = Option.value r ~default:"" in
          send r;
          if r = "" then Some server
          else
            match as_client (fun () -> Tls.Engine.handle_tls client r) with
            | Error _ -> None
            | Ok (client, _, `Response r', _) ->
                loop client server (Option.value r' ~default:""))
  in
  (match loop client server hello with
  | Some server when not (Tls.Engine.handshake_in_progress server) ->
      let server =
        List.fold_left
          (fun server step ->
            as_server (fun () ->
                match step with
                | Data d -> (
                    match Tls.Engine.send_application_data server [ d ] with
                    | Some (server, out) ->
                        send out;
                        server
                    | None -> server)
                | Key_update -> (
                    match Tls.Engine.key_update server with
                    | Ok (server, out) ->
                        send out;
                        server
                    | Error _ -> server)
                | Reneg -> (
                    match Tls.Engine.reneg server with
                    | Some (server, out) ->
                        send out;
                        server
                    | None -> server)))
          server steps
      in
      if close then
        send (snd (as_server (fun () -> Tls.Engine.send_close_notify server)))
  | _ -> ());
  (hello, List.rev !flights)

let tls12 = (`TLS_1_2, `TLS_1_2)
let tls13 = (`TLS_1_3, `TLS_1_3)

(* A server. When its suites are given, its signature algorithms are
   those of its key, as Tls.Config requires; it counts TLS 1.3's suites as
   RSA's. *)
let server ?version ?ciphers ?groups ?alpn ?authenticator ?(tickets = false)
    chain key =
  let sigs =
    let rsa = if version = Some tls13 then [ `RSA_PSS_RSAENC_SHA256 ] else [] in
    match (ciphers, key) with
    | None, _ -> None
    | Some _, `RSA _ -> Some [ `RSA_PSS_RSAENC_SHA256; `RSA_PKCS1_SHA256 ]
    | Some _, `P256 _ -> Some (`ECDSA_SECP256R1_SHA256 :: rsa)
    | Some _, `P384 _ -> Some (`ECDSA_SECP384R1_SHA384 :: rsa)
    | Some _, `P521 _ -> Some (`ECDSA_SECP521R1_SHA512 :: rsa)
    | Some _, `ED25519 _ -> Some (`ED25519 :: rsa)
  in
  Result.fold ~ok:Fun.id
    ~error:(fun (`Msg m) -> failwith m)
    (Tls.Config.server ?version ?ciphers ?signature_algorithms:sigs ?groups
       ?alpn_protocols:alpn ?authenticator
       ?ticket_cache:(if tickets then Some Tls_fixed.ticket_cache else None)
       ~certificates:(`Single (chain, key))
       ())

let asking = X509.Authenticator.chain_of_trust ~time:Tls_fixed.time [ ca ]

let conversations =
  [
    ( "tls12-ecdhe-rsa",
      converse
        (server ~version:tls12
           ~ciphers:[ `ECDHE_RSA_WITH_AES_128_GCM_SHA256 ]
           [ rsa_cert ] rsa) );
    ( "tls12-ecdhe-rsa-chacha-p256",
      converse
        (server ~version:tls12
           ~ciphers:[ `ECDHE_RSA_WITH_CHACHA20_POLY1305_SHA256 ]
           ~groups:[ `P256 ] [ rsa_cert ] rsa) );
    ( "tls12-dhe-rsa",
      converse
        (server ~version:tls12
           ~ciphers:[ `DHE_RSA_WITH_AES_256_GCM_SHA384 ]
           [ rsa_cert ] rsa) );
    ( "tls12-dhe-rsa-ccm-ffdhe3072",
      converse
        (server ~version:tls12
           ~ciphers:[ `DHE_RSA_WITH_AES_128_CCM ]
           ~groups:[ `FFDHE3072 ] [ rsa_cert ] rsa) );
    ( "tls12-ecdhe-ecdsa-p256",
      converse
        (server ~version:tls12
           ~ciphers:[ `ECDHE_ECDSA_WITH_AES_128_GCM_SHA256 ]
           ~groups:[ `P384 ] [ p256_cert ] p256) );
    ( "tls12-ecdhe-ecdsa-p384-p521",
      converse
        (server ~version:tls12
           ~ciphers:[ `ECDHE_ECDSA_WITH_AES_256_GCM_SHA384 ]
           ~groups:[ `P521 ] [ p384_cert ] p384) );
    ( "tls12-ecdhe-ed25519",
      converse
        (server ~version:tls12
           ~ciphers:[ `ECDHE_ECDSA_WITH_CHACHA20_POLY1305_SHA256 ]
           [ ed25519_cert ] ed25519) );
    ( "tls12-intermediate",
      converse (server ~version:tls12 [ intermediate_leaf; intermediate ] p256)
    );
    ( "tls12-alpn-h2",
      converse (server ~version:tls12 ~alpn:[ "h2" ] [ p521_cert ] p521) );
    ( "tls12-certificate-request",
      converse (server ~version:tls12 ~authenticator:asking [ rsa_cert ] rsa) );
    ("tls12-wrong-name", converse (server ~version:tls12 [ other_cert ] ed25519));
    ( "tls12-reneg",
      converse ~steps:[ Data response; Reneg ] ~close:false
        (server ~version:tls12 [ ed25519_cert ] ed25519) );
    ( "tls12-refused",
      converse
        (server ~version:tls12
           ~ciphers:[ `RSA_WITH_AES_128_CBC_SHA ]
           [ rsa_cert ] rsa) );
    ("tls13-ed25519", converse (server ~version:tls13 [ ed25519_cert ] ed25519));
    ("tls13-rsa", converse (server ~version:tls13 [ rsa_cert ] rsa));
    ( "tls13-ecdsa-p256-chacha",
      converse
        (server ~version:tls13
           ~ciphers:
             [ `CHACHA20_POLY1305_SHA256; `ECDHE_ECDSA_WITH_AES_128_GCM_SHA256 ]
           [ p256_cert ] p256) );
    ( "tls13-hello-retry-p256",
      converse
        (server ~version:tls13 ~groups:[ `P256 ]
           ~ciphers:
             [ `AES_256_GCM_SHA384; `ECDHE_ECDSA_WITH_AES_128_GCM_SHA256 ]
           [ p384_cert ] p384) );
    ( "tls13-hello-retry-ffdhe2048",
      converse
        (server ~version:tls13 ~groups:[ `FFDHE2048 ]
           ~ciphers:[ `AES_128_CCM_SHA256; `DHE_RSA_WITH_AES_128_GCM_SHA256 ]
           [ rsa_cert ] rsa) );
    ( "tls13-intermediate-alpn",
      converse
        (server ~version:tls13 ~alpn:[ "http/1.1" ]
           [ intermediate_leaf; intermediate ]
           p256) );
    ( "tls13-certificate-request",
      converse
        (server ~version:tls13 ~authenticator:asking [ ed25519_cert ] ed25519)
    );
    ( "tls13-ticket-key-update",
      converse
        ~steps:[ Data response; Key_update; Data response ]
        (server ~version:tls13 ~tickets:true [ ed25519_cert ] ed25519) );
    ("tls13-wrong-name", converse (server ~version:tls13 [ other_cert ] ed25519));
  ]

let write dir name contents =
  Out_channel.with_open_bin (Filename.concat dir name) (fun oc ->
      Out_channel.output_string oc contents)

(* The handshake messages in the clear at the start of [s]. *)
let messages s =
  let rec frames buf off acc =
    match R.parse_handshake_frame buf off with
    | Some m, off -> frames buf off (m :: acc)
    | None, off -> (String.sub buf off (String.length buf - off), acc)
  in
  let rec go off pending acc =
    match R.parse_record s off with
    | Ok (`Record (({ Tls.Core.content_type = HANDSHAKE; _ }, payload), off'))
      ->
        let pending, acc = frames (pending ^ payload) 0 acc in
        go off' pending acc
    | _ -> List.rev acc
  in
  go 0 "" []

let handshake_type m =
  match R.parse_handshake m with
  | Ok h ->
      String.map
        (fun c -> if c = ' ' then '-' else Char.lowercase_ascii c)
        (Fmt.to_to_string Tls.Core.pp_handshake h)
  | Error _ -> "unknown"

let reader_seeds dir =
  let seen = Hashtbl.create 16 in
  let message name m =
    let t = handshake_type m in
    (* One of each type of message in the clear, from the first
       conversation that has it, and its payload; and ServerKeyExchanges
       whose parameters and signature differ: by groups, finite fields or
       curves, and by keys. *)
    let key =
      if
        t = "serverkeyexchange"
        && List.mem name
             [
               "tls12-dhe-rsa";
               "tls12-dhe-rsa-ccm-ffdhe3072";
               "tls12-ecdhe-rsa-chacha-p256";
               "tls12-ecdhe-ecdsa-p256";
               "tls12-ecdhe-ecdsa-p384-p521";
               "tls12-ecdhe-ed25519";
             ]
      then t ^ name
      else t
    in
    if not (Hashtbl.mem seen key) then (
      Hashtbl.add seen key ();
      write dir ("message-" ^ t ^ "-" ^ name) ("\001" ^ m);
      let payload = String.sub m 4 (String.length m - 4) in
      if payload <> "" then
        write dir ("payload-" ^ t ^ "-" ^ name) ("\002" ^ payload))
  in
  List.iter
    (fun (name, (hello, flights)) ->
      List.iter (message name) (messages hello);
      match flights with
      | first :: _ ->
          List.iter (message name) (messages first);
          if
            List.mem name
              [
                "tls12-dhe-rsa";
                "tls12-ecdhe-ecdsa-p256";
                "tls12-certificate-request";
                "tls13-ed25519";
                "tls13-hello-retry-p256";
              ]
          then write dir ("records-" ^ name) ("\000" ^ hello ^ first)
      | [] -> ())
    conversations;
  (* TLS 1.3's messages after ServerHello, encrypted in conversations. *)
  let der = X509.Certificate.encode_der in
  let built =
    Tls.Core.
      [
        ( "encrypted-extensions",
          EncryptedExtensions
            [ `ALPN "h2"; `Hostname; `SupportedGroups [ `X25519; `P256 ] ] );
        ( "certificate-1.3",
          Certificate
            (Tls.Writer.assemble_certificates_1_3 ""
               [ der intermediate_leaf; der intermediate ]) );
        ( "certificate-request-1.3",
          CertificateRequest
            (Tls.Writer.assemble_certificate_request_1_3
               [
                 `SignatureAlgorithms [ `ED25519; `RSA_PSS_RSAENC_SHA256 ];
                 `CertificateAuthorities [ X509.Certificate.subject ca ];
               ]) );
        ( "certificate-verify",
          CertificateVerify
            (Tls.Writer.assemble_digitally_signed_1_2 `ED25519
               (String.make 64 '\042')) );
        ("finished", Finished (String.make 32 '\042'));
        ( "session-ticket",
          SessionTicket
            {
              lifetime = 300l;
              age_add = 42l;
              nonce = "\000";
              ticket = String.make 32 '\042';
              extensions = [ `EarlyDataIndication 1024l ];
            } );
        ("key-update", KeyUpdate Tls.Packet.UPDATE_REQUESTED);
        ("hello-request", HelloRequest);
        ("end-of-early-data", EndOfEarlyData);
      ]
  in
  List.iter
    (fun (name, h) ->
      let m = Tls.Writer.assemble_handshake h in
      write dir ("built-" ^ name) ("\001" ^ m))
    built;
  write dir "built-alert"
    ("\002" ^ Tls.Writer.assemble_alert Tls.Packet.HANDSHAKE_FAILURE);
  write dir "built-client-ec-key-exchange"
    ("\002" ^ Tls.Writer.assemble_client_ec_key_exchange (String.make 32 '\042'));
  write dir "built-certificate-request-1.2"
    ("\002"
    ^ Tls.Writer.assemble_certificate_request_1_2 [ Tls.Packet.RSA_SIGN ]
        [ `RSA_PKCS1_SHA256 ]
        [ X509.Distinguished_name.encode_der (X509.Certificate.subject ca) ])

let x509_seeds dir =
  let der = X509.Certificate.encode_der in
  List.iter
    (fun (name, c) -> write dir name (der c))
    [
      ("ca", ca);
      ("rsa", rsa_cert);
      ("p256", p256_cert);
      ("p384", p384_cert);
      ("p521", p521_cert);
      ("ed25519", ed25519_cert);
      ("intermediate", intermediate);
      ("rich", rich);
    ];
  write dir "chain" (der intermediate_leaf ^ der intermediate);
  write dir "chain.pem"
    (X509.Certificate.encode_pem_multiple [ intermediate_leaf; intermediate ]);
  let crl =
    Result.get_ok
      (X509.CRL.revoke
         ~issuer:(X509.Certificate.subject ca)
         ~this_update:(date 2025) ~next_update:(date 2027)
         [
           {
             X509.CRL.serial = X509.Certificate.serial other_cert;
             date = date 2025;
             extensions =
               X509.Extension.(singleton Reason (false, `Key_compromise));
           };
         ]
         ca_key)
  in
  write dir "crl" (X509.CRL.encode_der crl);
  let csr =
    Result.get_ok
      (X509.Signing_request.create (dn "example.test")
         ~extensions:
           X509.Signing_request.Ext.(
             singleton Extensions (leaf_extensions ed25519))
         ed25519)
  in
  write dir "csr" (X509.Signing_request.encode_der csr);
  write dir "public-key"
    (X509.Public_key.encode_der (X509.Private_key.public p256));
  write dir "private-key" (X509.Private_key.encode_der p256)

(* Seeds for fuzz_tls_server: client flights recorded against
   Tls_fixed.server_config (with Tls_fixed.reset_server_rng ()), so that
   every seed replays cleanly in fuzz_tls_server and reaches established
   TLS 1.2 / 1.3 / client-cert / PSK-resumption states. *)
let server_seeds dir =
  let _, _, _, (cli_cert, cli_key) = Lazy.force Tls_fixed.server_materials in
  let client_g =
    Mirage_crypto_rng.create ~seed:"httpc fuzz tls server clients"
      (module Mirage_crypto_rng.Fortuna)
  in
  let as_cli f =
    Mirage_crypto_rng.set_default_generator client_g;
    f ()
  in
  let mem_cache () =
    let tbl = Hashtbl.create 4 in
    {
      Tls.Config.lookup = (fun id -> Hashtbl.find_opt tbl id);
      ticket_granted =
        (fun psk epoch -> Hashtbl.replace tbl psk.identifier (psk, epoch));
      lifetime = 300l;
      timestamp = (fun () -> Tls_fixed.now);
    }
  in
  let auth =
    X509.Authenticator.chain_of_trust ~time:Tls_fixed.time [ Tls_fixed.ca ]
  in
  let mk_client ?version ?groups ?(alpn = [ "h2"; "http/1.1" ]) ?certificates
      ?cached_ticket ?(ticket_cache = Tls_fixed.ticket_cache) () =
    Result.get_ok
      (Tls.Config.client ?version ?groups ~authenticator:auth
         ~peer_name:Tls_fixed.host ~ticket_cache ?cached_ticket
         ~alpn_protocols:alpn ?certificates ())
  in
  let record_one ~server_g ~server_cfg ~client_cfg ?(key_update = false) () =
    let as_srv f =
      Mirage_crypto_rng.set_default_generator server_g;
      f ()
    in
    let client, hello = as_cli (fun () -> Tls.Engine.client client_cfg) in
    let server = as_srv (fun () -> Tls.Engine.server server_cfg) in
    let flights = ref [ hello ] in
    let add_flight s = if s <> "" then flights := s :: !flights in
    let rec loop client server to_server =
      if to_server = "" then Some (client, server)
      else
        match as_srv (fun () -> Tls.Engine.handle_tls server to_server) with
        | Error _ -> None
        | Ok (server, _, `Response r, _) -> (
            let r = Option.value r ~default:"" in
            if r = "" then Some (client, server)
            else
              match as_cli (fun () -> Tls.Engine.handle_tls client r) with
              | Error (_, `Response r') ->
                  add_flight r';
                  None
              | Ok (client, _, `Response r', _) ->
                  let r' = Option.value r' ~default:"" in
                  add_flight r';
                  loop client server r')
    in
    (match loop client server hello with
    | Some (client, server) when not (Tls.Engine.handshake_in_progress client)
      ->
        let client =
          if key_update then
            match as_cli (fun () -> Tls.Engine.key_update client) with
            | Ok (client, out) ->
                add_flight out;
                client
            | Error _ -> client
          else client
        in
        let client =
          match
            as_cli (fun () ->
                Tls.Engine.send_application_data client
                  [ "GET / HTTP/1.1\r\nHost: example.test\r\n\r\n" ])
          with
          | Some (client, out) ->
              add_flight out;
              client
          | None -> client
        in
        let _, out = as_cli (fun () -> Tls.Engine.send_close_notify client) in
        add_flight out;
        ignore server
    | _ -> ());
    String.concat "" (List.rev !flights)
  in
  let record_single mode client_cfg ?(key_update = false) () =
    Tls_fixed.reset_server_rng ();
    let server_g = Mirage_crypto_rng.default_generator () in
    let server_cfg =
      Tls_fixed.server_config ~ticket_cache:(mem_cache ()) mode
    in
    record_one ~server_g ~server_cfg ~client_cfg ~key_update ()
  in
  let cases =
    [
      ("tls12-ed25519", 0, record_single 0 (mk_client ~version:tls12 ()) ());
      ("tls12-rsa", 1, record_single 1 (mk_client ~version:tls12 ()) ());
      ("tls13-ed25519", 0, record_single 0 (mk_client ~version:tls13 ()) ());
      ("tls13-rsa", 1, record_single 1 (mk_client ~version:tls13 ()) ());
      ( "tls13-key-update",
        0,
        record_single 0 (mk_client ~version:tls13 ()) ~key_update:true () );
      ( "tls13-hrr-p384",
        0,
        record_single 0 (mk_client ~version:tls13 ~groups:[ `P384 ] ()) () );
      ( "tls12-alpn-http1",
        0,
        record_single 0 (mk_client ~version:tls12 ~alpn:[ "http/1.1" ] ()) () );
      ( "tls12-client-cert",
        2,
        record_single 2
          (mk_client ~version:tls12
             ~certificates:(`Single ([ cli_cert ], cli_key))
             ())
          () );
      ( "tls13-client-cert",
        2,
        record_single 2
          (mk_client ~version:tls13
             ~certificates:(`Single ([ cli_cert ], cli_key))
             ())
          () );
      ( "tls13-no-client-cert",
        2,
        record_single 2 (mk_client ~version:tls13 ()) () );
      ( "tls13-resume",
        3,
        let srv_cache = mem_cache () in
        let cli_ticket = ref None in
        let cli_cache =
          {
            Tls.Config.lookup = (fun _ -> !cli_ticket);
            ticket_granted = (fun psk epoch -> cli_ticket := Some (psk, epoch));
            lifetime = 300l;
            timestamp = (fun () -> Tls_fixed.now);
          }
        in
        Tls_fixed.reset_server_rng ();
        let server_g = Mirage_crypto_rng.default_generator () in
        let server_cfg = Tls_fixed.server_config ~ticket_cache:srv_cache 3 in
        let client_cfg1 = mk_client ~version:tls13 ~ticket_cache:cli_cache () in
        let f1 = record_one ~server_g ~server_cfg ~client_cfg:client_cfg1 () in
        let cached_ticket =
          match !cli_ticket with
          | Some t -> t
          | None -> failwith "tls13-resume: server did not grant a ticket"
        in
        let client_cfg2 =
          mk_client ~version:tls13 ~ticket_cache:cli_cache ~cached_ticket ()
        in
        Tls_fixed.reset_server_rng2 ();
        let server_g2 = Mirage_crypto_rng.default_generator () in
        let f2 =
          record_one ~server_g:server_g2 ~server_cfg ~client_cfg:client_cfg2 ()
        in
        f1 ^ "\xfe\xfd" ^ f2 );
    ]
  in
  List.iteri
    (fun i (name, mode, data) ->
      let cut = Char.chr (i * 41 mod 256)
      and size = Char.chr (1 + (i * 17 mod 64)) in
      write dir name
        (String.make 1 (Char.chr mode)
        ^ String.make 1 cut ^ String.make 1 size ^ data))
    cases

let () =
  let root = Sys.argv.(1) in
  let dir name =
    let d = Filename.concat root name in
    if not (Sys.file_exists d) then Sys.mkdir d 0o755;
    d
  in
  x509_seeds (dir "x509");
  let client = dir "tls_client" in
  List.iteri
    (fun i (name, (_, flights)) ->
      (* Where to cut, and the size of the pieces: varied. *)
      let cut = Char.chr (i * 37 mod 256)
      and size = Char.chr (i * 11 mod 256) in
      write client name
        (String.make 1 cut ^ String.make 1 size ^ String.concat "" flights))
    conversations;
  reader_seeds (dir "tls_reader");
  server_seeds (dir "tls_server")
