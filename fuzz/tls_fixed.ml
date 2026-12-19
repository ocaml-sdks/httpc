(* What the harnesses of ocaml-tls and x509 share: a CA, the time at which
   certificates are checked, the client's TLS configuration, and a random
   generator that gives the same bytes on every run, so that a recorded
   server's bytes answer the client's hello and crashes replay. *)

(* The CA, an Ed25519 key, valid from 2000 to 2100. Its key is in
   tls_seeds.ml, which signs the servers' certificates. *)
let ca_pem =
  {|-----BEGIN CERTIFICATE-----
MIIBBDCBt6ADAgECAgEBMAUGAytlcDAYMRYwFAYDVQQDDA1odHRwYyBmdXp6IENB
MCAXDTAwMDEwMTAwMDAwMFoYDzIxMDAwMTAxMDAwMDAwWjAYMRYwFAYDVQQDDA1o
dHRwYyBmdXp6IENBMCowBQYDK2VwAyEA4PxCfRGLPvMXvNOeMz9QtNkgT23QgZGq
nhSMU4InidOjJDAiMA8GA1UdDwEB/wQFAwMHBAAwDwYDVR0TAQH/BAUwAwEB/zAF
BgMrZXADQQC88Xpuy4D6f3t4gpUl2MrK6i/dg7Gu3/ThcSZTawEmSx/Pbi26gKMw
cA4EvJyOVIguoEv8QPWW6lwHe8/YBLcD
-----END CERTIFICATE-----
|}

let ca = Result.get_ok (X509.Certificate.decode_pem ca_pem)

(* Certificates are checked as of this time. *)
let now = Option.get (Ptime.of_date (2026, 1, 1))
let time () = Some now
let host = Domain_name.(host_exn (of_string_exn "example.test"))

(* The default generator, from a fixed seed. The client takes its random
   bytes from it: it is reset before each client starts. *)
let reset_rng () =
  Mirage_crypto_rng.set_default_generator
    (Mirage_crypto_rng.create ~seed:"httpc fuzz client"
       (module Mirage_crypto_rng.Fortuna))

let reset_server_rng () =
  Mirage_crypto_rng.set_default_generator
    (Mirage_crypto_rng.create ~seed:"httpc fuzz tls server"
       (module Mirage_crypto_rng.Fortuna))

let reset_server_rng2 () =
  Mirage_crypto_rng.set_default_generator
    (Mirage_crypto_rng.create ~seed:"httpc fuzz tls server 2"
       (module Mirage_crypto_rng.Fortuna))

(* The CA's private key, matching [ca_pem] above. Used to sign the fixed
   server and client certificates for [fuzz_tls_server] and [tls_seeds]. *)
let ca_key =
  `ED25519
    (Result.get_ok
       (Mirage_crypto_ec.Ed25519.priv_of_octets
          (let h =
             "f5f9c40b71013356be15fd537736eb324ae0e9edcff9068249a895a9e4449efe"
           in
           String.init 32 (fun i ->
               Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2))))))

let date y = Option.get (Ptime.of_date (y, 1, 1))

let sign_cert ~serial ~names ~eku key cn =
  let dn =
    X509.Distinguished_name.
      [ Relative_distinguished_name.singleton (CN (Common_name.v cn)) ]
  in
  let usage =
    match key with
    | `RSA _ -> [ `Digital_signature; `Key_encipherment ]
    | _ -> [ `Digital_signature ]
  in
  let extensions =
    X509.Extension.(
      add Subject_alt_name
        (false, X509.General_name.(singleton DNS names))
        (add Ext_key_usage (false, eku) (singleton Key_usage (true, usage))))
  in
  let csr = Result.get_ok (X509.Signing_request.create dn key) in
  Result.get_ok
    (X509.Signing_request.sign csr ~valid_from:(date 2000)
       ~valid_until:(date 2100) ~serial ~extensions ca_key
       (X509.Certificate.subject ca))

(* Fixed server certificates (Ed25519, RSA, P256) and a client certificate,
   generated lazily from a dedicated RNG without disturbing the default RNG. *)
let server_materials =
  lazy
    (let prev = Mirage_crypto_rng.default_generator () in
     let g =
       Mirage_crypto_rng.create ~seed:"httpc fuzz server certs"
         (module Mirage_crypto_rng.Fortuna)
     in
     Mirage_crypto_rng.set_default_generator g;
     let res =
       let ed_key = X509.Private_key.generate `ED25519 in
       let rsa_key = X509.Private_key.generate ~bits:2048 `RSA in
       let p256_key = X509.Private_key.generate `P256 in
       let cli_key = X509.Private_key.generate `ED25519 in
       let ed_cert =
         sign_cert ~serial:"101" ~names:[ "example.test" ] ~eku:[ `Server_auth ]
           ed_key "example.test"
       in
       let rsa_cert =
         sign_cert ~serial:"102" ~names:[ "example.test" ] ~eku:[ `Server_auth ]
           rsa_key "example.test"
       in
       let p256_cert =
         sign_cert ~serial:"103" ~names:[ "example.test" ] ~eku:[ `Server_auth ]
           p256_key "example.test"
       in
       let cli_cert =
         sign_cert ~serial:"104" ~names:[ "client.test" ] ~eku:[ `Client_auth ]
           cli_key "client.test"
       in
       ( (ed_cert, ed_key),
         (rsa_cert, rsa_key),
         (p256_cert, p256_key),
         (cli_cert, cli_key) )
     in
     Mirage_crypto_rng.set_default_generator prev;
     res)

let server_config ~ticket_cache mode =
  let (ed_c, ed_k), (rsa_c, rsa_k), (p256_c, p256_k), _ =
    Lazy.force server_materials
  in
  let alpn_protocols = [ "h2"; "http/1.1" ] in
  let config =
    match mode with
    | 0 ->
        Tls.Config.server ~alpn_protocols ~ticket_cache
          ~certificates:(`Single ([ ed_c ], ed_k))
          ()
    | 1 ->
        Tls.Config.server ~alpn_protocols ~ticket_cache
          ~certificates:(`Single ([ rsa_c ], rsa_k))
          ()
    | 2 ->
        let authenticator = X509.Authenticator.chain_of_trust ~time [ ca ] in
        Tls.Config.server ~alpn_protocols ~ticket_cache ~authenticator
          ~certificates:(`Single ([ ed_c ], ed_k))
          ()
    | _ ->
        Tls.Config.server ~version:(`TLS_1_3, `TLS_1_3) ~alpn_protocols
          ~ticket_cache
          ~certificates:(`Single ([ p256_c ], p256_k))
          ()
  in
  Result.get_ok config

(* Where TLS 1.3's tickets go, and are not looked up. *)
let ticket_cache =
  {
    Tls.Config.lookup = (fun _ -> None);
    ticket_granted = (fun _ _ -> ());
    lifetime = 300l;
    timestamp = (fun () -> now);
  }

(* ocaml-tls's default suites and versions, for example.test, offering h2
   and http/1.1 as httpc does (lib/client.ml), trusting the CA only,
   without a ticket to resume. *)
let client_config =
  Result.get_ok
    (Tls.Config.client
       ~authenticator:(X509.Authenticator.chain_of_trust ~time [ ca ])
       ~peer_name:host ~ticket_cache ~alpn_protocols:[ "h2"; "http/1.1" ] ())

(* Bugs found and not fixed yet, which the harnesses let pass so that AFL
   looks for others. The corpus holds their inputs, whose names start
   with "bug".

   x509 1.2.0 decodes the reasonCode extension (2.5.29.21) of
   certificates and CRLs with List.assoc, which raises Not_found for a
   reason that RFC 5280 does not assign (mirleft/ocaml-x509#202). The
   client decodes the server's certificates before it authenticates them:
   Tls.Engine.handle_tls raises it too. *)
exception Known_bug

let known_bug input e =
  let contains sub =
    let n = String.length input and k = String.length sub in
    let rec at i = i + k <= n && (String.sub input i k = sub || at (i + 1)) in
    at 0
  in
  (* reasonCode's OID, in DER. *)
  e = Not_found && contains "\x55\x1d\x15"
