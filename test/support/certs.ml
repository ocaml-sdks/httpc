(* Certificates made for the tests: a CA, and the certificates it signs
   for example.test and proxy.test, both for 127.0.0.1 too. *)

let () = Mirage_crypto_rng_unix.use_default ()

let dn cn =
  X509.Distinguished_name.
    [ Relative_distinguished_name.singleton (CN (Common_name.v cn)) ]

let sign ~extensions key subject ~issuer_key ~issuer =
  let now = Ptime_clock.now () in
  let valid_from = Option.get (Ptime.sub_span now (Ptime.Span.of_int_s 3600)) in
  let valid_until =
    Option.get (Ptime.add_span now (Ptime.Span.of_int_s 3600))
  in
  let csr = Result.get_ok (X509.Signing_request.create subject key) in
  Result.get_ok
    (X509.Signing_request.sign csr ~valid_from ~valid_until ~extensions
       issuer_key issuer)

let ca_extensions =
  X509.Extension.(
    add Basic_constraints
      (true, (true, None))
      (singleton Key_usage (true, [ `Key_cert_sign ])))

(* A CA, signed by [issuer] if given, else by itself, and its key. *)
let make_ca ?issuer name =
  let key = X509.Private_key.generate `ED25519 in
  let issuer_key, issuer =
    match issuer with Some (k, i) -> (k, i) | None -> (key, dn name)
  in
  (sign key (dn name) ~issuer_key ~issuer ~extensions:ca_extensions, key)

(* A certificate for [name], signed by the CA [ca] whose key is
   [ca_key], and its key. *)
let leaf name (ca, ca_key) =
  let key = X509.Private_key.generate `ED25519 in
  let cert =
    sign key (dn name) ~issuer_key:ca_key
      ~issuer:(X509.Certificate.subject ca)
      ~extensions:
        X509.Extension.(
          singleton Subject_alt_name
            ( false,
              X509.General_name.(
                add IP
                  [ Ipaddr.V4.to_octets Ipaddr.V4.localhost ]
                  (singleton DNS [ name ])) ))
  in
  (cert, key)

(* A CA, and a certificate for [name] that it signs. *)
let certificates name =
  let ((ca, _) as signer) = make_ca "Test CA" in
  let cert, key = leaf name signer in
  (ca, cert, key)

let ca_signer = make_ca "Test CA"
let ca = fst ca_signer
let cert, key = leaf "example.test" ca_signer

(* For an https:// proxy: proxy.test, and 127.0.0.1. *)
let proxy_cert, proxy_key = leaf "proxy.test" ca_signer

(* For client certificates: a CA for clients, a certificate that it signs,
   and one that another CA signs. *)
let client_ca, client_cert, client_key = certificates "client.test"
let _, other_client_cert, other_client_key = certificates "client.test"

(* A certificate for client.test from a CA whose name no server knows. *)
let stranger_cert, stranger_key = leaf "client.test" (make_ca "Stranger CA")

(* A certificate for client.test from an intermediate CA, which a root CA
   signs: the chain, the leaf first, its key, and the root. *)
let chain_root, client_chain, client_chain_key =
  let ((root, _) as root_signer) = make_ca "Test root CA" in
  let ((intermediate, _) as signer) =
    make_ca
      ~issuer:(snd root_signer, X509.Certificate.subject root)
      "Test intermediate CA"
  in
  let cert, key = leaf "client.test" signer in
  (root, [ cert; intermediate ], key)

(* A server's TLS that asks for a certificate signed by [trust],
   [client_ca] by default. *)
let asking ?version ?(trust = client_ca) alpn =
  Result.get_ok
    (Tls.Config.server ?version
       ~certificates:(`Single ([ cert ], key))
       ~authenticator:
         (X509.Authenticator.chain_of_trust
            ~time:(fun () -> Some (Ptime_clock.now ()))
            [ trust ])
       ~alpn_protocols:alpn ())
