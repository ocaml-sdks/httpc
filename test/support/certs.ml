(* Certificates made for the tests: a CA, and the certificate it signs
   for example.test and 127.0.0.1. *)

let () = Mirage_crypto_rng_unix.use_default ()

(* A CA, and a certificate for [name] that it signs. *)
let certificates name =
  let dn cn =
    X509.Distinguished_name.
      [ Relative_distinguished_name.singleton (CN (Common_name.v cn)) ]
  in
  let now = Ptime_clock.now () in
  let valid_from = Option.get (Ptime.sub_span now (Ptime.Span.of_int_s 3600)) in
  let valid_until =
    Option.get (Ptime.add_span now (Ptime.Span.of_int_s 3600))
  in
  let sign ~extensions key subject ~issuer_key ~issuer =
    let csr = Result.get_ok (X509.Signing_request.create subject key) in
    Result.get_ok
      (X509.Signing_request.sign csr ~valid_from ~valid_until ~extensions
         issuer_key issuer)
  in
  let ca_key = X509.Private_key.generate `ED25519 in
  let ca =
    sign ca_key (dn "Test CA") ~issuer_key:ca_key ~issuer:(dn "Test CA")
      ~extensions:
        X509.Extension.(
          add Basic_constraints
            (true, (true, None))
            (singleton Key_usage (true, [ `Key_cert_sign ])))
  in
  let key = X509.Private_key.generate `ED25519 in
  let cert =
    sign key (dn name) ~issuer_key:ca_key ~issuer:(dn "Test CA")
      ~extensions:
        X509.Extension.(
          singleton Subject_alt_name
            ( false,
              X509.General_name.(
                add IP
                  [ Ipaddr.V4.to_octets Ipaddr.V4.localhost ]
                  (singleton DNS [ name ])) ))
  in
  (ca, cert, key)

let ca, cert, key = certificates "example.test"
