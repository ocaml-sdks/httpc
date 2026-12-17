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
