(* Servers that an https client must refuse: each with the host to ask
   for, and what the server serves, the test giving the server itself. The
   clients trust [Certs.ca] only. The last two must succeed: they show that
   the setup works. *)

type server =
  | Plain  (** no TLS: the server answers in cleartext *)
  | Tls of {
      chain : X509.Certificate.t list;  (** the leaf first *)
      key : X509.Private_key.t;
      old : bool;  (** TLS 1.0 and 1.1 only, else any version *)
      dhe : bool;
          (** TLS 1.2 with finite-field Diffie-Hellman only, over
              {!ffdhe2048} *)
    }

type case = {
  label : string;
  host : string;  (** the URL's host; the server listens on 127.0.0.1 *)
  server : server;
}

let hour = 3600

let signed = function
  | Ok c -> c
  | Error e ->
      failwith
        (Format.asprintf "Refusals: %a" X509.Validation.pp_signature_error e)

let span ~from ~until =
  let now = Ptime_clock.now () in
  let at s = Option.get (Ptime.add_span now (Ptime.Span.of_int_s s)) in
  (at from, at until)

let san ?(ip = true) name =
  X509.Extension.(
    singleton Subject_alt_name
      ( false,
        X509.General_name.(
          let dns = singleton DNS [ name ] in
          if ip then add IP [ Ipaddr.V4.to_octets Ipaddr.V4.localhost ] dns
          else dns) ))

(* A certificate for example.test and 127.0.0.1, unless [ip] is false,
   valid from [from] to [until] seconds from now, signed by [issuer]
   ([Certs.ca] by default) with [digest]: the chain to serve, without
   the root. *)
let leaf ?(key_type = `ED25519) ?bits ?(from = -hour) ?(until = hour) ?ip
    ?(extensions = fun e -> e) ?digest ?(issuer = Certs.ca_signer)
    ?(intermediates = []) () =
  let key = X509.Private_key.generate ?bits key_type in
  let issuer_cert, issuer_key = issuer in
  let valid_from, valid_until = span ~from ~until in
  let csr =
    Result.get_ok (X509.Signing_request.create (Certs.dn "example.test") key)
  in
  let cert =
    signed
      (X509.Signing_request.sign csr ~valid_from ~valid_until ?digest
         ~allowed_hashes:[ `SHA1; `SHA256; `SHA384; `SHA512 ]
         ~extensions:(extensions (san ?ip "example.test"))
         issuer_key
         (X509.Certificate.subject issuer_cert))
  in
  (cert :: intermediates, key)

(* An intermediate certificate signed by [Certs.ca], with the basic
   constraints [ca], and the key [key_type]. *)
let intermediate ?(key_type = `ED25519) ~ca name =
  let key = X509.Private_key.generate key_type in
  let valid_from, valid_until = span ~from:(-hour) ~until:hour in
  let csr = Result.get_ok (X509.Signing_request.create (Certs.dn name) key) in
  let extensions =
    X509.Extension.(
      add Basic_constraints
        (true, (ca, None))
        (singleton Key_usage (true, [ `Key_cert_sign; `Digital_signature ])))
  in
  let cert =
    signed
      (X509.Signing_request.sign csr ~valid_from ~valid_until ~extensions
         (snd Certs.ca_signer)
         (X509.Certificate.subject Certs.ca))
  in
  (cert, key)

let server ?(old = false) ?(dhe = false) (chain, key) =
  Tls { chain; key; old; dhe }

(* RFC 7919's group of 2048 bits, which OpenSSL's server takes as a
   file. *)
let ffdhe2048 =
  "-----BEGIN DH PARAMETERS-----\n\
   MIIBCAKCAQEA//////////+t+FRYortKmq/cViAnPTzx2LnFg84tNpWp4TZBFGQz\n\
   +8yTnc4kmz75fS/jY2MMddj2gbICrsRhetPfHtXV/WVhJDP1H18GbtCFY2VVPe0a\n\
   87VXE15/V8k1mE8McODmi3fipona8+/och3xWKE2rec1MKzKT0g6eXq8CrGCsyT7\n\
   YdEIqUuyyOP7uWrat2DX9GgdT0Kj3jlN9K5W7edjcrsZCwenyO4KbXCeAvzhzffi\n\
   7MA0BM0oNC9hkXL+nOmFg/+OTxIy7vKBg8P+OxtMb61zO7X8vC7CIAXFjvGDfRaD\n\
   ssbzSibBsu/6iGtCOGEoXJf//////////wIBAg==\n\
   -----END DH PARAMETERS-----\n"

let cases () =
  let good = leaf () in
  let self_signed =
    let key = X509.Private_key.generate `ED25519 in
    let valid_from, valid_until = span ~from:(-hour) ~until:hour in
    let csr =
      Result.get_ok (X509.Signing_request.create (Certs.dn "example.test") key)
    in
    ( [
        signed
          (X509.Signing_request.sign csr ~valid_from ~valid_until
             ~extensions:(san "example.test") key (Certs.dn "example.test"));
      ],
      key )
  in
  let not_a_ca = intermediate ~ca:false "Not a CA" in
  let sha1_ca = intermediate ~key_type:`P256 ~ca:true "SHA-1 CA" in
  [
    {
      label = "an expired certificate";
      host = "127.0.0.1";
      server = server (leaf ~from:(-48 * hour) ~until:(-24 * hour) ());
    };
    {
      label = "a certificate not valid yet";
      host = "127.0.0.1";
      server = server (leaf ~from:(24 * hour) ~until:(48 * hour) ());
    };
    {
      label = "a self-signed certificate";
      host = "127.0.0.1";
      server = server self_signed;
    };
    {
      label = "a CA that the client does not know";
      host = "127.0.0.1";
      server = server (leaf ~issuer:(Certs.make_ca "Stranger CA") ());
    };
    {
      label = "a name that the certificate does not give";
      host = "localhost";
      server = server good;
    };
    {
      label = "an address that the certificate does not give";
      host = "127.0.0.1";
      server = server (leaf ~ip:false ());
    };
    {
      label = "issued by a certificate that is not a CA";
      host = "127.0.0.1";
      server = server (leaf ~issuer:not_a_ca ~intermediates:[ fst not_a_ca ] ());
    };
    {
      label = "a certificate for clients only (extended key usage)";
      host = "127.0.0.1";
      server =
        server
          (leaf
             ~extensions:
               X509.Extension.(add Ext_key_usage (false, [ `Client_auth ]))
             ());
    };
    {
      label = "signed with SHA-1";
      host = "127.0.0.1";
      server =
        server
          (leaf ~key_type:`P256 ~issuer:sha1_ca
             ~intermediates:[ fst sha1_ca ]
             ~digest:`SHA1 ());
    };
    {
      label = "a 1024-bit RSA key";
      host = "127.0.0.1";
      server = server (leaf ~key_type:`RSA ~bits:1024 ());
    };
    {
      label = "TLS 1.0 and 1.1 only";
      host = "127.0.0.1";
      server =
        (* Before TLS 1.2, an RSA key: Ed25519 has no cipher suite. *)
        server ~old:true (leaf ~key_type:`RSA ~bits:2048 ());
    };
    {
      label = "finite-field Diffie-Hellman only (TLS 1.2, a 2048-bit group)";
      host = "127.0.0.1";
      server = server ~dhe:true (leaf ~key_type:`RSA ~bits:2048 ());
    };
    {
      label = "no TLS: the server answers in cleartext";
      host = "127.0.0.1";
      server = Plain;
    };
    {
      label = "(control) a valid certificate";
      host = "127.0.0.1";
      server = server good;
    };
    {
      label = "(control) a valid chain, through an intermediate CA";
      host = "127.0.0.1";
      server =
        server
          (let ca = intermediate ~ca:true "Intermediate CA" in
           leaf ~issuer:ca ~intermediates:[ fst ca ] ());
    };
  ]

(* What a request to a case gave: its status, or "refused" for a
   connection that failed before the request was sent. Messages vary
   between TLS libraries and versions: any other error shows as its kind. *)
let outcome = function
  | Ok status -> string_of_int status
  | Error
      {
        Httpc.Client.reason = `Connect _ | `Timeout { phase = `Connect; _ };
        sent = false;
        _;
      } ->
      "refused"
  | Error (e : Httpc.Client.error) ->
      Printf.sprintf "failed otherwise (sent: %b): %s" e.sent
        (let m = Httpc.Client.error_to_string e in
         String.sub m 0 (min 30 (String.length m)))
