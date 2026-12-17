(* httpc against badssl.com, whose subdomains each serve one TLS setup,
   good or bad: with ocaml-tls and with OpenSSL, the system's CAs, and the
   default configuration. It goes over the network, so it is run by hand,
   not with the tests:

     dune exec checks/badssl/badssl.exe

   Each line gives what a client should do, then what each TLS did. The
   exit code is 1 if a client accepted what it should refuse, or refused
   what it should accept. "either" marks setups that are weak but not
   broken, or that need what neither library does (revocation,
   Certificate Transparency), or whose own certificate has gone bad on
   badssl.com (in December 2026: sha384, sha512, 1000-sans, whose issuer
   is missing, and extended-validation): their outcome is shown, not
   judged. The requests go one at a time, and a failed one is tried
   twice more, as badssl.com resets connections or times out at times. *)

module C = Httpc.Client

type expect = Refuse | Accept | Either

let sites =
  [
    (* Certificates *)
    ("https://expired.badssl.com/", Refuse);
    ("https://wrong.host.badssl.com/", Refuse);
    ("https://self-signed.badssl.com/", Refuse);
    ("https://untrusted-root.badssl.com/", Refuse);
    ("https://incomplete-chain.badssl.com/", Refuse);
    ("https://sha1-intermediate.badssl.com/", Refuse);
    ("https://revoked.badssl.com/", Either);
    ("https://no-common-name.badssl.com/", Either);
    ("https://no-subject.badssl.com/", Either);
    ("https://invalid-expected-sct.badssl.com/", Either);
    ("https://sha256.badssl.com/", Accept);
    ("https://sha384.badssl.com/", Either);
    ("https://sha512.badssl.com/", Either);
    ("https://1000-sans.badssl.com/", Either);
    ("https://10000-sans.badssl.com/", Either);
    ("https://ecc256.badssl.com/", Accept);
    ("https://ecc384.badssl.com/", Accept);
    ("https://rsa2048.badssl.com/", Accept);
    ("https://rsa4096.badssl.com/", Accept);
    ("https://rsa8192.badssl.com/", Either);
    ("https://extended-validation.badssl.com/", Either);
    (* Roots that were installed by software and whose keys leaked *)
    ("https://superfish.badssl.com/", Refuse);
    ("https://edellroot.badssl.com/", Refuse);
    ("https://dsdtestprovider.badssl.com/", Refuse);
    ("https://preact-cli.badssl.com/", Refuse);
    ("https://webpack-dev-server.badssl.com/", Refuse);
    (* Cipher suites *)
    ("https://rc4.badssl.com/", Refuse);
    ("https://rc4-md5.badssl.com/", Refuse);
    ("https://3des.badssl.com/", Refuse);
    ("https://null.badssl.com/", Refuse);
    ("https://cbc.badssl.com/", Either);
    ("https://mozilla-old.badssl.com/", Either);
    ("https://mozilla-intermediate.badssl.com/", Accept);
    ("https://mozilla-modern.badssl.com/", Accept);
    (* Key exchange *)
    ("https://dh480.badssl.com/", Refuse);
    ("https://dh512.badssl.com/", Refuse);
    ("https://dh1024.badssl.com/", Refuse);
    ("https://dh-small-subgroup.badssl.com/", Refuse);
    ("https://dh-composite.badssl.com/", Refuse);
    ("https://dh2048.badssl.com/", Either);
    ("https://static-rsa.badssl.com/", Either);
    (* Protocols *)
    ("https://tls-v1-0.badssl.com:1010/", Refuse);
    ("https://tls-v1-1.badssl.com:1011/", Refuse);
    ("https://tls-v1-2.badssl.com:1012/", Accept);
    (* Cleartext: refused by default, as the host is not local *)
    ("http://http.badssl.com/", Refuse);
  ]

let outcome = function
  | Ok status -> (true, string_of_int status)
  | Error (e : C.error) ->
      let m = C.error_to_string e in
      let m =
        match String.index_opt m '\n' with
        | Some i -> String.sub m 0 i
        | None -> m
      in
      let drop p m =
        let n = String.length p in
        if String.length m >= n && String.sub m 0 n = p then
          String.sub m n (String.length m - n)
        else m
      in
      let m = drop "cannot connect: " m in
      let m = drop "TLS: " m in
      (false, if String.length m > 110 then String.sub m 0 110 ^ "..." else m)

let () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  let config c = { c with C.connect_timeout = 15. } in
  let ocaml_tls =
    Httpc_eio.create
      ~config:(config (Httpc_eio.default_config ()))
      ~sw ~net ~clock ()
  and openssl =
    Httpc_eio_ssl.create
      ~config:(config Httpc_eio_ssl.default_config)
      ~sw ~net ~clock ()
  in
  let get_ocaml_tls url =
    Result.map
      (fun (resp : Httpc_eio.response) ->
        Httpc_eio.Body.abort resp.body;
        resp.status)
      (Httpc_eio.send ~timeout:20. ocaml_tls
         { meth = "GET"; url; headers = []; body = Empty })
  and get_openssl url =
    Result.map
      (fun (resp : Httpc_eio_ssl.response) ->
        Httpc_eio_ssl.Body.abort resp.body;
        resp.status)
      (Httpc_eio_ssl.send ~timeout:20. openssl
         { meth = "GET"; url; headers = []; body = Empty })
  in
  let rec retry n get url =
    match get url with
    | Error _ when n > 0 ->
        Eio.Time.sleep clock 2.;
        retry (n - 1) get url
    | r -> r
  in
  let results =
    List.map
      (fun (url, expect) ->
        let a = outcome (retry 2 get_ocaml_tls url)
        and b = outcome (retry 2 get_openssl url) in
        (url, expect, a, b))
      sites
  in
  let wrong = ref 0 in
  List.iter
    (fun (url, expect, (a_ok, a), (b_ok, b)) ->
      let judge ok =
        match expect with
        | Either -> ""
        | Accept -> if ok then "" else " <- WRONG"
        | Refuse -> if ok then " <- WRONG" else ""
      in
      if judge a_ok <> "" || judge b_ok <> "" then incr wrong;
      Printf.printf "%s, should %s\n  ocaml-tls: %s%s\n  OpenSSL:   %s%s\n%!"
        url
        (match expect with
        | Refuse -> "be refused"
        | Accept -> "be accepted"
        | Either -> "be either")
        a (judge a_ok) b (judge b_ok))
    results;
  Printf.printf "%d wrong\n" !wrong;
  Httpc_eio.close ocaml_tls;
  Httpc_eio_ssl.close openssl;
  exit (if !wrong = 0 then 0 else 1)
