(lang dune 3.18)

(name httpc)

(generate_opam_files true)

(source
 (github ocaml-sdks/httpc))

(license ISC)

(authors "Jérôme Vouillon")

(maintainers "Jérôme Vouillon <jerome.vouillon@gmail.com>")

(package
 (name httpc)
 (synopsis "An HTTP client: HTTP/1.1 and HTTP/2, with a pool of connections")
 (license ISC BSD-3-Clause)
 (description
  "The connections, the pool and the client, without I/O of their own: httpc-eio runs them with Eio. TLS through ocaml-tls; HTTP/1.1 over httpun, HTTP/2 over h2, chosen by ALPN.")
 (depends
  (ocaml
   (>= 4.14))
  (angstrom
   (>= 0.15.0))
  (faraday
   (>= 0.8.0))
  (bigstringaf
   (>= 0.9.0))
  (base64
   (>= 3.0.0))
  psq
  (tls
   (>= 2.0))
  x509
  mirage-crypto-pk
  domain-name
  ipaddr
  ptime
  (camlzip
   (>= 1.13))
  (decompress
   (and
    :with-test
    (>= 1.6.0)))
  (checkseum
   (and
    :with-test
    (>= 0.4.0)))
  (mirage-crypto-rng :with-test)))

(package
 (name httpc-eio)
 (synopsis "httpc with Eio")
 (depends
  (mtime
   (>= 2.0.0))
  (ocaml
   (>= 5.1))
  (httpc
   (= :version))
  (eio
   (>= 1.0))
  ipaddr
  cstruct
  fmt
  ca-certs
  mirage-crypto-rng
  (eio_main :with-test)))

(package
 (name httpc-lwt)
 (synopsis "httpc with Lwt")
 (depends
  (mtime
   (>= 2.0.0))
  (ocaml
   (>= 4.14))
  (httpc
   (= :version))
  (lwt
   (>= 5.6))
  ipaddr
  bigstringaf
  ca-certs
  mirage-crypto-rng))

(package
 (name httpc-async)
 (synopsis "httpc with Async")
 (depends
  (mtime
   (>= 2.0.0))
  (ocaml
   (>= 4.14))
  (httpc
   (= :version))
  (async_kernel
   (>= v0.16))
  (async_unix
   (>= v0.16))
  (core
   (>= v0.16))
  (core_unix
   (>= v0.16))
  ipaddr
  bigstringaf
  ca-certs
  mirage-crypto-rng))

(package
 (name httpc-eio-ssl)
 (synopsis "httpc with Eio and OpenSSL")
 (description
  "httpc-eio's runner with OpenSSL as its TLS, through ocaml-ssl and eio-ssl.")
 (depends
  (ocaml
   (>= 5.1))
  (httpc
   (= :version))
  (httpc-eio
   (= :version))
  (eio
   (>= 1.4))
  eio-ssl
  (ssl
   (>= 0.7.0))
  x509
  (eio_main :with-test)
  (tls :with-test)))

(package
 (name httpc-lwt-ssl)
 (synopsis "httpc with Lwt and OpenSSL")
 (description
  "httpc-lwt's runner with OpenSSL as its TLS, through ocaml-ssl and lwt_ssl.")
 (depends
  (ocaml
   (>= 4.14))
  (httpc
   (= :version))
  (httpc-lwt
   (= :version))
  (lwt
   (>= 5.6))
  (lwt_ssl
   (>= 1.2.0))
  (ssl
   (>= 0.7.0))
  x509
  (tls :with-test)))
