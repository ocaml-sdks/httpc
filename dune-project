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
 (description
  "The connections, the pool and the client, without I/O of their own: httpc-eio runs them with Eio. TLS through ocaml-tls; HTTP/1.1 over httpun, HTTP/2 over h2, chosen by ALPN.")
 (depends
  (ocaml
   (>= 4.14))
  httpun
  h2
  (tls
   (>= 2.0))
  bigstringaf
  (x509 :with-test)
  (domain-name :with-test)
  (ptime :with-test)
  (mirage-crypto-rng :with-test)))

(package
 (name httpc-eio)
 (synopsis "httpc with Eio")
 (depends
  (ocaml
   (>= 5.1))
  (httpc
   (= :version))
  (eio
   (>= 1.0))
  cstruct
  fmt
  ca-certs
  mirage-crypto-rng
  (eio_main :with-test)))
