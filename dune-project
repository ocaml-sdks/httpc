(lang dune 3.18)

(name httpc)

(generate_opam_files true)

(source
 (github ocaml-sdks/httpc))

(license ISC)

(authors "Jérôme Vouillon")

(maintainers "Jérôme Vouillon <jerome.vouillon@gmail.com>")

(package
 (name navette-kit)
 (synopsis
  "HTTP vocabulary: methods, headers, URLs, cookies, auth, dates, multipart, redirects, retry")
 (description
  "Shared HTTP vocabulary for httpc, httpd, httpc-session, and httpd-router: methods, headers, URLs (including RFC 3986 resolution), percent-encoding, query strings, forms, media types, RFC 9110 dates and Retry-After, RFC 8288 links, Basic/Bearer auth and challenges, Content-Disposition (RFC 6266/8187), multipart/form-data, RFC 6265 cookies and jar, redirect rules, retry backoff, rate-limit headers, conditional requests, URL redaction for logs, and incremental Server-Sent Events. Depends only on the OCaml standard library and works with js_of_ocaml and wasm_of_ocaml.")
 (depends
  (ocaml
   (>= 4.14))))

(package
 (name navette-wire)
 (synopsis "Copies of httpun and h2, as httpc and httpd use them")
 (license ISC BSD-3-Clause)
 (description
  "Copies of the forks ocaml-sdks/httpun and ocaml-sdks/ocaml-h2, with fixes not released upstream, under other names, so that a program can link them together with the released httpun and h2. For httpc and httpd only: it may change in any version.")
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
  psq))

(package
 (name httpc)
 (synopsis "An HTTP client: HTTP/1.1 and HTTP/2, with a pool of connections")
 (description
  "The connections, the pool and the client, without I/O of their own: navette-eio, navette-lwt and navette-async run them with Eio, Lwt or Async. TLS through ocaml-tls, or OpenSSL with navette-eio-ssl and navette-lwt-ssl; HTTP/1.1 over httpun, HTTP/2 over h2, chosen by ALPN, through navette-wire.")
 (depends
  (ocaml
   (>= 4.14))
  (navette-kit
   (= :version))
  (navette-wire
   (= :version))
  (bigstringaf
   (>= 0.9.0))
  (angstrom
   (and
    :with-test
    (>= 0.15.0)))
  (faraday
   (and
    :with-test
    (>= 0.8.0)))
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
  (mirage-crypto-rng
   (and
    :with-test
    (>= 1.2.0)))
  (mirage-crypto-ec :with-test)
  (fmt :with-test)))

(package
 (name httpd)
 (synopsis "An HTTP server: HTTP/1.1 and HTTP/2, without I/O of its own")
 (description
  "The connections and the server, written once without I/O, to be run by the drivers of navette-eio, navette-lwt and navette-async. TLS through ocaml-tls; HTTP/1.1 over httpun, HTTP/2 over h2, chosen by ALPN, or in clear by the client's first bytes, through navette-wire.")
 (depends
  (ocaml
   (>= 4.14))
  (navette-kit
   (= :version))
  (navette-wire
   (= :version))
  (bigstringaf
   (>= 0.9.0))
  (tls
   (>= 2.0))
  ptime
  (camlzip
   (>= 1.13))
  (httpc
   (and
    :with-test
    (= :version)))
  (angstrom :with-test)
  (x509 :with-test)
  (ipaddr :with-test)
  (mirage-crypto-rng
   (and
    :with-test
    (>= 1.2.0)))))

(package
 (name navette-eio)
 (synopsis "The HTTP client httpc and server httpd on Eio")
 (description
  "The libraries navette-eio.httpc (Httpc_eio) and navette-eio.httpd (Httpd_eio) run httpc and httpd with Eio: sockets, timers and connections on Eio's switches and clock, with TLS through ocaml-tls.")
 (depends
  (mtime
   (>= 2.0.0))
  (ocaml
   (>= 5.1))
  (httpc
   (= :version))
  (httpd
   (= :version))
  (tls
   (>= 2.0))
  (bigstringaf
   (>= 0.9.0))
  (eio
   (>= 1.0))
  ipaddr
  cstruct
  fmt
  ca-certs
  (mirage-crypto-rng
   (>= 1.2.0))
  (httpc-session
   (and
    :with-test
    (= :version)))
  (httpd-router
   (and
    :with-test
    (= :version)))
  (navette-ws
   (and
    :with-test
    (= :version)))
  (navette-kit
   (and
    :with-test
    (= :version)))
  (navette-wire
   (and
    :with-test
    (= :version)))
  (x509 :with-test)
  (ptime :with-test)
  (eio_main :with-test)))

(package
 (name navette-lwt)
 (synopsis "The HTTP client httpc and server httpd on Lwt")
 (description
  "The libraries navette-lwt.httpc (Httpc_lwt) and navette-lwt.httpd (Httpd_lwt) run httpc and httpd with Lwt on Lwt_unix's sockets and clock, with TLS through ocaml-tls.")
 (depends
  (mtime
   (>= 2.0.0))
  (ocaml
   (>= 4.14))
  (httpc
   (= :version))
  (httpd
   (= :version))
  (tls
   (>= 2.0))
  (lwt
   (>= 5.6))
  ipaddr
  bigstringaf
  ca-certs
  (mirage-crypto-rng
   (>= 1.2.0))
  (httpc-session
   (and
    :with-test
    (= :version)))
  (httpd-router
   (and
    :with-test
    (= :version)))
  (navette-ws
   (and
    :with-test
    (= :version)))
  (navette-kit
   (and
    :with-test
    (= :version)))
  (navette-wire
   (and
    :with-test
    (= :version)))
  (x509 :with-test)
  (ptime :with-test)))

(package
 (name navette-async)
 (synopsis "The HTTP client httpc and server httpd on Async")
 (description
  "The libraries navette-async.httpc (Httpc_async) and navette-async.httpd (Httpd_async) run httpc and httpd with Async on Async's sockets and clock, with TLS through ocaml-tls.")
 (depends
  (mtime
   (>= 2.0.0))
  (ocaml
   (>= 4.14))
  (httpc
   (= :version))
  (httpd
   (= :version))
  (tls
   (>= 2.0))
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
  (mirage-crypto-rng
   (>= 1.2.0))
  (httpc-session
   (and
    :with-test
    (= :version)))
  (httpd-router
   (and
    :with-test
    (= :version)))
  (navette-ws
   (and
    :with-test
    (= :version)))
  (navette-kit
   (and
    :with-test
    (= :version)))
  (navette-wire
   (and
    :with-test
    (= :version)))
  (x509 :with-test)
  (ptime :with-test)))

(package
 (name navette-eio-ssl)
 (synopsis "The HTTP client httpc and server httpd on Eio with OpenSSL")
 (description
  "The libraries navette-eio-ssl.httpc (Httpc_eio_ssl) and navette-eio-ssl.httpd (Httpd_eio_ssl): Httpc_eio and Httpd_eio with OpenSSL as their TLS, through ocaml-ssl and eio-ssl.")
 (depends
  (ocaml
   (>= 5.1))
  (httpc
   (= :version))
  (httpd
   (= :version))
  (navette-eio
   (= :version))
  (tls
   (>= 2.0))
  (eio
   (>= 1.4))
  (eio-ssl
   (> 0.3.0))
  (ssl
   (>= 0.8.1))
  x509
  (navette-wire
   (and
    :with-test
    (= :version)))
  (ptime :with-test)
  (cstruct :with-test)
  (ipaddr :with-test)
  (mirage-crypto-rng
   (and
    :with-test
    (>= 1.2.0)))
  (eio_main :with-test)))

(package
 (name navette-lwt-ssl)
 (synopsis "The HTTP client httpc and server httpd on Lwt with OpenSSL")
 (description
  "The libraries navette-lwt-ssl.httpc (Httpc_lwt_ssl) and navette-lwt-ssl.httpd (Httpd_lwt_ssl): Httpc_lwt and Httpd_lwt with OpenSSL as their TLS, through ocaml-ssl and lwt_ssl.")
 (depends
  (ocaml
   (>= 4.14))
  (httpc
   (= :version))
  (httpd
   (= :version))
  (navette-lwt
   (= :version))
  (tls
   (>= 2.0))
  (lwt
   (>= 5.6))
  (lwt_ssl
   (>= 1.2.0))
  (ssl
   (>= 0.8.1))
  x509
  (navette-wire
   (and
    :with-test
    (= :version)))
  (ptime :with-test)
  (ipaddr :with-test)
  (mirage-crypto-rng
   (and
    :with-test
    (>= 1.2.0)))))

(package
 (name httpc-session)
 (synopsis "High-level HTTP client sessions over httpc")
 (description
  "Opinionated HTTP client sessions built over any httpc driver (Eio, Lwt, Async, OpenSSL): base URLs, default headers, Basic/Bearer credentials, RFC 6265 cookies, safe redirects, idempotent retries with Retry-After, form/JSON/multipart bodies, and a per-attempt prepare hook for request signers such as AWS SigV4.")
 (depends
  (ocaml
   (>= 4.14))
  (httpc
   (= :version))
  (navette-kit
   (= :version))
  (httpd
   (and
    :with-test
    (= :version)))
  (navette-wire
   (and
    :with-test
    (= :version)))
  (digestif :with-test)
  (ipaddr :with-test)
  (tls :with-test)
  (x509 :with-test)
  (ptime :with-test)
  (mirage-crypto-rng
   (and
    :with-test
    (>= 1.2.0)))))

(package
 (name httpd-router)
 (synopsis "High-level HTTP routing, request/response helpers, and middleware over httpd")
 (description
  "Server counterpart to httpc-session, built over any httpd driver (Eio, Lwt, Async, OpenSSL): path routing with named parameters and wildcards, route groups, automatic 405 Allow and HEAD/OPTIONS handling, query/cookie/auth/form/multipart request helpers, typed response builders, and composable middleware (CORS, Basic/Bearer auth, error recovery, body limits, logging, conditional ETag/304, compression).")
 (depends
  (ocaml
   (>= 4.14))
  (httpd
   (= :version))
  (navette-kit
   (= :version))
  (httpc
   (and
    :with-test
    (= :version)))
  (httpc-session
   (and
    :with-test
    (= :version)))
  (navette-wire
   (and
    :with-test
    (= :version)))
  (ipaddr :with-test)
  (tls :with-test)
  (x509 :with-test)
  (ptime :with-test)
  (mirage-crypto-rng
   (and
    :with-test
    (>= 1.2.0)))))

(package
 (name navette-zstd)
 (synopsis "Optional Zstandard (Content-Encoding: zstd) compression for httpc and httpd")
 (description
  "Streaming Zstandard (RFC 8878) decoder and encoder for httpc and httpd backed directly by libzstd, 1.4.0 or later (the build fails with an older one): supports multi-frame streams, caps the window that a frame may ask for (8 MiB by default, as RFC 9659 says), and works across all Eio, Lwt, and Async drivers. It depends on both httpc and httpd, so a program that is only a client installs the server too.")
 (depends
  (ocaml
   (>= 4.14))
  (dune-configurator :build)
  (bigstringaf
   (>= 0.9.0))
  (httpc
   (= :version))
  (httpd
   (= :version))
  ; conf-zstd checks libzstd 1.3.8; the stubs refuse to build below 1.4.0.
  (conf-zstd
   (>= 1.3.8))
  (navette-kit
   (and
    :with-test
    (= :version)))
  (navette-wire
   (and
    :with-test
    (= :version)))
  (httpc-session
   (and
    :with-test
    (= :version)))
  (httpd-router
   (and
    :with-test
    (= :version)))
  (ipaddr :with-test)
  (tls :with-test)
  (x509 :with-test)
  (ptime :with-test)
  (mirage-crypto-rng
   (and
    :with-test
    (>= 1.2.0)))))

(package
 (name navette-ws)
 (synopsis "RFC 6455 WebSocket client and server over httpc and httpd")
 (description
  "Runtime-agnostic RFC 6455 WebSocket client and server built on top of httpc's and httpd's HTTP/1.1 Upgrade handover, working across Eio, Lwt, Async, and OpenSSL: opening handshake validation and subprotocol negotiation, incremental frame parsing and serialization, client masking, fragmentation reassembly with message size caps, UTF-8 validation, automatic ping/pong, an optional keep-alive, and close handshakes with a time limit. It depends on both httpc and httpd, so a program that is only a client installs the server too.")
 (depends
  (ocaml
   (>= 4.14))
  (navette-kit
   (= :version))
  (httpc
   (= :version))
  (httpd
   (= :version))
  (bigstringaf
   (>= 0.9.0))
  (mirage-crypto-rng
   (>= 1.2.0))
  (navette-wire
   (and
    :with-test
    (= :version)))
  (httpd-router
   (and
    :with-test
    (= :version)))
  (ipaddr :with-test)
  (tls :with-test)
  (x509 :with-test)
  (ptime :with-test)))
