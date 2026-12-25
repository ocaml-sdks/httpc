(lang dune 3.18)

(name navette)

(generate_opam_files true)

(source
 (github ocaml-sdks/navette))

(license ISC)

(authors "Jérôme Vouillon")

(maintainers "Jérôme Vouillon <jerome.vouillon@gmail.com>")

(package
 (name navette-kit)
 (synopsis
  "Functions for HTTP headers, URLs, cookies, dates, forms, redirects and retries")
 (description
  "The parts of HTTP that navette-httpc, navette-httpd, navette-httpc-session and navette-httpd-router share: methods, headers, URLs, percent-encoding, query strings, forms, multipart bodies, media types, dates, Retry-After, Link and Content-Disposition headers, Basic and Bearer credentials, cookies, the rules for redirects, the delays between retries, rate-limit headers, conditional requests, and Server-Sent Events. It does no I/O, depends only on the OCaml standard library, and works with js_of_ocaml and wasm_of_ocaml.")
 (depends
  (ocaml
   (>= 4.14))))

(package
 (name navette-wire)
 (synopsis "Copies of httpun and h2, as httpc and httpd use them")
 (license ISC BSD-3-Clause)
 (description
  "Copies of httpun and h2 with changes that are not released yet, from the forks ocaml-sdks/httpun and ocaml-sdks/ocaml-h2. They have other names, so that a program can also use the released httpun and h2. This package is for httpc and httpd only, and may change in any version.")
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
  (logs
   (>= 0.7.0))
  psq))

(package
 (name navette-httpc)
 (synopsis "An HTTP client for HTTP/1.1 and HTTP/2, which reuses its connections")
 (description
  "The client itself, without I/O. To use it, install the package for your concurrency library: navette-eio, navette-lwt or navette-async, which use ocaml-tls, or navette-eio-ssl or navette-lwt-ssl, which use OpenSSL.")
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
   (>= 2.1.5))
  (x509
   (>= 1.2.0))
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
 (name navette-httpd)
 (synopsis "An HTTP server for HTTP/1.1 and HTTP/2")
 (description
  "The server itself, without I/O. To use it, install the package for your concurrency library: navette-eio, navette-lwt or navette-async, which use ocaml-tls, or navette-eio-ssl or navette-lwt-ssl, which use OpenSSL.")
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
   (>= 2.1.5))
  ptime
  (camlzip
   (>= 1.13))
  (navette-httpc
   (and
    :with-test
    (= :version)))
  (logs :with-test)
  (angstrom :with-test)
  (faraday :with-test)
  (fmt :with-test)
  (domain-name :with-test)
  (mirage-crypto-ec :with-test)
  (x509
   (>= 1.2.0))
  (ipaddr :with-test)
  (mirage-crypto-rng
   (and
    :with-test
    (>= 1.2.0)))))

(package
 (name navette-eio)
 (synopsis "The HTTP client httpc and server httpd on Eio")
 (description
  "The HTTP client httpc and the HTTP server httpd for programs that use Eio, with ocaml-tls for TLS. The libraries are navette-eio.httpc (Httpc_eio) and navette-eio.httpd (Httpd_eio).")
 (depends
  (mtime
   (>= 2.0.0))
  (ocaml
   (>= 5.1))
  (navette-httpc
   (= :version))
  (navette-httpd
   (= :version))
  (tls
   (>= 2.1.5))
  (bigstringaf
   (>= 0.9.0))
  (eio
   (>= 1.1))
  ipaddr
  cstruct
  fmt
  ca-certs
  (mirage-crypto-rng
   (>= 1.2.0))
  (navette-httpc-session
   (and
    :with-test
    (= :version)))
  (navette-httpd-router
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
  (x509
   (and
    :with-test
    (>= 1.2.0)))
  ptime
  (eio_main :with-test)))

(package
 (name navette-lwt)
 (synopsis "The HTTP client httpc and server httpd on Lwt")
 (description
  "The HTTP client httpc and the HTTP server httpd for programs that use Lwt, with ocaml-tls for TLS. The libraries are navette-lwt.httpc (Httpc_lwt) and navette-lwt.httpd (Httpd_lwt).")
 (depends
  (mtime
   (>= 2.0.0))
  (ocaml
   (>= 4.14))
  (navette-httpc
   (= :version))
  (navette-httpd
   (= :version))
  (tls
   (>= 2.1.5))
  (lwt
   (>= 5.6))
  ipaddr
  bigstringaf
  ca-certs
  (mirage-crypto-rng
   (>= 1.2.0))
  (navette-httpc-session
   (and
    :with-test
    (= :version)))
  (navette-httpd-router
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
  (x509
   (and
    :with-test
    (>= 1.2.0)))
  ptime))

(package
 (name navette-async)
 (synopsis "The HTTP client httpc and server httpd on Async")
 (description
  "The HTTP client httpc and the HTTP server httpd for programs that use Async, with ocaml-tls for TLS. The libraries are navette-async.httpc (Httpc_async) and navette-async.httpd (Httpd_async).")
 (depends
  (mtime
   (>= 2.0.0))
  (ocaml
   (>= 4.14))
  (navette-httpc
   (= :version))
  (navette-httpd
   (= :version))
  (tls
   (>= 2.1.5))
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
  (navette-httpc-session
   (and
    :with-test
    (= :version)))
  (navette-httpd-router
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
  (x509
   (and
    :with-test
    (>= 1.2.0)))
  ptime))

(package
 (name navette-eio-ssl)
 (synopsis "The HTTP client httpc and server httpd on Eio with OpenSSL")
 (description
  "The HTTP client httpc and the HTTP server httpd for programs that use Eio, with OpenSSL for TLS, through ocaml-ssl and eio-ssl. The libraries are navette-eio-ssl.httpc (Httpc_eio_ssl) and navette-eio-ssl.httpd (Httpd_eio_ssl).")
 (depends
  (ocaml
   (>= 5.1))
  (navette-httpc
   (= :version))
  (navette-httpd
   (= :version))
  (navette-eio
   (= :version))
  (tls
   (>= 2.1.5))
  (eio
   (>= 1.4))
  eio-ssl
  cstruct
  (ssl
   (>= 0.8.1))
  (x509
   (>= 1.2.0))
  (navette-wire
   (and
    :with-test
    (= :version)))
  (bigstringaf :with-test)
  (ptime :with-test)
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
  "The HTTP client httpc and the HTTP server httpd for programs that use Lwt, with OpenSSL for TLS, through ocaml-ssl and lwt_ssl. The libraries are navette-lwt-ssl.httpc (Httpc_lwt_ssl) and navette-lwt-ssl.httpd (Httpd_lwt_ssl).")
 (depends
  (ocaml
   (>= 4.14))
  (navette-httpc
   (= :version))
  (navette-httpd
   (= :version))
  (navette-lwt
   (= :version))
  (tls
   (>= 2.1.5))
  (lwt
   (>= 5.6))
  (lwt_ssl
   (>= 1.2.0))
  (ssl
   (>= 0.8.1))
  (x509
   (>= 1.2.0))
  (navette-wire
   (and
    :with-test
    (= :version)))
  (bigstringaf :with-test)
  (ptime :with-test)
  (ipaddr :with-test)
  (mirage-crypto-rng
   (and
    :with-test
    (>= 1.2.0)))))

(package
 (name navette-httpc-session)
 (synopsis "Client sessions for httpc: credentials, cookies, redirects and retries")
 (description
  "For programs that send many requests to the same API. A session adds these to httpc, with any driver: a base URL, default headers, credentials, cookies, redirects that do not give the credentials to another server, retries that respect Retry-After, form, JSON and multipart bodies, and a function called before each attempt, for instance to sign the request.")
 (depends
  (ocaml
   (>= 4.14))
  (navette-httpc
   (= :version))
  (navette-kit
   (= :version))
  (navette-httpd
   (and
    :with-test
    (= :version)))
  (navette-wire
   (and
    :with-test
    (= :version)))
  (digestif :with-test)
  (ipaddr :with-test)
  (tls
   (and
    :with-test
    (>= 2.1.5)))
  (x509
   (and
    :with-test
    (>= 1.2.0)))
  (ptime :with-test)
  (mirage-crypto-rng
   (and
    :with-test
    (>= 1.2.0)))))

(package
 (name navette-httpd-router)
 (synopsis "Routes and middleware for the HTTP server httpd")
 (description
  "A router for httpd, with any driver. Paths can have parameters and wildcards, and routes can be grouped. The router answers HEAD and OPTIONS requests, and sends 405 Method Not Allowed. It also has functions to read requests and build responses, and middleware for CORS, Basic and Bearer authentication, exceptions, body size limits, logging, ETag and 304 Not Modified, and compression.")
 (depends
  (ocaml
   (>= 4.14))
  (navette-httpd
   (= :version))
  (navette-kit
   (= :version))
  (navette-httpc
   (and
    :with-test
    (= :version)))
  (navette-httpc-session
   (and
    :with-test
    (= :version)))
  (navette-wire
   (and
    :with-test
    (= :version)))
  (ipaddr :with-test)
  (tls
   (and
    :with-test
    (>= 2.1.5)))
  (x509
   (and
    :with-test
    (>= 1.2.0)))
  (ptime :with-test)
  (mirage-crypto-rng
   (and
    :with-test
    (>= 1.2.0)))))

(package
 (name navette-zstd)
 (synopsis "Zstandard compression (Content-Encoding: zstd) for httpc and httpd")
 (description
  "Compresses and decompresses bodies with the C library libzstd, 1.4.0 or later (the build fails with an older one), with any driver. It limits the memory that a compressed body can make the decoder use, to 8 MiB by default, the limit of RFC 9659. It depends on both httpc and httpd, so a program that is only a client installs the server too.")
 (depends
  (ocaml
   (>= 4.14))
  (dune-configurator :build)
  (bigstringaf
   (>= 0.9.0))
  (navette-httpc
   (= :version))
  (navette-httpd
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
  (navette-httpc-session
   (and
    :with-test
    (= :version)))
  (navette-httpd-router
   (and
    :with-test
    (= :version)))
  (ipaddr :with-test)
  (tls
   (and
    :with-test
    (>= 2.1.5)))
  (x509
   (and
    :with-test
    (>= 1.2.0)))
  (ptime :with-test)
  (mirage-crypto-rng
   (and
    :with-test
    (>= 1.2.0)))))

(package
 (name navette-ws)
 (synopsis "WebSocket client and server for httpc and httpd")
 (description
  "A WebSocket client and server (RFC 6455), with any driver. It does the opening and closing handshakes, chooses the subprotocol, joins the fragments of messages up to a size limit, checks that text is valid UTF-8, and answers pings. It can also send pings, to detect that the other side has gone. It depends on both httpc and httpd, so a program that is only a client installs the server too.")
 (depends
  (ocaml
   (>= 4.14))
  (navette-kit
   (= :version))
  (navette-httpc
   (= :version))
  (navette-httpd
   (= :version))
  (bigstringaf
   (>= 0.9.0))
  (mirage-crypto-rng
   (>= 1.2.0))
  (navette-wire
   (and
    :with-test
    (= :version)))
  (navette-httpd-router
   (and
    :with-test
    (= :version)))
  (ipaddr :with-test)
  (tls
   (and
    :with-test
    (>= 2.1.5)))
  (x509
   (and
    :with-test
    (>= 1.2.0)))
  (ptime :with-test)))
