(** What httpc and httpd share, besides navette-kit: the signature of
    the drivers' runners, httpun and h2, a reader of the HTTP/2 frames
    that h2 does not report, and what keeps secrets out of ocaml-tls's logs.

    httpun and h2 are copies of the forks ocaml-sdks/httpun and
    ocaml-sdks/ocaml-h2, under other names, so that a program can link them
    together with the released httpun and h2.

    This package is for httpc, httpd and their drivers only: it may change
    in any version, with the fixes that the forks gain. *)

module Runner = Runner
module H2_tap = H2_tap
module Tls_logs = Tls_logs
module Httpun = Navette_httpun
module Hpack = Navette_hpack
module H2 = Navette_h2
