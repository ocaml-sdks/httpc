(** httpun and h2, as httpc and httpd use them: copies of the forks
    ocaml-sdks/httpun and ocaml-sdks/ocaml-h2, under other names, so that a
    program can link them together with the released httpun and h2.

    This package is for httpc and httpd only: it may change in any version,
    with the fixes that the forks gain. *)

module Httpun = Navette_httpun
module Hpack = Navette_hpack
module H2 = Navette_h2
