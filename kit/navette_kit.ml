(** HTTP's vocabulary, which httpc and httpd share: methods, headers and
    URLs, as plain values. It depends on nothing but the standard library,
    and works with js_of_ocaml and wasm_of_ocaml.

    Headers are a list of pairs and URLs are strings: nothing here parses a
    value and prints it back, which would change it behind the caller's
    back. *)

module Method = Method
module Headers = Headers
module Url = Url
