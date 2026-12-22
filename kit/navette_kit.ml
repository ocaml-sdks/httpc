(** Functions for the parts of HTTP that httpc, httpd and the packages built on
    them share: methods, headers, URLs, percent-encoding, query strings, media
    types, dates, links, authentication, forms, multipart bodies, cookies,
    redirects, retries, rate limits, conditional requests and Server-Sent
    Events.

    They do no I/O, and depend only on the standard library. They work with OCaml
    4.14 and later, js_of_ocaml and wasm_of_ocaml.

    Headers are lists of pairs, and URLs are strings. A function changes only what
    you ask it to change, and leaves the rest exactly as it was written. *)

module Method = Method
module Headers = Headers
module Pct = Pct
module Query = Query
module Url = Url
module Media_type = Media_type
module Date = Date
module Link = Link
module Auth = Auth
module Content_disposition = Content_disposition
module Form = Form
module Multipart = Multipart
module Cookie = Cookie
module Redirect = Redirect
module Retry = Retry
module Rate_limit = Rate_limit
module Conditional = Conditional
module Sse = Sse

let retry_after = Date.retry_after
