(** HTTP's vocabulary, shared by httpc, httpd, sessions, routers and SDK
    runners: methods, headers, URLs, percent-encoding, query strings, media
    types, HTTP dates, [Link], authentication, [Content-Disposition], forms,
    multipart bodies, cookies, redirects, retry timing, rate limits and
    conditional requests.

    Depends on nothing but the standard library, builds on OCaml 4.14+, and
    works with [js_of_ocaml] and [wasm_of_ocaml].

    Headers are a list of pairs and URLs are strings: nothing here parses a
    value and prints it back behind the caller's back. *)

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
