(** High-level HTTP routing, request/response helpers, and composable
    middleware over any {!Httpd.Server.S} driver.

    Instantiate once for your runtime:

    {[
      module App = Httpd_router.Make (Httpd_eio)
    ]}

    Server counterpart to [Httpc_session], built from {!Navette_kit}. *)

module Make (S : Httpd.Server.S) : sig
  (** Request context and parsing helpers. *)
  module Req : sig
    type t
    (** A matched request carrying its raw {!S.request} and extracted path
        parameters. *)

    val of_request : ?params:(string * string) list -> S.request -> t
    val raw : t -> S.request
    val meth : t -> Navette_kit.Method.t
    val target : t -> string

    val path : t -> string
    (** The request path without its query string, nor the scheme and host of a
        target in absolute form. *)

    val params : t -> (string * string) list
    (** Extracted path parameters ([:name] and [*wildcard]). *)

    val param : t -> string -> string option
    val query_params : t -> (string * string) list
    val query : t -> string -> string option
    val query_all : t -> string -> string list
    val headers : t -> Navette_kit.Headers.t
    val header : t -> string -> string option
    val media_type : t -> Navette_kit.Media_type.t option
    val cookies : t -> (string * string) list
    val cookie : t -> string -> string option
    val bearer_token : t -> string option
    val basic_auth : t -> (string * string) option

    val body_string : ?max:int -> t -> (string, Httpd.Server.error) result S.io
    (** Reads the full request body up to [max] bytes (default 1 MiB). *)

    val body_form :
      ?max:int ->
      t ->
      ( (string * string) list,
        [ `Body of Httpd.Server.error | `Bad_media_type | `Malformed ] )
      result
      S.io
    (** Checks that [Content-Type] is [application/x-www-form-urlencoded],
        reads the body up to [max] bytes (default 1 MiB), and decodes it. *)

    val body_multipart :
      ?max:int ->
      t ->
      ( Navette_kit.Multipart.part list,
        [ `Body of Httpd.Server.error | `Bad_media_type | `Malformed of string ]
      )
      result
      S.io
    (** Checks that [Content-Type] is [multipart/*] with a valid boundary,
        reads the body up to [max] bytes (default 10 MiB), and parses the
        parts. *)
  end

  (** Response builders and header helpers. *)
  module Resp : sig
    val text :
      ?status:int -> ?headers:Navette_kit.Headers.t -> string -> S.response

    val html :
      ?status:int -> ?headers:Navette_kit.Headers.t -> string -> S.response

    val json :
      ?status:int -> ?headers:Navette_kit.Headers.t -> string -> S.response

    val bytes :
      ?status:int ->
      ?content_type:string ->
      ?headers:Navette_kit.Headers.t ->
      string ->
      S.response

    val empty :
      ?status:int -> ?headers:Navette_kit.Headers.t -> unit -> S.response

    val redirect :
      ?status:int -> ?headers:Navette_kit.Headers.t -> string -> S.response
    (** [redirect ?status location] returns a redirect response (default
        status [302]) with a [Location] header. Raises [Invalid_argument] if
        [location] is not a valid header value. *)

    val not_found :
      ?headers:Navette_kit.Headers.t -> ?body:string -> unit -> S.response

    val method_not_allowed :
      allow:Navette_kit.Method.t list ->
      ?headers:Navette_kit.Headers.t ->
      unit ->
      S.response

    val with_header : string -> string -> S.response -> S.response
    (** Replaces any header of the same name (case-insensitively) or appends
        it. *)

    val add_header : string -> string -> S.response -> S.response
    (** Appends a header without removing existing ones of the same name. *)

    val with_cookie :
      ?max_age:int ->
      ?expires:float ->
      ?domain:string ->
      ?path:string ->
      ?secure:bool ->
      ?http_only:bool ->
      ?same_site:Navette_kit.Cookie.same_site ->
      string ->
      string ->
      S.response ->
      S.response

    val clear_cookie :
      ?domain:string ->
      ?path:string ->
      ?secure:bool ->
      ?http_only:bool ->
      ?same_site:Navette_kit.Cookie.same_site ->
      string ->
      S.response ->
      S.response
    (** Expires [name] immediately with [Max-Age=0] and
        [Expires=Thu, 01 Jan 1970 00:00:00 GMT]. Pass matching [domain],
        [path], [secure], and [same_site] attributes when clearing cookies set
        with those attributes (e.g. [__Host-]/[__Secure-] or
        [SameSite=None]). *)

    val with_content_disposition : string -> S.response -> S.response
    val with_etag : string -> S.response -> S.response
    val with_links : Navette_kit.Link.t list -> S.response -> S.response
  end

  (** Composable [S.handler -> S.handler] middleware. *)
  module Middleware : sig
    type t = S.handler -> S.handler

    val apply : t list -> S.handler -> S.handler
    (** [apply [m1; m2] h] is [m1 (m2 h)] ([m1] runs outermost). *)

    val compress :
      ?level:int -> ?min_size:int -> ?encoders:Httpd.Server.encoder list -> t
    (** Wraps {!S.compress}. *)

    val default_headers : Navette_kit.Headers.t -> t
    (** Appends default response headers not already set by the handler. *)

    val cors :
      ?origins:[ `Any | `List of string list ] ->
      ?methods:Navette_kit.Method.t list ->
      ?headers:string list ->
      ?expose_headers:string list ->
      ?credentials:bool ->
      ?max_age:int ->
      unit ->
      t
    (** CORS middleware handling preflight [OPTIONS] requests and adding
        [Access-Control-*] and [Vary] headers. Raises [Invalid_argument] if
        [credentials] is [true] with [origins = `Any] (supply an explicit
        [`List] allowlist instead). *)

    val basic_auth :
      realm:string -> check:(user:string -> password:string -> bool S.io) -> t
    (** Requires valid HTTP Basic credentials; responds [401 Unauthorized]
        with [WWW-Authenticate: Basic realm="..."] otherwise. Compare
        passwords in [check] with {!Navette_kit.Auth.constant_time_equal}.
        Raises [Invalid_argument] if [realm] is not a valid header value. *)

    val bearer_auth : ?realm:string -> check:(string -> bool S.io) -> t
    (** Requires a valid Bearer token; responds [401 Unauthorized] with
        [WWW-Authenticate: Bearer ...] otherwise. Compare tokens in [check]
        with {!Navette_kit.Auth.constant_time_equal}. Raises
        [Invalid_argument] if [realm] is not a valid header value. *)

    val recover : (S.request -> exn -> S.response S.io) -> t
    (** Catches exceptions raised by the inner handler and converts them
        into a response. Fatal runtime exceptions ([Out_of_memory],
        [Stack_overflow]) and driver cancellation exceptions are re-raised. *)

    val max_body_size : int -> t
    (** Rejects requests whose [Content-Length] exceeds the limit with
        [413 Payload Too Large], and installs a byte limit on the request
        body via {!S.Body.set_limit} so chunked and HTTP/2 bodies without
        [Content-Length] also fail with [`Too_large] once exceeded. Raises
        [Invalid_argument] if negative. *)

    val logger : (S.request -> S.response -> float -> unit) -> t
    (** Calls [f req resp elapsed_seconds] after the inner handler returns.
        Place outside {!recover} to also log error responses produced from
        exceptions. *)

    val conditional : t
    (** Evaluates [If-None-Match] (against response [ETag], using RFC 9110
        weak comparison and supporting [*], multiple headers, and commas
        inside quoted ETags) and [If-Modified-Since] (against
        [Last-Modified]) on [GET]/[HEAD] [200] responses, returning
        [304 Not Modified] when unchanged while omitting representation
        payload headers; the [release] of a stream that the [304] replaces
        is called. When combining with {!compress}, place [conditional]
        outside {!compress} if ETags are weakened by compression, or inside
        {!compress} to skip compressing 304 responses. *)
  end

  type route
  type route_handler = Req.t -> S.response S.io

  val route : Navette_kit.Method.t list -> string -> route_handler -> route
  (** [route methods pattern handler] registers a route matching [methods]
      and [pattern].

      Pattern segments are separated by ['/']:
      - literal segment: ["users"] matches ["users"], and any
        percent-encoding of it, such as ["%75sers"]
      - parameter segment: [":id"] matches any single non-empty segment and
        percent-decodes it (rejecting invalid [%] escapes and NUL bytes)
      - wildcard segment (must be last): ["*path"] matches the rest of the
        path (zero or more percent-decoded segments joined by ['/'],
        rejecting invalid [%] escapes and NUL bytes)

      A path matches with its segments as they are: [/users/], [//users]
      and [/Users] do not match ["/users"]. Routes are matched in
      registration order. Decoded parameters may still
      contain ['/'] (from [%2F]); handlers that map parameters to filesystem
      paths must validate them. A wildcard also takes paths such as
      ["/admin%2Fkey"], ["//admin/key"] or ["/x/../admin/key"], which are not
      in a scope ["/admin"]: when it serves what the scope protects, the
      scope's middleware is not enough. Raises [Invalid_argument] if a [*wildcard]
      segment is not last. *)

  val get : string -> route_handler -> route
  val head : string -> route_handler -> route
  val post : string -> route_handler -> route
  val put : string -> route_handler -> route
  val patch : string -> route_handler -> route
  val delete : string -> route_handler -> route
  val options : string -> route_handler -> route

  val any : string -> route_handler -> route
  (** Matches any HTTP method for [pattern]. *)

  val scope : ?middlewares:Middleware.t list -> string -> route list -> route
  (** Groups routes under a common path [prefix] and optional [middlewares].
      {!to_handler} applies the middlewares once, not at each request, so
      that what they keep between requests is shared by the scope's routes.
      The route is matched again on the request that they pass on: one whose
      target they moved out of the scope is not found.

      A path under the prefix that no route takes goes through the
      middlewares too, around [not_found]: a scope guards its whole prefix,
      and a client without credentials cannot tell the paths of
      [scope ~middlewares:[auth] "/admin"] that exist from those that do not.
      These are the middlewares of the scopes of one route: of those whose
      prefixes hold the path, the route with most scopes, the first one if
      several have as many. A scope without routes has none. *)

  val to_handler : ?not_found:route_handler -> route list -> S.handler
  (** Compiles a route table into an {!S.handler}.

      - Falls back from [HEAD] to a matching [GET] route when no explicit
        [HEAD] route is registered. An {!any} route takes [HEAD] only if it
        comes before the [GET] route, as it would take [GET].
      - Takes a target in absolute form ([http://host/path]) for its path and
        query.
      - Answers [OPTIONS] with [204 No Content] and an [Allow] header when
        the path matches at least one route and no explicit [OPTIONS] route
        is registered.
      - Answers [405 Method Not Allowed] with an [Allow] header when the path
        matches another method.
      - Calls [not_found] (default [404 Not Found]) when no path matches. *)
end
