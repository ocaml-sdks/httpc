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
    (** The request path without its query string. *)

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
        status [302]) with a [Location] header. *)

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
      ?domain:string -> ?path:string -> string -> S.response -> S.response

    val with_content_disposition : string -> S.response -> S.response
    val with_etag : string -> S.response -> S.response
    val with_links : Navette_kit.Link.t list -> S.response -> S.response
  end

  (** Composable [S.handler -> S.handler] middleware. *)
  module Middleware : sig
    type t = S.handler -> S.handler

    val apply : t list -> S.handler -> S.handler
    (** [apply [m1; m2] h] is [m1 (m2 h)] ([m1] runs outermost). *)

    val compress : ?level:int -> ?min_size:int -> t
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
        [Access-Control-*] and [Vary: Origin] headers. *)

    val basic_auth :
      realm:string -> check:(user:string -> password:string -> bool S.io) -> t
    (** Requires valid HTTP Basic credentials; responds [401 Unauthorized]
        with [WWW-Authenticate: Basic realm="..."] otherwise. *)

    val bearer_auth : ?realm:string -> check:(string -> bool S.io) -> t
    (** Requires a valid Bearer token; responds [401 Unauthorized] with
        [WWW-Authenticate: Bearer ...] otherwise. *)

    val recover : (S.request -> exn -> S.response S.io) -> t
    (** Catches exceptions raised by the inner handler and converts them
        into a response. *)

    val max_body_size : int -> t
    (** Rejects requests whose [Content-Length] exceeds the limit with
        [413 Payload Too Large]. Raises [Invalid_argument] if negative. *)

    val logger : (S.request -> S.response -> float -> unit) -> t
    (** Calls [f req resp elapsed_seconds] after the inner handler returns. *)

    val conditional : t
    (** Evaluates [If-None-Match] (against response [ETag], using RFC 9110
        weak comparison) and [If-Modified-Since] (against [Last-Modified]) on
        [GET]/[HEAD] [200] responses, returning [304 Not Modified] when
        unchanged. *)
  end

  type route
  type route_handler = Req.t -> S.response S.io

  val route : Navette_kit.Method.t list -> string -> route_handler -> route
  (** [route methods pattern handler] registers a route matching [methods]
      and [pattern].

      Pattern segments are separated by ['/']:
      - literal segment: ["users"] matches ["users"]
      - parameter segment: [":id"] matches any single non-empty segment and
        percent-decodes it
      - wildcard segment (must be last): ["*path"] matches the rest of the
        path (zero or more segments joined by ['/'])

      Raises [Invalid_argument] if a [*wildcard] segment is not last. *)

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
  (** Groups routes under a common path [prefix] and optional [middlewares]. *)

  val to_handler : ?not_found:route_handler -> route list -> S.handler
  (** Compiles a route table into an {!S.handler}.

      - Falls back from [HEAD] to a matching [GET] route when no explicit
        [HEAD] route is registered.
      - Answers [OPTIONS] with [204 No Content] and an [Allow] header when
        the path matches at least one route and no explicit [OPTIONS] route
        is registered.
      - Answers [405 Method Not Allowed] with an [Allow] header when the path
        matches another method.
      - Calls [not_found] (default [404 Not Found]) when no path matches. *)
end
