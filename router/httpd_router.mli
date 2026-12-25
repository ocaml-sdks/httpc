(** Routes, middleware, and helpers for requests and responses, for httpd.

    The router works with any driver. Apply {!Make} once, to yours:

    {[
      module App = Httpd_router.Make (Httpd_eio)
    ]}

    You give {!Make.to_handler} a list of routes, and it returns a handler for
    the server. Each route has a method, a path, and a function that answers the
    request. *)

module Make (S : Httpd.Server.S) : sig
  (** Functions that read a request. *)
  module Req : sig
    type t
    (** A request, with the parameters found in its path. *)

    val of_request : ?params:(string * string) list -> S.request -> t
    val raw : t -> S.request
    val meth : t -> Navette_kit.Method.t
    val target : t -> string

    val path : t -> string
    (** The path of the request, without the query. If the client sent a whole
        URL, the scheme and the host are left out too. *)

    val params : t -> (string * string) list
    (** The parameters found in the path, from [:name] and [*wildcard] (see
        {!val-route}). *)

    val param : t -> string -> string option

    val query_params : t -> (string * string) list
    (** The parameters of the query, decoded. One whose percent-encoding is not
        valid is left out ({!Navette_kit.Query.of_target}). *)

    val query : t -> string -> string option
    val query_all : t -> string -> string list
    val headers : t -> Navette_kit.Headers.t
    val header : t -> string -> string option
    val media_type : t -> Navette_kit.Media_type.t option
    val cookies : t -> (string * string) list
    val cookie : t -> string -> string option
    val bearer_token : t -> string option
    val basic_auth : t -> (string * string) option

    val find : 'a Httpd.Server.Context.key -> t -> 'a option
    (** What a middleware attached to the request with this key. *)

    val body_string : ?max:int -> t -> (string, Httpd.Server.error) result S.io
    (** The whole body. It fails if the body is larger than [max] bytes (1 MiB
        by default). *)

    val body_form :
      ?max:int ->
      t ->
      ( (string * string) list,
        [ `Body of Httpd.Server.error | `Bad_media_type | `Malformed ] )
      result
      S.io
    (** The fields of an HTML form. It fails if the [Content-Type] is not
        [application/x-www-form-urlencoded], or if the body is larger than [max]
        bytes (1 MiB by default). *)

    val body_multipart :
      ?max:int ->
      t ->
      ( Navette_kit.Multipart.part list,
        [ `Body of Httpd.Server.error | `Bad_media_type | `Malformed of string ]
      )
      result
      S.io
    (** The parts of a multipart body, such as a form with files. It fails if
        the [Content-Type] is not [multipart/*] with a valid boundary, or if the
        body is larger than [max] bytes (10 MiB by default). *)

    val fold_multipart :
      ?max:int ->
      t ->
      init:'a ->
      ('a -> Navette_kit.Multipart.Parser.event -> 'a S.io) ->
      ( 'a,
        [ `Body of Httpd.Server.error | `Bad_media_type | `Malformed of string ]
      )
      result
      S.io
    (** [fold_multipart t ~init f] reads a multipart body without holding it in
        memory, for large files. It calls [f] on each event, with the result of
        the previous call, or [init] for the first: the start of a part, each
        piece of its data, and its end. It waits for [f] before it reads more.

        The errors are those of {!body_multipart}. [max] still limits the whole
        body, to 10 MiB by default: raise it for large files. An error may come
        after some parts, so what [f] has written may have to be deleted. If [f]
        raises an exception, so does [fold_multipart]. *)
  end

  (** Functions that build and change responses. *)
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
    (** [redirect location] is a redirect to [location], with the status [302]
        by default. Raises [Invalid_argument] if [location] is not a valid
        header value. *)

    val not_found :
      ?headers:Navette_kit.Headers.t -> ?body:string -> unit -> S.response

    val method_not_allowed :
      allow:Navette_kit.Method.t list ->
      ?headers:Navette_kit.Headers.t ->
      unit ->
      S.response

    val with_header : string -> string -> S.response -> S.response
    (** [with_header name value resp] sets a header. It replaces those of the
        same name, in any case. *)

    val add_header : string -> string -> S.response -> S.response
    (** [add_header name value resp] adds a header, and keeps those of the same
        name. *)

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
    (** [with_cookie name value resp] sets a cookie, with
        {!Navette_kit.Cookie.set_cookie}. The cookie is [Secure] and
        [HttpOnly], unless [secure] or [http_only] is [false]. *)

    val clear_cookie :
      ?domain:string ->
      ?path:string ->
      ?secure:bool ->
      ?http_only:bool ->
      ?same_site:Navette_kit.Cookie.same_site ->
      string ->
      S.response ->
      S.response
    (** [clear_cookie name resp] asks the client to delete the cookie [name].
        Give the same [domain], [path], [secure] and [same_site] as when the
        cookie was set. Otherwise, the browser may keep it. *)

    val with_content_disposition : string -> S.response -> S.response
    val with_etag : string -> S.response -> S.response
    val with_links : Navette_kit.Link.t list -> S.response -> S.response
  end

  (** Middleware: functions that take a handler and return another one, to add
      something to it. *)
  module Middleware : sig
    type t = S.handler -> S.handler

    val apply : t list -> S.handler -> S.handler
    (** [apply [m1; m2] h] is [m1 (m2 h)]: [m1] sees the request first, and the
        response last. *)

    val compress :
      ?level:int -> ?min_size:int -> ?encoders:Httpd.Server.encoder list -> t
    (** Compresses the responses, with {!S.compress}.

        {b Security (BREACH).} Over TLS, compressing responses that combine
        secrets (such as CSRF tokens or API keys) with attacker-controlled input
        can allow an attacker to recover those secrets. Set
        [Cache-Control: no-transform] on such responses, or apply [compress]
        only to routes whose responses do not mix secrets with untrusted input. *)

    val default_headers : Navette_kit.Headers.t -> t
    (** Adds these headers to each response, except those that the handler has
        already set. *)

    val cors :
      ?origins:[ `Any | `List of string list ] ->
      ?methods:Navette_kit.Method.t list ->
      ?headers:string list ->
      ?expose_headers:string list ->
      ?credentials:bool ->
      ?max_age:int ->
      unit ->
      t
    (** Lets web pages from other origins use the server (CORS). It answers the
        [OPTIONS] requests that browsers send first, and adds the
        [Access-Control-*] and [Vary] headers. With [credentials], you must list
        the origins: [cors] raises [Invalid_argument] if [credentials] is [true]
        and [origins] is [`Any].

        When [headers] is omitted or empty, preflight responses reflect the
        valid header names requested in [Access-Control-Request-Headers]. Pass
        an explicit [headers] list to restrict which request headers are
        allowed. *)

    val require_https :
      ?is_secure:(S.request -> bool) ->
      ?on_refused:(S.request -> unit S.io) ->
      unit ->
      t
    (** Refuses the requests that did not come over TLS, with a
        [403 Forbidden], as RFC 10095 recommends for APIs with authentication.
        {!basic_auth} and {!bearer_auth} already do this. Use [require_https]
        for other kinds of credentials, such as cookies or API keys, or for
        [on_refused]. Put it before the middleware that checks the credentials,
        so that the answer does not reveal whether they are valid.

        It does not redirect to https: by then, the credentials have already
        crossed the network unencrypted, and a redirect would hide the mistake.

        RFC 10095 also recommends HSTS, a header that tells clients to use only
        https with this host from then on. {!default_headers} can send it:

        {[
          Middleware.default_headers
            [ ("Strict-Transport-Security", "max-age=86400") ]
        ]}

        Start with a short [max-age], in seconds: until it has passed, browsers
        refuse to use http with the host, even if you remove the header.

        - [is_secure] says whether a request came over TLS. By default, it is
          the [https] field of the request. If the server is behind a proxy that
          runs TLS, set [tls_proxy] in the server's configuration
          ({!Httpd.Server.config}), or every request is refused. Give
          [is_secure] only for a rule that the configuration cannot express.
        - [on_refused] is called before each refusal, for instance to revoke the
          credentials that the request exposed. The answer waits for it, so do
          any work that depends on the credentials in the background: otherwise,
          the time taken, or an exception, could reveal whether they are valid.
          If you revoke credentials, also limit the rate of these requests, or
          an attacker could guess credentials to have them revoked. *)

    val basic_auth :
      ?is_secure:(S.request -> bool) ->
      realm:string ->
      check:(user:string -> password:string -> bool S.io) ->
      t
    (** Accepts only the requests whose user and password pass [check] (Basic
        authentication). The others get a [401 Unauthorized]. In [check],
        compare passwords with {!Navette_kit.Auth.constant_time_equal}, so that
        the time taken does not reveal how much of a guess is right. Raises
        [Invalid_argument] if [realm] is not a valid header value.

        A request that did not come over TLS gets a [403 Forbidden], and [check]
        is not called. If the server is behind a proxy that runs TLS, set
        [tls_proxy] in its configuration ({!Httpd.Server.config}). [is_secure]
        is as for {!require_https}.
        To accept unencrypted requests, for instance on your own machine, pass
        [~is_secure:(fun _ -> true)]. *)

    val bearer_auth :
      ?is_secure:(S.request -> bool) ->
      ?realm:string ->
      check:(string -> bool S.io) ->
      t
    (** Accepts only the requests whose Bearer token passes [check]. The others
        get a [401 Unauthorized]. In [check], compare tokens with
        {!Navette_kit.Auth.constant_time_equal}. Raises [Invalid_argument] if
        [realm] is not a valid header value. Requests that did not come over TLS
        are refused, as with {!basic_auth}. *)

    val basic_auth_as :
      ?is_secure:(S.request -> bool) ->
      realm:string ->
      check:(user:string -> password:string -> 'a option S.io) ->
      'a Httpd.Server.Context.key ->
      t
    (** Like {!basic_auth}, and tells the handler who the user is. [check]
        returns what it knows of the user, or [None] to refuse the request. The
        handler finds it with the key: see {!Req.find}. *)

    val bearer_auth_as :
      ?is_secure:(S.request -> bool) ->
      ?realm:string ->
      check:(string -> 'a option S.io) ->
      'a Httpd.Server.Context.key ->
      t
    (** Like {!bearer_auth}, and tells the handler who the user is, as
        {!basic_auth_as} does:

        {[
          let user : user Httpd.Server.Context.key = Httpd.Server.Context.key ()
          let auth = Middleware.bearer_auth_as ~check:find_user_by_token user
          let whoami req = (* [Some u], behind [auth] *) Req.find user req
        ]} *)

    val recover : (S.request -> exn -> S.response S.io) -> t
    (** [recover f] calls [f] when the handler raises an exception, and sends
        the response that [f] returns. It does not catch [Out_of_memory],
        [Stack_overflow], or the exceptions that the driver uses for
        cancellation. *)

    val max_body_size : int -> t
    (** [max_body_size n] limits the bodies of requests to [n] bytes. A request
        whose [Content-Length] is larger gets a [413 Payload Too Large]. If the
        length is not known in advance, reading the body fails with [`Too_large]
        past the limit (see {!S.Body.set_limit}). Raises [Invalid_argument] if
        [n] is negative. *)

    val timeout :
      ?response:(S.request -> S.response) -> float -> S.handler -> S.handler
    (** [timeout d] gives the handler [d] seconds to return its response. After
        that, it cancels the handler, and the response is [response req], by
        default a [503]. The time to send the body does not count: the server's
        [write_timeout] limits it.

        Async cannot cancel, so the handler may go on; its response is then
        dropped. Raises [Invalid_argument] if [d] is not positive or is [1e9] or
        more. The request must come from a server (see {!S.Io.with_timeout}). *)

    val logger : (S.request -> S.response -> float -> unit) -> t
    (** [logger f] calls [f req resp seconds] once the handler has returned
        [resp], where [seconds] is the time it took. If [f] raises, the
        middleware releases any response stream and propagates the logging
        exception. To log the responses that {!recover} makes too, put
        [logger] before {!recover} in the list. *)

    val conditional : t
    (** Answers [304 Not Modified], without a body, when the client already has
        the current version of a response.

        It applies to [GET] and [HEAD] requests whose response is a [200]. It
        compares the [If-None-Match] header of the request with the [ETag] of
        the response. If the request has no [If-None-Match], it compares
        [If-Modified-Since] with [Last-Modified]. The handler still runs, and
        must set [ETag] or [Last-Modified]. If the response is a stream, its
        [release] function is called.

        It works before or after {!compress} in the list. After {!compress}, the
        responses that become a [304] are not compressed for nothing. *)
  end

  type route
  type route_handler = Req.t -> S.response S.io

  val route : Navette_kit.Method.t list -> string -> route_handler -> route
  (** [route methods pattern handler] is a route for the requests whose method
      is in [methods] and whose path matches [pattern].

      A pattern is a path. Its segments, the parts between ['/'], can be:

      - plain text: ["users"] matches ["users"], even if the client has
        percent-encoded some of it, as in ["%75sers"]. The router decodes
        each literal and each request segment once before comparing them;
      - a parameter: [":id"] matches any segment that is not empty;
      - a wildcard: ["*path"] matches the rest of the path, which may be empty
        or contain several segments. It must be the last segment.

      The handler finds the values of the parameters and the wildcard with
      {!Req.param}. They are percent-decoded. A path in which they contain an
      invalid [%] escape or a NUL byte does not match.

      The router tries the routes in the order of the list. It does not simplify
      paths: [/users/], [//users] and [/Users] do not match ["/users"].

      {b Security.} The value of a parameter can contain ['/'], which the client
      writes [%2F]. Check it before you use it as the name of a file.

      A wildcard also matches paths such as ["/admin%2Fkey"], ["//admin/key"]
      and ["/x/../admin/key"]. These are not under a {!scope} ["/admin"], so
      they do not go through its middleware. If a wildcard route can serve what
      the scope protects, it needs its own protection.

      Raises [Invalid_argument] if a wildcard is not the last segment. *)

  val get : string -> route_handler -> route
  val head : string -> route_handler -> route
  val post : string -> route_handler -> route
  val put : string -> route_handler -> route
  val patch : string -> route_handler -> route
  val delete : string -> route_handler -> route
  val options : string -> route_handler -> route

  val any : string -> route_handler -> route
  (** A route for any method. *)

  val scope : ?middlewares:Middleware.t list -> string -> route list -> route
  (** [scope ~middlewares prefix routes] puts [routes] under the path [prefix],
      and applies [middlewares] to them.

      The middleware is applied once, when {!to_handler} is called, and not for
      each request. If it keeps some state, such as a counter, all the routes of
      the scope share it.

      The middleware also runs for the paths under [prefix] that match no route,
      before [not_found]. So with [scope ~middlewares:[auth] "/admin"], a client
      without credentials cannot find out which paths exist under [/admin].

      If the middleware changes the target of a request, the router searches for
      the route again. If the new target is outside the scope, the result is
      [not_found].

      Scopes can be nested. If a path matches no route but is under several
      scopes, it goes through the middleware of the most deeply nested one, and
      of those around it. If two are nested as deeply, the first one in the list
      is used. A scope without routes is ignored. *)

  val to_handler : ?not_found:route_handler -> route list -> S.handler
  (** [to_handler routes] is a handler for the server, which calls the first
      route that matches the request. If the client sent a whole URL
      ([http://host/path]), the router uses its path.

      If no route matches both the path and the method:

      - a [HEAD] request uses the [GET] route for the path, if there is one. An
        {!any} route also accepts [HEAD], but only if it comes before the [GET]
        route;
      - an [OPTIONS] request gets a [204 No Content], with the methods of the
        path in the [Allow] header;
      - other methods get a [405 Method Not Allowed], with the same header.

      Both answers go through the middleware of the first route of the path,
      and their [Allow] header has only the methods of the routes under that
      same middleware: a client that this middleware lets through does not
      learn of routes that another one protects.

      If no route matches the path, the router calls [not_found]. By default, it
      sends a [404 Not Found]. *)
end
