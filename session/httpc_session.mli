(** Client sessions, for programs that send many requests to the same API.

    A session works with any driver. Apply {!Make} once, to yours:

    {[
      module Session = Httpc_session.Make (Httpc_eio)
    ]}

    A session uses a client ({!Httpc.Client.S}), and adds:

    - a base URL, default headers and credentials;
    - cookies;
    - redirects, followed without giving the credentials to another origin;
    - retries, which respect the [Retry-After] and [retry-after-ms] headers;
    - form, JSON and multipart bodies;
    - functions of yours, called after each response, before each retry, and
      before each attempt, for instance to sign the request.

    An origin is a scheme, a host and a port.

    URLs are plain strings, and the session never rewrites them. If you use the
    [uri] package, convert its URLs with [Uri.to_string]. They must not contain
    a user name or a password. *)

(** A cache of responses, for {!Make.get_string}.

    For each request, the session asks the server whether the stored response is
    still current, with [If-None-Match] or [If-Modified-Since]
    ({!Navette_kit.Conditional}). If the server answers [304 Not Modified], the
    session returns the stored response.

    Since the server is always asked, the cache never gives an outdated
    response. It saves the download of a response that has not changed. Some
    APIs, such as GitHub's, also do not count a [304] against the rate limit. *)
module Cache : sig
  type t
  (** A cache. Several sessions, threads and domains can share one. *)

  val create : ?size:int -> ?max_body:int -> unit -> t
  (** [create ()] is an empty cache. It keeps at most [size] responses (256 by
      default), and removes the least recently used ones first. It does not
      store a body larger than [max_body] bytes (1 MiB by default). So the
      bodies take at most [size * max_body] bytes, 256 MiB by default. Raises
      [Invalid_argument] if either is negative. *)
end

module Make (C : Httpc.Client.S) : sig
  type t
  (** A session: a client and its settings. *)

  type auth =
    [ `Basic of string * string
    | `Bearer of string
    | `Headers of (string * string) list ]
  (** The session's credentials:

      - [`Basic (user, password)] and [`Bearer token] set the [Authorization]
        header;
      - [`Headers hs] sets other headers that contain credentials, such as
        [x-api-key].

      If the session has a [base_url], the credentials are only sent to its
      origin. A redirect to another origin never gets them, even with
      [`Headers], and whatever the [credentials] field of the redirect policy
      says. *)

  type prepared_body =
    [ `Empty
    | `String of string
    | `Stream of int64 option * (unit -> string option C.io) ]

  type request = {
    meth : Httpc.Client.meth;
    url : string;  (** The absolute URL, with its query. *)
    headers : (string * string) list;
        (** All the headers of the request, so that [prepare] can sign them.
            They include [Host], and [Content-Length] if the length is known.
            Only [Accept-Encoding], which httpc adds to decompress, may be
            missing. *)
    body : prepared_body;
    trusted : bool;
        (** Whether the session sends its own credentials with this request.
            This is [true] if the URL has the origin of [base_url], or there is
            no [base_url], and no redirect has led to another origin.

            If [prepare] adds a credential, such as a token, it should do so
            only when [trusted] is [true]. If it signs the request, it may sign
            them all, since a signature is only valid for one host. Changing
            this field has no effect. *)
  }
  (** A request that is about to be sent, as [prepare] receives it. *)

  val create :
    ?base_url:string ->
    ?headers:(string * string) list ->
    ?auth:auth ->
    ?cookies:Navette_kit.Cookie.Jar.jar ->
    ?redirects:Navette_kit.Redirect.policy ->
    ?retries:int ->
    ?retry_base:float ->
    ?retry_cap:float ->
    ?max_elapsed:float ->
    ?jitter:(float -> float) ->
    ?now:(unit -> float) ->
    ?boundary:(unit -> string) ->
    ?on_response:(status:int -> headers:(string * string) list -> unit) ->
    ?on_retry:(attempt:int -> delay:float -> unit) ->
    ?prepare:(request -> request C.io) ->
    ?cache:Cache.t ->
    C.t ->
    t
  (** [create client] makes a session that sends its requests with [client].

      {b Requests}

      - [base_url]: the URL that relative URLs start from, following RFC 3986.
        Usually, you want it to end with [/], and the relative URLs not to
        start with one: ["https://api.test/v1/"] and ["users"] give
        [https://api.test/v1/users]. Without the final [/], ["users"] would
        replace [v1]. A relative URL that starts with [/] replaces the whole
        path.
      - [headers]: headers added to every request. If a request has a header of
        the same name, the request's is used. Those that contain a credential,
        according to the redirect policy's [credentials], are sent to the same
        places as [auth].
      - [auth]: credentials added to requests. With a [base_url], they are only
        sent to its origin. To send credentials elsewhere, put them in the
        [headers] of the request, or use a session without [base_url].
      - [cookies]: a cookie jar. The session stores the cookies of every
        response, including redirects, and sends them with the requests that
        they match. By default, cookies are ignored.
      - [boundary]: a function that returns the boundary of multipart bodies.
        By default, it is random.
      - [cache]: a cache for {!get_string}. None by default.

      {b Redirects and retries}

      - [redirects]: which redirects to follow, by default
        {!Navette_kit.Redirect.default}. To follow none, pass
        [{ Navette_kit.Redirect.default with max = 0 }]. If a redirect would
        send the request's body to another origin, the request fails with
        [`Redirect_refused], unless [cross_origin_body] is set in the policy.
      - [retries]: the most retries for a request, [2] by default. The session
        retries a request that was not sent. It also retries after a [429] or a
        [503], if the request is idempotent, that is, safe to send twice.
      - [retry_base] and [retry_cap]: the first retry waits [retry_base]
        seconds ([0.5] by default). Each one after that waits twice as long, up
        to [retry_cap] seconds ([30.] by default). If the server asks for a
        longer wait than [retry_cap], the session does not retry, and returns
        the [429] or the [503].
      - [max_elapsed]: the most time, in seconds, that a request may take until
        the headers of its final response arrive, with all its attempts and the
        waits between them. The time to read the body does not count. No limit
        by default.
      - [jitter]: a function that changes each delay, so that many clients do
        not retry at the same moment. By default, it keeps 75% to 100% of the
        delay, at random (see {!Navette_kit.Retry.backoff}).
      - [now]: the current time in seconds since 1970, for cookies and for the
        dates in [Retry-After]. [Unix.gettimeofday] by default.

      {b Functions that the session calls}

      - [on_response]: called with the status and the headers of every response,
        including redirects and the responses that lead to a retry.
      - [on_retry]: called before the wait for a retry, with the number of the
        attempt that failed, starting from 1, and the delay in seconds.
      - [prepare]: called last before each attempt, to change the request, for
        instance to sign it or to add a fresh token. It is also called after a
        redirect to another origin, so check [trusted] before you add a
        credential. With a cache, changing the resource can cause a second
        call to [prepare] before sending the request (see {!get_string}). *)

  val with_ :
    ?base_url:string option ->
    ?headers:(string * string) list ->
    ?auth:auth option ->
    ?redirects:Navette_kit.Redirect.policy ->
    ?retries:int ->
    ?retry_base:float ->
    ?retry_cap:float ->
    ?max_elapsed:float option ->
    ?on_response:(status:int -> headers:(string * string) list -> unit) ->
    ?on_retry:(attempt:int -> delay:float -> unit) ->
    ?prepare:(request -> request C.io) ->
    ?cache:Cache.t option ->
    t ->
    t
  (** [with_ session] is a session with the same client and cookie jar as
      [session], but with other settings. The settings that you do not give are
      those of [session].

      - [base_url], [auth], [max_elapsed] and [cache] take an option, so that
        you can remove them. For example, [~auth:None] suits URLs that are
        already signed.
      - [headers] are added to those of [session], and replace those of the same
        name.
      - [on_response] and [on_retry] are called after those of [session], and do
        not replace them. *)

  type body =
    | Empty
    | String of { content_type : string; data : string }
    | Form of (string * string) list
    | Json of string  (** A string that already contains JSON. *)
    | Multipart of Navette_kit.Multipart.part list
    | Stream of {
        content_type : string;
        length : int64 option;
        next : unit -> string option C.io;
      }

  type response = {
    status : int;
    headers : (string * string) list;
    body : C.Body.t;
    url : string;  (** The URL of this response, after any redirects. *)
  }

  type error =
    [ `Http of Httpc.Client.error
    | `Too_many_redirects of string
    | `Redirect_refused of string ]
  (** In [`Http e], [e.sent] is [true] if any attempt was sent: the one that
      failed, or an earlier one, answered by a redirect or a retried status. *)

  val error_to_string : error -> string
  (** A message that can go in a log: the secrets in its URLs are hidden with
      {!Navette_kit.Url.redact}. The URL in [`Too_many_redirects] itself still
      contains them. *)

  val request :
    t ->
    ?query:(string * string) list ->
    ?headers:(string * string) list ->
    ?body:body ->
    ?timeout:float ->
    ?deadline:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    Httpc.Client.meth ->
    string ->
    (response -> 'a C.io) ->
    ('a, error) result C.io
  (** [request t meth url f] sends a request, follows redirects, retries if
      needed, and gives the final response to [f]. When [f] returns, the session
      frees the connection, even if [f] did not read the whole body.

      [query] is added after the query that [url] may already have. [timeout]
      limits the time, in seconds, until the headers of the final response
      arrive. It covers [prepare], waiting for a connection, opening it,
      retries and redirects. [deadline] limits the total time, including
      the reading of the body. [idempotent] says whether
      the request is safe to send twice. By default, it depends on the method
      ({!Navette_kit.Method.is_idempotent}). Set it to [true] for a [POST] with
      an [Idempotency-Key] header, for instance. *)

  val send :
    t ->
    ?query:(string * string) list ->
    ?headers:(string * string) list ->
    ?body:body ->
    ?timeout:float ->
    ?deadline:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    Httpc.Client.meth ->
    string ->
    (response, error) result C.io
  (** [send t meth url] is like {!val-request}, but returns the final response,
      so that you can read its body later. You must read the body to its end, or
      call {!C.Body.abort}, to free the connection. *)

  val get_string :
    t ->
    ?query:(string * string) list ->
    ?headers:(string * string) list ->
    ?max:int ->
    ?timeout:float ->
    string ->
    (int * string, error) result C.io
  (** [get_string t url] sends a [GET] and returns the status and the body. Any
      status gives [Ok], even a [404] or a [500]. With [max], a body longer than
      [max] bytes is an error.

      {b With a cache}

      If the {!Cache} has a response to the same URL, with the same headers,
      credentials and cookies, the session asks the server whether it is still
      current. If so, [get_string] returns the stored status and body, and
      updates the stored headers. [on_response] still sees the [304].

      The session stores a response if all of these are true:

      - its status is 2xx;
      - it has an [ETag] or a [Last-Modified] header;
      - it has neither [Cache-Control: no-store] nor [Vary: *];
      - it did not come after a redirect;
      - the cookies did not change since the call, as when a response that is
        retried sets one.

      With a [prepare] function, the response must have an [ETag]. The session
      cannot tell which user a request is for when [prepare] adds the
      credentials, so two users can share a stored response. With an [ETag],
      the server compares versions, and notices the difference. With only a
      date, it could answer that nothing has changed, and one user would get
      the response of another.

      The session bypasses the cache if the request has its own [If-None-Match]
      or [If-Modified-Since] header, or if [prepare] changes the method, URL,
      [Host] or either conditional header. If [prepare] changes the method,
      URL or [Host] of a request with a cache validator, the session calls
      it again without that validator so it can sign the new request. *)

  val post_json :
    t ->
    ?query:(string * string) list ->
    ?headers:(string * string) list ->
    ?max:int ->
    ?timeout:float ->
    string ->
    string ->
    (int * string, error) result C.io
  (** [post_json t url json] sends [json], a string that already contains JSON,
      in a [POST]. It returns the status and the body, like {!get_string}. *)

  val header : response -> string -> string option
  (** The value of the first header of this name, in any case. *)

  val content_type : response -> Navette_kit.Media_type.t option
  (** The [Content-Type] of the response, if it has a valid one. *)

  val links : response -> Navette_kit.Link.t list
  (** The links in the [Link] headers of the response (RFC 8288), which many
      APIs use to give the next page. *)
end
