(** Client sessions, for programs that send many requests to the same API.

    A session works with any driver. Apply {!Make} once, to yours:

    {[
      module Session = Httpc_session.Make (Httpc_eio)

      let user client name =
        let session =
          Session.create ~base_url:"https://api.example.com/" client
        in
        Session.request session `GET ("users/" ^ name)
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

(** A cache of responses, for {!Make.val-request}.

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

type retry = {
  max_retries : int;  (** The most retries for a request. [0] turns them off. *)
  initial_delay : float;
      (** Seconds before the first retry. Each one after that waits twice as
          long, up to [max_delay]. *)
  max_delay : float;
      (** The longest wait, in seconds. If the server asks for a longer one, the
          session does not retry, and returns the [429] or the [503]. *)
  jitter : (float -> float) option;
      (** A function that changes each delay, so that many clients do not retry
          at the same moment. [None] keeps 75% to 100% of the delay, at random
          (see {!Navette_kit.Retry.backoff}). *)
}
(** When a session sends a request again. It retries a request that was not
    sent. It also retries after a [429] or a [503], if the request is
    idempotent, that is, safe to send twice. It never sends a stream again. *)

val default_retry : retry
(** The default: 2 retries, after 0.5 s and 1 s. Change it with
    [{ default_retry with max_retries = 4 }]. Later versions may add fields.

    - [max_retries = 2]
    - [initial_delay = 0.5]
    - [max_delay = 30.]
    - [jitter = None] *)

module Make (C : Httpc.Client.S) : sig
  type t
  (** A session: a client and its settings. *)

  type auth =
    [ `Basic of string * string
    | `Bearer of string
    | `Bearer_provider of unit -> string C.io
    | `Headers of (string * string) list ]
  (** The session's credentials:

      - [`Basic (user, password)] and [`Bearer token] set the [Authorization]
        header;
      - [`Bearer_provider f] is like [`Bearer], for a token that expires. The
        session calls [f] before each attempt that gets the credentials, retries
        included, and not if the request has its own [Authorization] header. So
        [f] should keep its token until it expires. The time that [f] takes
        counts in the request's limits;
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
    ?cookies:Navette_kit.Cookie.Jar.t ->
    ?redirects:Navette_kit.Redirect.policy ->
    ?retry:retry ->
    ?headers_timeout:float ->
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
      - [cache]: a cache for {!val-request}. None by default.

      {b Redirects and retries}

      - [redirects]: which redirects to follow, by default
        {!Navette_kit.Redirect.default}. To follow none, pass
        [{ Navette_kit.Redirect.default with max = 0 }]. If a redirect would
        send the request's body to another origin, the request fails with
        [`Redirect_refused], unless [cross_origin_body] is set in the policy.
      - [retry]: when to send a request again, {!default_retry} by default.
      - [headers_timeout]: the most time, in seconds, that a request may take
        until the headers of its final response arrive, with all its attempts
        and the waits between them. The time to read the body does not count. No
        limit by default. A request can give a shorter one, but not a longer
        one.
      - [now]: the current time in seconds since 1970, for cookies and for the
        dates in [Retry-After]. [Unix.gettimeofday] by default.

      {b Functions that the session calls}

      - [on_response]: called with the status and the headers of every response,
        including redirects and the responses that lead to a retry.
      - [on_retry]: called before the wait for a retry, with the number of the
        attempt that failed, starting from 1, and the delay in seconds.
      - [prepare]: called last before each attempt, to change the request, for
        instance to sign it. For a token that expires, [`Bearer_provider] is
        simpler. [prepare] is also called after a
        redirect to another origin, so check [trusted] before you add a
        credential. With a cache, changing the resource can cause a second
        call to [prepare] before sending the request (see {!val-request}). *)

  val with_ :
    ?base_url:string option ->
    ?headers:(string * string) list ->
    ?auth:auth option ->
    ?redirects:Navette_kit.Redirect.policy ->
    ?retry:retry ->
    ?headers_timeout:float option ->
    ?on_response:(status:int -> headers:(string * string) list -> unit) ->
    ?on_retry:(attempt:int -> delay:float -> unit) ->
    ?prepare:(request -> request C.io) ->
    ?cache:Cache.t option ->
    t ->
    t
  (** [with_ session] is a session with the same client and cookie jar as
      [session], but with other settings. The settings that you do not give are
      those of [session].

      - [base_url], [auth], [headers_timeout] and [cache] take an option, so
        that you can remove them. For example, [~auth:None] suits URLs that are
        already signed.
      - [headers] are added to those of [session], and replace those of the same
        name.
      - [on_response] and [on_retry] are called after those of [session], and do
        not replace them. *)

  type part_data =
    | Data of string
    | Data_stream of {
        length : int64 option;
        next : unit -> string option C.io;
        release : unit -> unit;
      }
        (** Data given piece by piece, with the [next] and [release] of
            {!Httpc.Client.S.type-body}. [release] is called once, after the
            part's last piece, or when the request ends before that. *)

  type stream_part = {
    name : string;
    filename : string option;
    content_type : string option;
    data : part_data;
  }
  (** A part of a {!Multipart_stream}. *)

  type body =
    | Empty
    | String of { content_type : string; data : string }
    | Form of (string * string) list
    | Json of string  (** A string that already contains JSON. *)
    | Multipart of Navette_kit.Multipart.part list
    | Multipart_stream of stream_part list
        (** A multipart body that is not held in memory, for large files. If
            every [Data_stream] has a [length], the body is sent with its
            length, and otherwise in chunks. A part that is not as long as it
            says fails the request.

            It is a stream, so the session never sends it again, for a retry or
            a redirect. Nothing checks that the data does not contain the
            boundary, which is random unless [create] was given one. *)
    | Stream of {
        content_type : string;
        length : int64 option;
        next : unit -> string option C.io;
        release : unit -> unit;
      }
        (** A body sent piece by piece. Use {!val-stream} to build one. [next]
            and [release] are those of {!Httpc.Client.S.type-body}: [release] is
            called exactly once, even if the request is never sent. If [prepare]
            wraps [next], [release] is still called. *)

  val stream :
    content_type:string ->
    ?length:int64 ->
    ?release:(unit -> unit) ->
    (unit -> string option C.io) ->
    body
  (** [stream ~content_type ?length ?release next] is
      [Stream { content_type; length; next; release }]. By default, the length
      is unknown and [release] does nothing. *)

  type 'body response_of = {
    status : int;
    headers : (string * string) list;
    body : 'body;
    url : string;  (** The URL of this response, after any redirects. *)
  }

  type response = C.Body.t response_of
  (** A response whose body arrives as it is read. *)

  type error =
    [ `Http of Httpc.Client.error
    | `Too_many_redirects of string
    | `Redirect_refused of string ]
  (** In [`Http e], [e.sent] is [true] if any attempt was sent: the one that
      failed, or an earlier one, answered by a redirect or a retried status.
      Later versions may add cases, so a match on it should end with a case for
      the others. *)

  val error_to_string : error -> string
  (** A message that can go in a log: the secrets in its URLs are hidden with
      {!Navette_kit.Url.redact}. The URL in [`Too_many_redirects] itself still
      contains them. *)

  val request :
    t ->
    ?query:(string * string) list ->
    ?headers:(string * string) list ->
    ?body:body ->
    ?start_timeout:float ->
    ?attempt_timeout:float ->
    ?headers_timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?total_timeout:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    ?max:int ->
    Httpc.Client.meth ->
    string ->
    (string response_of, error) result C.io
  (** [request t meth url] sends a request, follows redirects, retries if
      needed, and returns the final response with its whole body, as a string.
      Any status gives [Ok], even a [404] or a [500]. With [max], a body longer
      than [max] bytes is an error; without it, there is no limit. The other
      optional arguments are those of {!with_response}.

      {b With a cache}

      The cache serves [GET] requests without a body. If the {!Cache} has a
      response to the same URL, with the same headers, credentials and cookies,
      the session asks the server whether it is still current. If so,
      [request] returns the stored response, with its headers updated.
      [on_response] still sees the [304].

      The session stores a response if all of these are true:

      - its status is 2xx;
      - it has an [ETag] or a [Last-Modified] header;
      - it has neither [Cache-Control: no-store] nor [Vary: *];
      - it did not come after a redirect;
      - the cookies did not change since the call, as when a response that is
        retried sets one.

      With a [prepare] function or a [`Bearer_provider], the response must have
      an [ETag]. The session cannot tell which user a request is for when these
      functions give the credentials, so two users can share a stored response.
      With an [ETag], the server compares versions, and notices the difference.
      With only a date, it could answer that nothing has changed, and one user
      would get the response of another.

      The session bypasses the cache if the request has its own [If-None-Match]
      or [If-Modified-Since] header, or if [prepare] changes the method, URL,
      [Host] or either conditional header. If [prepare] changes the method,
      URL or [Host] of a request with a cache validator, the session calls
      it again without that validator so it can sign the new request. *)

  val with_response :
    t ->
    ?query:(string * string) list ->
    ?headers:(string * string) list ->
    ?body:body ->
    ?start_timeout:float ->
    ?attempt_timeout:float ->
    ?headers_timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?total_timeout:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    Httpc.Client.meth ->
    string ->
    (response -> ('a, Httpc.Client.error) result C.io) ->
    ('a, error) result C.io
  (** [with_response t meth url f] is like {!val-request}, but gives the final
      response to [f], which can read its body piece by piece. When [f] returns,
      the session frees the connection, even if [f] did not read the whole body.
      The result is [f]'s: an error that it returns, such as one of
      {!C.Body.to_string}, becomes [`Http e], and is never retried.
      It does not use the cache.

      [query] is added after the query that [url] may already have.
      [headers_timeout] limits the time, in seconds, until the headers of the
      final response arrive. It covers [prepare], waiting for a connection,
      opening it, retries and redirects. [total_timeout] limits the total time,
      including the reading of the body. [start_timeout],
      [attempt_timeout], [response_timeout] and [read_timeout] limit each
      attempt, as in
      {!Httpc.Client.S.with_response}. For a response that may stay quiet for
      long, such as server-sent events, pass a larger [read_timeout] than the
      client's, or [infinity]. [idempotent] says whether the request
      is safe to send twice. By default, it depends on the method
      ({!Navette_kit.Method.is_idempotent}). Set it to [true] for a [POST] with
      an [Idempotency-Key] header, for instance. *)

  val send :
    t ->
    ?query:(string * string) list ->
    ?headers:(string * string) list ->
    ?body:body ->
    ?start_timeout:float ->
    ?attempt_timeout:float ->
    ?headers_timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?total_timeout:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    Httpc.Client.meth ->
    string ->
    (response, error) result C.io
  (** [send t meth url] is like {!with_response}, but returns the final
      response, so that you can read its body later. You must read the body to
      its end, or call {!C.Body.abort}, to free the connection. *)

  val upgrade :
    t ->
    ?query:(string * string) list ->
    ?headers:(string * string) list ->
    ?start_timeout:float ->
    ?attempt_timeout:float ->
    ?headers_timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    protocol:string ->
    Httpc.Client.meth ->
    string ->
    ( [ `Upgraded of C.Upgraded.t | `Response of C.response ],
      Httpc.Client.error )
    result
    C.io
  (** [upgrade t ~protocol meth url] switches a connection to another protocol,
      as {!C.upgrade} does, with the session's base URL, headers, credentials,
      cookies and [prepare]. A URL may start with [ws://] or [wss://], which
      mean [http://] and [https://]. For a WebSocket, with [navette-ws]:

      {[
        Ws.connect_with (fun ~headers ~protocol ->
            Session.upgrade session ~headers ~protocol `GET "events")
      ]}

      The request is sent once: the session follows no redirect and does not
      retry, but returns the server's [`Response], whose body must be read to
      its end or aborted. [prepare] does not see the [Connection] and [Upgrade]
      headers, which httpc adds. *)

  val header : _ response_of -> string -> string option
  (** The value of the first header of this name, in any case. *)

  val content_type : _ response_of -> Navette_kit.Media_type.t option
  (** The [Content-Type] of the response, if it has a valid one. *)

  val links : _ response_of -> Navette_kit.Link.t list
  (** The links in the [Link] headers of the response (RFC 8288), which many
      APIs use to give the next page. *)
end
