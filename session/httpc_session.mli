(** High-level HTTP client sessions over any {!Httpc.Client.S} driver.

    Instantiate once for your runtime:

    {[
      module Session = Httpc_session.Make (Httpc_eio)
    ]}

    Sessions layer base URL resolution, default headers, credentials, RFC 6265
    cookies, safe redirect following, idempotent retries with [Retry-After] /
    [retry-after-ms], encoded bodies (form, JSON, multipart), observability
    hooks, and a per-attempt [prepare] hook (for request signers such as AWS
    SigV4) on top of {!Httpc.Client.S} and {!Navette_kit}. URLs are plain
    strings so nothing is re-encoded behind the caller's back; if you use the
    [uri] opam package, pass [Uri.to_string u] (without [userinfo]
    credentials). *)

(** A store of responses to revalidate, for {!Make.get_string}.

    A session with a cache sends a [GET] whose response it has stored with
    [If-None-Match] or [If-Modified-Since] ({!Navette_kit.Conditional}), and
    answers a [304] with the stored response. It always asks the server,
    and so never gives an outdated response: it saves the bytes of a
    response that has not changed, and, with APIs such as GitHub's that do
    not count a [304] against the rate limit, the quota. *)
module Cache : sig
  type t
  (** Safe to share between sessions, across threads and OCaml 5 domains. *)

  val create : ?size:int -> ?max_body:int -> unit -> t
  (** [create ()] is an empty cache that keeps at most [size] responses
      (by default 256), the least recently used going first, each of a
      body of at most [max_body] bytes (by default 1 MiB): up to
      [size * max_body] bytes of bodies, 256 MiB by default. Raises
      [Invalid_argument] if either is negative. *)
end

module Make (C : Httpc.Client.S) : sig
  type t
  (** A configured session wrapping a {!C.t} client pool. *)

  type auth =
    [ `Basic of string * string
    | `Bearer of string
    | `Headers of (string * string) list ]
  (** Session credentials:
      - [`Basic (user, password)] sets [Authorization: Basic ...];
      - [`Bearer token] sets [Authorization: Bearer ...];
      - [`Headers hs] sets custom credential headers (such as [x-api-key] or
        [api-key]).

      All credential headers — including custom [`Headers] — are automatically
      stripped on cross-origin redirects, whatever the redirect policy's
      [credentials]. With a [base_url], they go only to its origin: a request
      to an absolute URL elsewhere is sent without them. *)

  type prepared_body =
    [ `Empty
    | `String of string
    | `Stream of int64 option * (unit -> string option C.io) ]

  type request = {
    meth : Httpc.Client.meth;
    url : string;  (** Absolute URL, query included. *)
    headers : (string * string) list;
        (** Final headers before sending, with [Host] and known
            [Content-Length] set so a [prepare] signer sees every header that
            will go on the wire. *)
    body : prepared_body;
    trusted : bool;
        (** Whether the session sends its own credentials ([auth], and the
            default headers that hold one) with this request: the URL is
            on the origin of [base_url], if there is one, and no redirect
            has led to another origin. A hook that adds a credential, such
            as a refreshed token, should add it only if [trusted]; a
            signer, whose signature is for the request's own host, may
            sign every request. Changing it has no effect. *)
  }
  (** The final request passed to [~prepare] on every attempt (including
      after redirects and before retries). *)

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
  (** [create client] builds a session over [client].

      - [base_url]: optional absolute base URL used to resolve relative URLs,
        as RFC 3986 does: with ["https://api.test/v1"], ["users"] gives
        [/users], and ["/users"] drops [/v1] in any case. End the base with
        [/] and give paths without one in front: ["https://api.test/v1/"]
        and ["users"] give [/v1/users].
      - [headers]: default headers merged into every request (per-request
        headers win). Those that hold a credential, by the redirect policy's
        [credentials], follow the rule of [auth].
      - [auth]: credentials sent with requests, to the origin of [base_url]
        only if there is one, and automatically stripped across origins on
        redirects. To send credentials elsewhere, give them in the request's
        own [headers], or use a session without [base_url].
      - [cookies]: optional {!Navette_kit.Cookie.Jar.jar}; cookies are stored
        from every response (redirects included) and attached to matching
        requests.
      - [redirects]: redirect policy (defaults to {!Navette_kit.Redirect.default};
        pass [{ Navette_kit.Redirect.default with max = 0 }] to disable
        redirects). A redirect to another origin that would carry the
        request's body is refused ([`Redirect_refused]) unless the
        policy's [cross_origin_body] allows it.
      - [retries]: maximum number of retries on unsent errors and idempotent
        [429]/[503] responses (default [2]).
      - [retry_base] / [retry_cap]: exponential backoff parameters in seconds
        (defaults [0.5] and [30.]): the first retry waits [retry_base], each
        one after twice as long, up to [retry_cap]. A [Retry-After] / [retry-after-ms] delay
        longer than [retry_cap] is not slept; the [429]/[503] response is
        returned immediately.
      - [max_elapsed]: optional total time budget in seconds across all
        attempts and retry sleeps (no retry starts once exceeded).
      - [jitter]: optional backoff jitter function (by default, keeps 75% to
        100% of the delay; see {!Navette_kit.Retry.backoff}).
      - [now]: wall-clock Unix timestamp source for cookies and HTTP-date
        [Retry-After] (defaults to [Unix.gettimeofday]).
      - [boundary]: generator for multipart boundaries (random by default).
      - [on_response]: callback invoked with the status and headers of every
        received HTTP response (redirects and retries included).
      - [on_retry]: callback invoked before sleeping for a retry, with the
        1-based attempt number that failed and the delay in seconds.
      - [prepare]: hook run last on every attempt, after redirect and retry
        decisions, for request signing or token refresh. It runs for every
        URL, after a redirect to another origin too: a hook that adds a
        credential should look at the request's [trusted].
      - [cache]: a store of responses that {!get_string} revalidates (none by
        default). *)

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
  (** [with_ session] derives a lightweight session sharing [session]'s
      underlying {!C.t} connection pool and cookie jar with overridden
      settings.

      - [base_url] and [auth] take [option] values so callers can clear them
        (for example, [~auth:None] for pre-signed URLs).
      - [headers] are merged on top of [session]'s headers (same-named headers
        replace the parent's).
      - [on_response] and [on_retry] compose on top of [session]'s callbacks
        (parent runs first, then child). *)

  type body =
    | Empty
    | String of { content_type : string; data : string }
    | Form of (string * string) list
    | Json of string  (** Already JSON-encoded by the caller. *)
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
    url : string;  (** Final URL after any redirects. *)
  }

  type error =
    [ `Http of Httpc.Client.error
    | `Too_many_redirects of string
    | `Redirect_refused of string ]

  val error_to_string : error -> string
  (** A message for a log, with the URL of [`Too_many_redirects] redacted
      ({!Navette_kit.Url.redact}). The variant holds the URL as it was; a
      [`Redirect_refused] message quotes a [Location] redacted. *)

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
  (** [request t meth url f] executes a scoped request (releasing redirect
      bodies and the final body automatically) and passes the final response
      to [f]. [idempotent] overrides {!Navette_kit.Method.is_idempotent} (for
      example, [~idempotent:true] on a [POST] with an [Idempotency-Key]
      header). [deadline] caps the entire operation (retries, redirects,
      headers, and reading the body). *)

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
  (** [send t meth url] follows redirects and retries as {!val-request} does
      (aborting intermediate redirect/retry bodies automatically), then returns
      the final {!response} with its body open for streaming. The caller owns
      [resp.body] and must read it to its end or call {!C.Body.abort}. *)

  val get_string :
    t ->
    ?query:(string * string) list ->
    ?headers:(string * string) list ->
    ?max:int ->
    ?timeout:float ->
    string ->
    (int * string, error) result C.io
  (** [get_string t url] sends a [GET] and returns [(status, body)]. Non-2xx
      statuses are returned as [Ok (status, body)], not errors.

      With a {!Cache}, a stored response to the same URL, with the same
      headers, credentials and cookies, is revalidated, and a [304] gives
      it, its headers refreshed: [on_response] sees the [304], and
      [get_string] the stored status and body. A 2xx with an [ETag] or a
      [Last-Modified], and without [Cache-Control: no-store] or [Vary: *],
      is stored, unless it came from another URL after a redirect. With a
      [prepare] hook, whose changes the key cannot hold (a signature
      differs at each attempt), only a response with an [ETag] is stored:
      an [ETag] names one representation, while [If-Modified-Since] would
      take another user's version, as old, for unchanged. A request with
      its own [If-None-Match] or [If-Modified-Since] is left alone. *)

  val post_json :
    t ->
    ?query:(string * string) list ->
    ?headers:(string * string) list ->
    ?max:int ->
    ?timeout:float ->
    string ->
    string ->
    (int * string, error) result C.io
  (** [post_json t url json] sends a [POST] with [application/json] body and
      returns [(status, body)]. *)

  val header : response -> string -> string option
  (** Case-insensitive lookup of the first response header of this name. *)

  val content_type : response -> Navette_kit.Media_type.t option
  (** Parsed [Content-Type] header of the response, if present and valid. *)

  val links : response -> Navette_kit.Link.t list
  (** Parsed [Link] headers of the response (RFC 8288). *)
end
