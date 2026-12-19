(** High-level HTTP client sessions over any {!Httpc.Client.S} driver.

    Instantiate once for your runtime:

    {[
      module Session = Httpc_session.Make (Httpc_eio)
    ]}

    Sessions layer base URL resolution, default headers, credentials, RFC 6265
    cookies, safe redirect following, idempotent retries with [Retry-After],
    encoded bodies (form, JSON, multipart), and a per-attempt [prepare] hook
    (for request signers such as AWS SigV4) on top of {!Httpc.Client.S} and
    {!Navette_kit}. URLs are plain strings so nothing is re-encoded behind
    the caller's back; if you use the [uri] opam package, pass
    [Uri.to_string u] (without [userinfo] credentials). *)

module Make (C : Httpc.Client.S) : sig
  type t
  (** A configured session wrapping a {!C.t} client pool. *)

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
  }
  (** The final request passed to [~prepare] on every attempt (including
      after redirects and before retries). *)

  val create :
    ?base_url:string ->
    ?headers:(string * string) list ->
    ?auth:[ `Basic of string * string | `Bearer of string ] ->
    ?cookies:Navette_kit.Cookie.Jar.jar ->
    ?redirects:Navette_kit.Redirect.policy ->
    ?retries:int ->
    ?retry_base:float ->
    ?retry_cap:float ->
    ?jitter:(float -> float) ->
    ?now:(unit -> float) ->
    ?boundary:(unit -> string) ->
    ?prepare:(request -> request C.io) ->
    C.t ->
    t
  (** [create client] builds a session over [client].

      - [base_url]: optional absolute base URL used to resolve relative URLs.
      - [headers]: default headers merged into every request (per-request
        headers win).
      - [auth]: [`Basic (user, password)] or [`Bearer token] credentials sent
        as an [Authorization] header (automatically stripped across origins on
        redirects).
      - [cookies]: optional {!Navette_kit.Cookie.Jar.jar}; cookies are stored
        from every response (redirects included) and attached to matching
        requests.
      - [redirects]: redirect policy (defaults to {!Navette_kit.Redirect.default};
        pass [{ Navette_kit.Redirect.default with max = 0 }] to disable
        redirects).
      - [retries]: maximum number of retries on unsent errors and idempotent
        [429]/[503] responses (default [2]).
      - [retry_base] / [retry_cap]: exponential backoff parameters in seconds
        (defaults [0.5] and [30.]). A [Retry-After] delay longer than
        [retry_cap] is not slept; the [429]/[503] response is returned
        immediately.
      - [jitter]: optional backoff jitter function (defaults to full jitter).
      - [now]: wall-clock Unix timestamp source for cookies and HTTP-date
        [Retry-After] (defaults to [Unix.gettimeofday]).
      - [boundary]: generator for multipart boundaries (random by default).
      - [prepare]: hook run last on every attempt, after redirect and retry
        decisions, for request signing or token refresh. *)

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

  val request :
    t ->
    ?query:(string * string) list ->
    ?headers:(string * string) list ->
    ?body:body ->
    ?timeout:float ->
    ?decompress:bool ->
    Httpc.Client.meth ->
    string ->
    (response -> 'a C.io) ->
    ('a, error) result C.io
  (** [request t meth url f] executes a scoped request (releasing redirect
      bodies and the final body automatically) and passes the final response
      to [f]. *)

  val get_string :
    t ->
    ?query:(string * string) list ->
    ?headers:(string * string) list ->
    ?max:int ->
    ?timeout:float ->
    string ->
    (int * string, error) result C.io
  (** [get_string t url] sends a [GET] and returns [(status, body)]. Non-2xx
      statuses are returned as [Ok (status, body)], not errors. *)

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
