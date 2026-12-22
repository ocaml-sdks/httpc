(** Rate limits: how many requests a client may still send, according to the
    headers of a response. Servers use several forms, all supported here:

    - [X-RateLimit-Remaining] and [X-RateLimit-Reset], as GitHub does;
    - [RateLimit-Remaining] and [RateLimit-Reset], from early IETF drafts;
    - [RateLimit: limit=100, remaining=50, reset=30], from later drafts;
    - [RateLimit: "default";r=50;t=30], from the current draft
      (draft-ietf-httpapi-ratelimit-headers). *)

type t = {
  remaining : float option;
      (** The requests, or quota units, left before the limit. *)
  reset : float option;
      (** When the limit resets, in seconds since the epoch. *)
}

val of_headers : now:float -> Headers.t -> t
(** [of_headers ~now headers] reads each field from the first of these that has
    it: [X-RateLimit-*], [RateLimit-*], then [RateLimit].

    [X-RateLimit-Reset] and [RateLimit-Reset] do not say what their number
    means, so its size decides:

    - below 10{^9}, it is a number of seconds from [now], as in the drafts;
    - below 10{^12}, it is a time in seconds since the epoch, as with GitHub;
    - from there on, it is a time in milliseconds since the epoch.

    In [RateLimit], the time is always in seconds from [now]. If the header
    lists several limits, the one with the fewest requests left is used. *)

val exhausted : t -> bool
(** Whether no request is left: [remaining] is known, and is zero or
    negative. *)

val is_reported : string -> bool
(** Whether a header with this name, in any case, is useful in a log, because it
    is about rate limits or identifies the request: a name that contains
    [ratelimit] or [rate-limit], [Retry-After] and [retry-after-ms], a request
    id ([request-id], [x-github-request-id], [x-amzn-requestid]...), or
    Cloudflare's [cf-ray]. *)

val reported : Headers.t -> Headers.t
(** The headers for which {!is_reported} is [true], with their names in
    lowercase. *)
