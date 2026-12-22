(** What a response says of the client's rate limit, in the headers that
    APIs use: GitHub's [X-RateLimit-Remaining] and [X-RateLimit-Reset], the
    same without [X-] of the IETF's early drafts, and the current draft's
    [RateLimit] field (draft-ietf-httpapi-ratelimit-headers), such as
    [RateLimit: "default";r=50;t=30], or the middle drafts' dictionary,
    such as [RateLimit: limit=100, remaining=50, reset=30]. *)

type t = {
  remaining : float option;
      (** The requests, or quota units, left before the limit. *)
  reset : float option;
      (** When the limit resets, in seconds since the epoch. *)
}

val of_headers : now:float -> Headers.t -> t
(** [of_headers ~now headers] reads [remaining] and [reset] from
    [X-RateLimit-*], or else [RateLimit-*], or else the [RateLimit] field,
    each independently. Values are decimal numbers. A reset in
    [X-RateLimit-Reset] or [RateLimit-Reset] below 10{^9} (before 2001) is a
    number of seconds from [now], as the drafts have it, from 10{^12} on a
    time since the epoch in milliseconds, and otherwise in seconds, as
    GitHub has it. The [RateLimit] field's [t] and its dictionary's
    [reset] are always seconds from [now]; with several policies, the one
    with the least [r] counts. *)

val exhausted : t -> bool
(** Whether [remaining] is known and not positive. *)

val is_reported : string -> bool
(** Whether a header, by its name, says how the client is rate limited or
    identifies the request, which is worth logging: a name that contains
    [ratelimit] or [rate-limit] (GitHub's, the IETF's, Anthropic's...),
    [Retry-After] and [retry-after-ms], a request id ([request-id],
    [x-github-request-id], [x-amzn-requestid]...), or Cloudflare's [cf-ray].
    In any case. *)

val reported : Headers.t -> Headers.t
(** The headers that {!is_reported} keeps, their names in lowercase. *)
