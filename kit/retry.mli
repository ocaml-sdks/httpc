(** Retry timing helpers: idempotence check, [Retry-After] / [retry-after-ms],
    and exponential backoff with jitter. *)

val idempotent : Method.t -> bool
(** Whether [meth] is safe to retry on an ambiguous failure
    ({!Method.is_idempotent}). *)

val retry_after : now:float -> string -> float option
(** Alias for {!Date.retry_after}. *)

val retry_after_ms : string -> float option
(** Parses a [retry-after-ms] header value (non-negative finite milliseconds,
    integer or decimal) into seconds. Returns [None] if invalid or negative. *)

val retry_after_headers : now:float -> Headers.t -> float option
(** Extracts the server-requested retry delay in seconds from response headers,
    checking [retry-after-ms] first and falling back to [Retry-After]. *)

val backoff :
  ?jitter:(float -> float) ->
  ?multiplier:float ->
  initial:float ->
  max_delay:float ->
  int ->
  float
(** [backoff ~initial ~max_delay attempt] is the delay, in seconds, before
    retry number [attempt], counted from [1]: [initial] for the first, then
    [multiplier] (by default [2.]) times as long for each one after, up to
    [max_delay], and then passed through [jitter]. It is [0.] when [initial]
    or [max_delay] is not positive.

    By default, [jitter] keeps between 75% and 100% of the delay, drawn from
    a generator seeded from the system at each call, so that clients that
    failed together do not retry together. [~jitter:Fun.id] gives the delay
    itself, for tests. *)

val delay :
  ?jitter:(float -> float) ->
  ?multiplier:float ->
  ?retry_after:float ->
  initial:float ->
  max_delay:float ->
  int ->
  float
(** [delay ?retry_after ~initial ~max_delay attempt] is [retry_after], the
    server's delay, when it is given and finite (and [0.] when it is
    negative), or else {!backoff}. Whether a [retry_after] is too long to wait
    for is the caller's decision. *)
