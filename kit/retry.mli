(** When to send a request again after a failure: whether its method allows it,
    how long the server asks to wait, and how long to wait otherwise. *)

val idempotent : Method.t -> bool
(** Whether a request with this method can be sent again when the server may
    already have processed it ({!Method.is_idempotent}). *)

val retry_after : now:float -> string -> float option
(** The same as {!Date.retry_after}. *)

val retry_after_ms : string -> float option
(** The delay in the value of a [retry-after-ms] header, converted from
    milliseconds to seconds. [None] if it is negative or not a number. *)

val retry_after_headers : now:float -> Headers.t -> float option
(** The delay that a response asks for, in seconds, from [retry-after-ms] if it
    is there, and otherwise from [Retry-After]. *)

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
