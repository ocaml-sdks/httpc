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
  ?jitter:(float -> float) -> base:float -> cap:float -> int -> float
(** [backoff ?jitter ~base ~cap attempt] computes exponential backoff
    [min cap (base *. 2 ** attempt)] (with [attempt >= 0]), passed through
    [jitter]. By default [jitter] applies full jitter (a uniform random value
    in [[0., raw]]). Pass [~jitter:Fun.id] for deterministic tests. *)

val delay :
  ?jitter:(float -> float) ->
  ?retry_after:float ->
  base:float ->
  cap:float ->
  int ->
  float
(** [delay ?jitter ?retry_after ~base ~cap attempt] returns [retry_after]
    when given (clamped to [>= 0.]), or {!backoff} otherwise. *)
