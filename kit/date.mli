(** HTTP dates (RFC 9110 §5.6.7) and [Retry-After] (RFC 9110 §10.2.3).

    Timestamps are seconds since the Unix epoch (1970-01-01T00:00:00Z). All
    calendar arithmetic is pure UTC without relying on system timezone state. *)

val parse : string -> float option
(** Parses an HTTP-date in any of the three RFC 9110 §5.6.7 formats:
    - IMF-fixdate: [Sun, 06 Nov 1994 08:49:37 GMT]
    - obsolete RFC 850: [Sunday, 06-Nov-94 08:49:37 GMT]
    - ANSI C [asctime()]: [Sun Nov  6 08:49:37 1994]

    Returns [None] on invalid syntax or out-of-range calendar fields. *)

val to_string : float -> string
(** Formats a Unix timestamp as an IMF-fixdate string, e.g.
    ["Sun, 06 Nov 1994 08:49:37 GMT"]. *)

val retry_after : now:float -> string -> float option
(** [retry_after ~now value] parses a [Retry-After] header value (either
    non-negative delta-seconds or an HTTP-date) and returns the number of
    seconds to wait (clamped to [>= 0.]). Decimal seconds such as ["1.5"],
    which RFC 9110 does not allow but some servers send, are read too. An
    HTTP-date needs [now], the current time in seconds since the epoch: with
    a [now] that is not finite, such as [nan], a date gives [None]. Returns
    [None] on invalid input. *)
