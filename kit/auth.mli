(** HTTP authentication headers (RFC 9110 §11, RFC 7617 Basic, RFC 6750
    Bearer). *)

val basic : user:string -> password:string -> string
(** [basic ~user ~password] builds a [Basic <base64>] [Authorization] header
    value. Raises [Invalid_argument] if [user] contains [':']. *)

val bearer : string -> string
(** [bearer token] builds a [Bearer <token>] [Authorization] header value.
    Raises [Invalid_argument] if [token] is empty or contains whitespace or
    control characters. *)

val constant_time_equal : string -> string -> bool
(** Compares two strings in time independent of where they differ (for
    equal-length secrets). *)

val parse_basic : string -> (string * string) option
(** Parses a [Basic ...] [Authorization] header value into [(user, password)].
    Returns [None] if the scheme is not [Basic], the Base64 is invalid, or
    the decoded credentials lack [':']. *)

val parse_bearer : string -> string option
(** Parses a [Bearer ...] [Authorization] header value and returns the
    non-empty token. *)

type challenge = {
  scheme : string;  (** Lowercase authentication scheme, e.g. ["bearer"]. *)
  params : (string * string) list;
      (** Lowercase parameter names and unquoted values; a bare [token68]
          challenge is represented as [("", token)]. *)
}

val challenges : string -> challenge list
(** Parses a [WWW-Authenticate] or [Proxy-Authenticate] header value
    (RFC 9110 §11.6.1) into its challenges. *)

val challenge_to_string : challenge -> string
(** Formats a challenge for a [WWW-Authenticate] response header. *)
