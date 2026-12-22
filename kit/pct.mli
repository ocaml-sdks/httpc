(** Percent-encoding (RFC 3986 §2.1). Which characters to encode depends on the
    part of the URL, so you choose a {!set} of characters to keep.

    Characters outside the chosen {!set} are encoded as uppercase [%XX]. *)

type set
(** The set of bytes that stay unencoded. *)

val of_predicate : (char -> bool) -> set
(** Builds a character set from a predicate on bytes. *)

val unreserved : set
(** RFC 3986 unreserved characters: [ALPHA / DIGIT / "-" / "." / "_" / "~"].
    Matches AWS SigV4's [UriEncode]. *)

val path_segment : set
(** RFC 3986 [pchar] (without ['%']): unreserved, sub-delims, [':'] and
    ['@']. *)

val query_value : set
(** Characters safe unencoded in a query value: unreserved plus [':'], ['@'],
    ['/'], ['?'], ['!'], ['$'], ['\''], ['('], [')'], ['*'], [','], [';'].
    ['&'], ['='], ['+'], ['#'] and ['%'] are always encoded. *)

val form : set
(** Characters kept unencoded in [application/x-www-form-urlencoded]
    (WHATWG URL spec): [ALPHA / DIGIT / '*' / '-' / '.' / '_']. *)

val encode : ?space_as_plus:bool -> set -> string -> string
(** [encode ?space_as_plus set s] percent-encodes every byte of [s] not in
    [set] using uppercase hexadecimal digits. When [space_as_plus] is [true]
    (default [false]), [' '] is encoded as ['+'] instead of ["%20"]. *)

val decode : ?plus_as_space:bool -> string -> string option
(** [decode ?plus_as_space s] decodes [%XX] escapes (both upper and lower
    case). Returns [None] on a truncated or non-hex escape. When
    [plus_as_space] is [true] (default [false]), ['+'] decodes to [' ']. *)
