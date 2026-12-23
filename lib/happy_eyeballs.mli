(** Connecting to a host that has both IPv6 and IPv4 addresses (RFC 8305,
    "happy eyeballs"). Only drivers need it.

    The attempts start one after the other, a short delay apart, without
    waiting for the previous one to fail, and the first connection that
    opens wins. So a host whose IPv6 address does not answer costs a
    quarter of a second, not the whole connect timeout.

    {!Make.connect_host} asks for the IPv6 and the IPv4 addresses
    separately, and starts with the first answer. The drivers give it
    their sockets and their resolver. *)

val interleave : is_ipv6:('a -> bool) -> 'a list -> 'a list
(** The addresses in the order to try them: alternately of each family,
    starting with that of the first address, each family in its order. *)

val delay : float
(** The delay between two attempts: 250 ms, as RFC 8305 recommends. *)

val resolution_delay : float
(** How long the IPv4 addresses, when they come first, wait for the IPv6
    ones: 50 ms, as RFC 8305 recommends. *)

val is_local : Ipaddr.t -> bool
(** Whether an address is a loopback ([127.0.0.0/8], [::1]) or link-local
    one ([169.254.0.0/16], [fe80::/10]), IPv4-mapped IPv6 addresses
    included: requests in cleartext reach no other machine than this one,
    or one on its link, such as a cloud's metadata server. *)

val is_local_name : string -> bool
(** Whether a host name is local without resolving it: [localhost], a name
    under [.localhost] (RFC 6761), or a local address ({!is_local}), IPv6
    ones with or without brackets. *)

val is_mapped : host:string -> Ipaddr.t option -> bool
(** Whether an address that the resolver gave for [host] is an IPv4 one
    mapped to IPv6 ([::ffff:192.0.2.1]), when [host] is not an IPv6 address
    itself. macOS answers so when asked for the IPv6 addresses of a host
    that has only IPv4 ones: the drivers leave these out, as the query for
    the IPv4 addresses gives them too. *)

val refused_message : string -> Ipaddr.t list -> string
(** The error of a cleartext request refused for going to these addresses
    of the host. *)

val is_refused_message : string -> bool
(** Whether a message is one of {!refused_message}'s. *)

module Make (R : sig
  type 'a io

  val return : 'a -> 'a io
  val bind : 'a io -> ('a -> 'b io) -> 'b io

  val catch : (unit -> 'a io) -> (exn -> 'a io) -> 'a io
  (** Lets the runner's own cancellation through. *)

  val wait : (('a -> unit) -> unit -> unit) -> 'a io

  type scope

  val spawn : scope -> (unit -> unit io) -> unit
  val timer : scope -> float -> (unit -> unit) -> unit -> unit
end) : sig
  val connect :
    R.scope ->
    ?delay:float ->
    attempt:('addr -> on_cancel:((unit -> unit) -> unit) -> 'socket R.io) ->
    close:('socket -> unit) ->
    'addr list ->
    ('socket, exn list) result R.io
  (** [connect scope ~attempt ~close addresses] tries [addresses] in their
      order (see {!interleave}): the first at once, each next one [delay]
      seconds after the one before ({!delay} by default), or at once when
      an attempt fails. The first socket connected is the result; the
      attempts still in progress are cancelled, and a socket that connects
      all the same is closed. The result is [Error] with the failures, in
      the order they came, if none connects, or if there is no address.

      [attempt addr ~on_cancel] connects to [addr]; it calls [on_cancel]
      with a function that stops it, and fails then. If [connect] is
      cancelled, the attempts are too. *)

  val connect_host :
    R.scope ->
    ?delay:float ->
    ?resolution_delay:float ->
    resolve:([ `V6 | `V4 ] -> 'addr list R.io) ->
    ip:('addr -> Ipaddr.t option) ->
    local_only:bool ->
    attempt:('addr -> on_cancel:((unit -> unit) -> unit) -> 'socket R.io) ->
    close:('socket -> unit) ->
    message:(exn -> string) ->
    string ->
    ('socket, string) result R.io
  (** [connect_host scope ~resolve ~ip ~local_only ~attempt ~close ~message
      host] resolves [host] and connects to it, as RFC 8305 asks.

      [resolve `V6] and [resolve `V4] give the host's addresses of each
      family; both start at once. The attempts start with the IPv6 answer,
      or with the IPv4 one if it comes first and the IPv6 one does not come
      within [resolution_delay] seconds ({!resolution_delay} by default).
      The addresses go alternately of each family, IPv6 first; those of an
      answer that comes later go before the addresses not tried yet. The
      attempts then go as with {!connect}. A query that fails counts as an
      empty answer. A query still in progress is waited for, even once every
      address given has failed: the caller's timeout bounds the wait. The order between
      the families is IPv6 first, whatever the system's preference
      ([gai.conf]); within a family, the resolver's.

      With [local_only], the addresses that are not local ({!is_local}, by
      [ip]) are left out, and a host with only such addresses fails with
      {!refused_message}.

      The error is the message of the last attempt's failure, by [message],
      else the refusal, else the host and the failure of a query, else
      "no address". *)
end
