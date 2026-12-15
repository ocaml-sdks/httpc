(** Connecting to a host's addresses, IPv6 and IPv4, as RFC 8305 asks:
    attempts start one after the other, a short delay apart, without
    waiting for the one before to fail, and the first connection wins.
    A host whose IPv6 address does not answer thus costs a quarter of a
    second, not the whole connect timeout.

    It is written once over the primitives of a runner, and the drivers
    give it their sockets. The addresses come from one resolution, with
    both families at once ([getaddrinfo]): the queries for IPv6 and IPv4
    are not sent apart. *)

val interleave : is_ipv6:('a -> bool) -> 'a list -> 'a list
(** The addresses in the order to try them: alternately of each family,
    starting with that of the first address, each family in its order.
    The resolver's order puts the preferred family first. *)

val delay : float
(** The delay between two attempts: 250 ms, as RFC 8305 recommends. *)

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
end
