(* What the runners of httpc and httpd share: waits that can be stopped, as
   Async cannot cancel a deferred. Not for programs: use
   [Httpc_async.with_interrupt]. *)

module Deferred := Async_kernel.Deferred

val catch : (unit -> 'a Deferred.t) -> (exn -> 'a Deferred.t) -> 'a Deferred.t

val outside : (unit -> 'a) -> 'a
(** Runs a function out of the interrupts around it, for a task or a timer that
    serves others too. *)

val with_interrupt :
  interrupt:unit Deferred.t ->
  (unit -> 'a Deferred.t) ->
  [ `Ok of 'a | `Interrupted ] Deferred.t

val wait : (('a -> unit) -> unit -> unit) -> 'a Deferred.t
val protect : (unit -> 'a Deferred.t) -> finally:(unit -> unit) -> 'a Deferred.t

val with_timeout :
  timer:(float -> (unit -> unit) -> unit -> unit) ->
  float ->
  (unit -> 'a Deferred.t) ->
  [ `Ok of 'a | `Timeout ] Deferred.t
