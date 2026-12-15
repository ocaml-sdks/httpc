(** One connection to a server, without I/O: TLS ([Tls.Engine]) under
    HTTP/1.1 ([Httpun.Client_connection]), or HTTP/1.1 in clear.

    A driver moves bytes between a socket and the connection with two
    loops. The reading loop asks {!next_read} what to do: read into the
    buffer it gives, then call {!read_done}; or wait for {!on_readable}.
    The writing loop asks {!next_write}: write the strings it gives, then
    call {!write_done}; or wait for {!on_writable}. Each loop ends at
    [`Close]; the socket is closed once both have ended.

    The connection keeps reading while it is idle, so that it sees at once
    a server that closes it. It stops reading while a response body is not
    taken ({!read_body}): the server's writes then wait, which is the
    back-pressure on a response.

    A connection carries one request at a time ({!can_take}). It knows
    whether a byte of a request was written to the socket, which tells
    whether the server may have seen it ({!error}). *)

type t

val create : ?tls:Tls.Config.client -> unit -> t
(** A connection, over TLS with [tls], or in clear. [tls] gives the
    server's name for SNI and for checking its certificate. *)

(** {1 The loops} *)

val next_read : t -> [ `Read of Bigstringaf.t * int * int | `Yield | `Close ]
(** [`Read (buf, off, len)]: read at most [len] bytes from the socket into
    [buf] at [off], then call {!read_done}. [`Yield]: wait for
    {!on_readable}. [`Close]: the reading is over. *)

val read_done : t -> int -> unit
(** [n] bytes were read where {!next_read} said, [0] at the end of the
    input. *)

val read_failed : t -> string -> unit
(** The socket failed while reading. *)

val on_readable : t -> (unit -> unit) -> unit
(** After [`Yield] from {!next_read}: the function is called once reading
    should go on. *)

val next_write : t -> [ `Write of string list | `Yield | `Close ]
(** [`Write strings]: write them all, in order, then call {!write_done}.
    [`Yield]: wait for {!on_writable}. [`Close]: the writing is over. *)

val write_done : t -> unit
(** The strings of the last [`Write] were written. *)

val write_failed : t -> string -> unit
(** The socket failed while writing. The reading goes on: the server may
    have answered, before it stopped reading. *)

val on_writable : t -> (unit -> unit) -> unit
(** After [`Yield] from {!next_write}: the function is called once there
    is something to write, or the writing is over. *)

(** {1 State} *)

val is_ready : t -> bool
(** The TLS handshake is done, or there is none, and the connection has
    neither failed nor closed. *)

val can_take : t -> bool
(** {!is_ready}, and no request in progress: {!request} may be called. A
    request in progress has its response not fully read, or its body not
    fully written. *)

val is_closed : t -> bool
(** The reading is over: the server closed the connection, it failed, or
    it was shut down. *)

val failure : t -> string option
(** Why the connection failed: TLS, the socket, a protocol error. *)

val set_on_change : t -> (unit -> unit) -> unit
(** The function is called when the connection becomes ready, when a
    request ends, and when the connection fails or closes. *)

val shutdown : t -> unit
(** Closes the connection: TLS's close_notify, if any, then the end of the
    writing. A request in progress fails. *)

(** {1 Requests} *)

type request

type error = {
  sent : bool;
      (** Whether a byte of the request was handed to the socket, the bytes
          of a failed write included. When it is [false], the server cannot
          have seen the request. *)
  reason :
    [ `Closed_before_response
      (** The connection closed before any byte of the response. *)
    | `Malformed_response of string
    | `Failed of string  (** The connection failed: TLS, the socket. *)
    | `Aborted  (** {!abort} *) ];
}

val error_to_string : error -> string

type response = { status : int; headers : (string * string) list }

val request :
  t ->
  meth:string ->
  target:string ->
  headers:(string * string) list ->
  length:[ `Fixed of int64 | `Chunked ] ->
  on_response:(response -> unit) ->
  on_error:(error -> unit) ->
  request
(** [request t ~meth ~target ~headers ~length ~on_response ~on_error]
    starts a request, if {!can_take}. [target] is the path and the query;
    [headers] must include [Host]. [length] is that of the body, written
    with {!write}. [on_response] is called once the status and the headers
    are known; [on_error] if the request fails, before or after. At most
    one of the two is called, unless the response's body fails after
    [on_response], which calls [on_error]. Raises [Invalid_argument] if
    not {!can_take}. *)

val write : request -> string -> unit
(** Adds to the request's body. *)

val flush : request -> (unit -> unit) -> unit
(** The function is called once what was given to {!write} so far is
    written to the socket, or the request has failed. *)

val close_body : request -> unit
(** The request's body is complete. *)

val read_body :
  request -> on_chunk:(string -> unit) -> on_eof:(unit -> unit) -> unit
(** After [on_response]: asks for the next chunk of the response's body.
    One of the two functions is called, once. [on_eof] is called at the
    end of the body, and when it fails: [on_error] is called first. Until
    this is called again, the connection stops reading. *)

val abort : request -> unit
(** Ends the request at once. Over HTTP/1.1, that closes the connection.
    [on_error] gets [`Aborted] if neither function was called yet. *)

val sent : request -> bool
(** Whether a byte of the request was written to the socket. *)
