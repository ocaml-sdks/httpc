(** One connection to a server, without I/O: TLS ([Tls.Engine]) under HTTP/1.1
    ([Httpun.Client_connection]) or HTTP/2 ([H2.Client_connection]), or either
    without TLS.

    Over TLS, the protocol is the one ALPN chose: HTTP/2 if the TLS
    configuration offers ["h2"] and the server takes it, else HTTP/1.1. Without
    TLS here, it is given to {!create}, or later to {!choose} if the driver does
    the TLS.

    A driver moves bytes between a socket and the connection with two
    loops. The reading loop asks {!next_read} what to do: read into the
    buffer it gives, then call {!read_done}; or wait for {!on_readable}.
    The writing loop asks {!next_write}: write the strings it gives, then
    call {!write_done}; or wait for {!on_writable}. Each loop ends at
    [`Close]; the socket is closed once both have ended.

    The connection keeps reading while it is idle, so that it sees at once
    a server that closes it. Over HTTP/1.1, it stops reading while a
    response body is not taken ({!read_body}): the server's writes then
    wait, which is the back-pressure on a response. Over HTTP/2, the
    stream's flow-control window does that.

    Over HTTP/1.1, a connection carries one request at a time. Over HTTP/2,
    it carries as many as the server allows at once, each on its stream
    ({!capacity}); a response body not read holds at most 4 MiB, and does
    not hold back the other streams. A connection knows whether a byte of a
    request was written to the socket, which tells whether the server may
    have seen it ({!error}). *)

type t
type protocol = [ `Http1 | `Http2 ]

val default_stream_window : int

val create :
  ?sensitive:(string -> bool) ->
  ?tls:Tls.Config.client ->
  ?https:bool ->
  ?http1:bool ->
  ?protocol:[ protocol | `Chosen_later ] ->
  ?stream_window:int ->
  ?tls_tracing:bool ->
  unit ->
  t
(** A connection, with TLS if [tls] is given. [tls] gives the server's name for
    SNI and for checking its certificate, and the protocols that ALPN offers.
    Without [tls], [protocol] is the protocol (HTTP/1.1 by default), or
    [`Chosen_later] with {!choose}. Without [http1] (true by default), a TLS
    handshake whose ALPN does not choose [h2] fails the connection, with
    {!not_http2}'s message. [https] (by default, whether there is [tls]) is the
    scheme of HTTP/2's requests. [stream_window] is HTTP/2's window of each
    stream, from 65535 to 2{^31}-1 bytes, 4 MiB by default. Over HTTP/2, the headers whose name, in
    lowercase, is [sensitive] are never indexed by HPACK: by default,
    [authorization] and [proxy-authorization]. *)

val set_proxy_tls : t -> Tls.Engine.state -> unit
(** TLS to an https:// proxy, under the connection, before its loops
    start: the handshake is done, and the proxy's tunnel open if there is
    one. The connection's bytes, its own TLS's records included, go
    through it both ways, and its close_notify follows the connection's. A
    failure of it fails the connection, with a message that starts with
    ["TLS to the proxy: "]. *)

val not_http2 : string option -> string
(** The message of a connection that must be HTTP/2, given what ALPN
    chose. *)

val choose : t -> protocol -> unit
(** Sets the protocol of a connection without TLS that was made with
    [`Chosen_later]. *)

(** {1 The loops} *)

val next_read : t -> [ `Read of Bigstringaf.t * int * int | `Yield | `Close ]
(** [`Read (buf, off, len)]: read at most [len] bytes from the socket into
    [buf] at [off], then call {!read_done}. [`Yield]: wait for
    {!on_readable}. [`Close]: the reading is over. *)

val read_done : t -> int -> unit
(** [n] bytes were read where {!next_read} said, [0] at the end of the
    input. *)

val is_spent : t -> bool
(** Over HTTP/1.1, whether the connection has no request, and will take none:
    its last response closes it, or the server sent bytes that no request
    asked for. The reading loop is about to close it. *)

val early : t -> string -> unit
(** Bytes from the host that came before the connection's loops start, with
    a proxy's answer. The connection has no TLS of its own. *)

val handed_over : t -> bool
(** Whether, since the last call, a read handed a caller a response or a
    chunk of a body as a slice of the bytes read, over HTTP/2, with more
    of the body to come: the caller should run before the next read, so
    that it asks for the next chunk before that comes, and gets it in
    place too. *)

val has_pinned : t -> bool
(** Whether any caller still holds an unconsumed in-place slice of the
    connection's input buffer. *)

val response_head_handed : t -> bool
(** Whether a new response head with an unfinished multi-frame body was
    delivered since the last check. Yielding once lets the caller's fiber
    schedule its first in-place read before the next socket read. *)

val read_failed : t -> string -> unit
(** The socket failed while reading. *)

val read_cut : t -> unit
(** Over TLS by the driver: the end of the input, without TLS's closing
    message ({!Client.Input_cut}). As [read_done t 0], but a response whose
    body lasts until the connection's end fails. With ocaml-tls, {!read_done}
    sees it itself. *)

val handshake_refused_by_runner : t -> string -> unit
(** Over TLS by the driver: the socket failed while reading, because the
    server refused the TLS 1.3 handshake once the driver had seen it end
    ({!handshake_refused}). Taken as such if no byte came before; as
    {!read_failed} otherwise. *)

val handshake_alert : int -> bool
(** Whether a TLS alert, by its number, is one of those of RFC 8446 §6.2
    by which a server refuses a handshake, its client's certificate in
    particular: handshake_failure, bad_certificate,
    unsupported_certificate, certificate_revoked, certificate_expired,
    certificate_unknown, unknown_ca, access_denied, decrypt_error,
    certificate_required. *)

val on_readable : t -> (unit -> unit) -> unit
(** After [`Yield] from {!next_read}: the function is called once reading
    should go on. *)

val awaiting : t -> bool
(** Whether a request waits for the server: for its response, for more of
    the response's body, asked for by a read, or for its own body to go. *)

val next_write : t -> [ `Write of string list | `Yield | `Close ]
(** [`Write strings]: write them all, in order, then call {!write_done}.
    [`Yield]: wait for {!on_writable}. [`Close]: the writing is over. *)

val next_write_iovecs :
  t ->
  [ `Write of string list
  | `Write_iovecs of Bigstringaf.t Httpun.IOVec.t list
  | `Yield
  | `Close ]
(** As {!next_write}, returning bigstring slices directly when no in-process
    TLS encryption is needed. *)

val write_done : t -> unit
(** The strings of the last [`Write] were written. *)

val write_failed : t -> string -> unit
(** The socket failed while writing. The reading goes on: the server may
    have answered, before it stopped reading. *)

val on_writable : t -> (unit -> unit) -> unit
(** After [`Yield] from {!next_write}: the function is called once there
    is something to write, or the writing is over. *)

(** {1 State} *)

val protocol : t -> protocol option
(** Once known. *)

val is_ready : t -> bool
(** The TLS handshake is done, or there is none, the protocol is known, the
    server's first SETTINGS frame has arrived (HTTP/2), and the connection
    has neither failed nor closed. *)

val is_going_away : t -> bool
(** HTTP/2: the connection takes no new request (the server sent GOAWAY),
    but those in progress go on. *)

val takes_no_more : t -> bool
(** The writing is over: the socket failed while writing, or the connection
    was shut down, by {!shutdown}, or because the response of an HTTP/1.1
    request ended before the request's body. The connection takes no new
    request, but the reading may go on. *)

val capacity : t -> int
(** How many more requests {!val-request} may start now: over HTTP/1.1, 1 if
    {!is_ready} and no request is in progress; over HTTP/2, what the
    server's SETTINGS_MAX_CONCURRENT_STREAMS leaves (100 until it says), if
    {!is_ready} and not {!is_going_away}. A request in progress has its
    response not fully read, or its body not fully written. *)

val is_tls_done : t -> bool
(** The connection has no TLS of its own to set up: none, the driver's, or
    ocaml-tls's once its handshake is done. *)

val can_take : t -> bool
(** [capacity t > 0]. *)

val active : t -> int
(** The requests in progress. *)

val is_closed : t -> bool
(** The reading is over: the server closed the connection, it failed, or
    it was shut down. *)

val failure : t -> string option
(** Why the connection failed: TLS, the socket, a protocol error. *)

val handshake_refused : t -> bool
(** The connection failed with a TLS 1.3 alert about the handshake, such
    as [bad_certificate] or [certificate_required] ({!handshake_alert}),
    before any data from the server: the server refused the handshake
    once the client's side of it had ended, which {!is_ready} had then
    taken as done. A server that refuses the client's certificate does
    so. With ocaml-tls, the connection sees the alert itself; with the
    driver's TLS, the driver says ({!handshake_refused_by_runner}). *)

val set_on_change : t -> (unit -> unit) -> unit
(** The function is called when the connection becomes ready, when a
    request ends, when the server's settings change what it takes, when it
    goes away, and when it fails or closes. *)

val set_on_goaway : t -> (last:int -> code:int -> debug:string -> unit) -> unit
(** The function called for each GOAWAY of an HTTP/2 server, before the
    connection acts on it: the last stream that the server may process, the
    error code, and the debug data as sent. *)

val fail : t -> string -> unit
(** Fails the connection, and its requests in progress, such as when the
    server stopped answering. *)

val ping : t -> (bool -> unit) -> bool
(** [ping t k] sends an HTTP/2 PING, and calls [k true] once the server
    acknowledges it, or [k false] if the connection closes first. It is
    false, and sends nothing, over HTTP/1.1 or on a connection that
    failed or closed. *)

val messages : t -> int
(** How many HEADERS and DATA frames an HTTP/2 server has sent, 0 over
    HTTP/1.1. *)

val shutdown : t -> unit
(** Closes the connection: HTTP/2's GOAWAY, TLS's close_notify, if any,
    then the end of the writing. The requests in progress fail. *)

(** {1 Requests} *)

type request

type error = {
  sent : bool;
      (** Whether a byte of the request was handed to the socket, the bytes
          of a failed write included, or may still be, and the server did
          not refuse it. When it is [false], the server did not process the
          request, and never will: the bytes that the connection still held
          are dropped. Over HTTP/2, a request that ends while its connection
          goes on is [sent], since its bytes may only wait for the socket;
          and bytes of other streams count: [sent] may be [true] for a
          request whose bytes had not left. *)
  reason :
    [ `Closed_before_response
      (** The connection closed before any byte of the response. *)
    | `Lost of string
      (** The same, but by an error of the socket, such as a reset: a server
          that closes an idle connection while a request comes does either. *)
    | `Malformed_response of string
    | `Failed of string
      (** The connection failed (TLS, the socket), or the server broke
          HTTP/2. *)
    | `Reset of int
      (** HTTP/2: the server reset the stream before the response's end, with
          this error code, other than REFUSED_STREAM. *)
    | `Refused
      (** HTTP/2: the server did not process the request (REFUSED_STREAM,
          or GOAWAY before its stream). *)
    | `Handshake_refused of string
      (** TLS 1.3: the server refused the handshake after
          the client's side of it had ended, as a server does when it
          refuses the client's certificate, or wants one and got none
          ({!handshake_refused}). The server did not process the request:
          [sent] is [false]. *)
    | `Aborted  (** {!abort} *) ];
}

val error_to_string : error -> string

val reset_to_string : int -> string
(** The message for [`Reset], with the code's name. *)

type response = { status : int; headers : (string * string) list }

val request :
  ?upgrade:bool ->
  ?body:string ->
  t ->
  meth:string ->
  target:string ->
  headers:(string * string) list ->
  length:[ `Fixed of int64 | `Chunked | `None ] ->
  on_response:(response -> unit) ->
  on_error:(error -> unit) ->
  request
(** [request t ~meth ~target ~headers ~length ~on_response ~on_error] starts a
    request, if {!can_take}. [target] is the path and the query; [headers] must
    include [Host]. [length] is that of the body, written with {!write}; [`None]
    is an empty body without a [Content-Length]. [on_response] is called once
    the status and the headers are known; [on_error] if the request fails,
    before or after. At most one of the two is called, unless the response's
    body fails after [on_response], which calls [on_error]. Raises
    [Invalid_argument] if not {!can_take}.

    With [upgrade], over HTTP/1.1 only, the request asks to switch
    protocols: [headers] says to which, with [Connection: upgrade] and
    [Upgrade]. A response other than 101 is read as any other. After a
    101, the connection is the new protocol's: {!write} sends bytes as
    they are, {!flush} waits for them to be written, and {!read_body}
    gives the server's, from the first after the 101's head, until the
    server closes the connection ([on_eof]). {!abort} closes it.
    Raises [Invalid_argument] over HTTP/2. *)

val write : request -> string -> unit
(** Adds to the request's body. *)

val write_failure : t -> string option
(** Why writing to the socket failed, if it did: reading goes on, since the
    server may have answered. *)

val flush : request -> (unit -> unit) -> unit
(** The function is called once what was given to {!write} so far is
    written to the socket, or the request has failed. *)

val close_body : request -> unit
(** The request's body is complete. *)

val body_closed : request -> bool
(** Whether the request's body has been closed, or the server stopped
    reading it (HTTP/2 [RST_STREAM] with [NO_ERROR]). *)

val on_continue : request -> ([ `Continue | `Final ] -> unit) -> unit
(** For a request sent with [Expect: 100-continue]: calls the function
    once the server said whether to send the body. [`Continue] when it
    sent [100 Continue]; [`Final] when its response came first, or the
    request ended. Over HTTP/2, [`Continue] at once (h2 drops interim
    responses). A body left open when the response ends closes an
    HTTP/1.1 connection, since the server would take what follows for the
    next request. *)

val read_body :
  request -> on_chunk:(string -> unit) -> on_eof:(unit -> unit) -> unit
(** After [on_response]: asks for the next chunk of the response's body.
    One of the two functions is called, once. [on_eof] is called at the
    end of the body, and when it fails: [on_error] is called first. Until
    this is called again, the connection stops reading. *)

val read_body_slice :
  request ->
  on_chunk:(Bigstringaf.t -> off:int -> len:int -> unit) ->
  on_eof:(unit -> unit) ->
  unit
(** As {!read_body}, without a copy: the chunk is [len] bytes of the
    bigstring from [off], which stay valid until the next read of this
    request, {!release_slice} or {!abort}. *)

val read_body_into :
  request ->
  on_chunk:(Bigstringaf.t -> off:int -> len:int -> bool) ->
  on_eof:(unit -> unit) ->
  unit
(** Reads chunks in place synchronously until [on_chunk] returns [false] or
    the body ends ([on_eof]). Each slice is valid only until [on_chunk]
    returns. *)

val expected_length : request -> int64 option
(** The response's [Content-Length], if declared. *)

val trailers : request -> (string * string) list
(** The trailers of the response, once they have come: at the latest when
    its body's [on_eof] is called without [on_error]. [[]] before, or when
    there are none. Over HTTP/1.1, they are the trailer section of a chunked
    body, which httpun gives at the body's end. Trailers with a
    pseudo-header, a name or a value that a header may not have, or larger
    than a response's head may be, fail the request ([`Malformed_response]),
    and its body; over HTTP/1.1, the connection too. *)

val abort : ?keep_slice:bool -> request -> unit
(** Ends the request at once. Over HTTP/1.1, that closes the connection;
    over HTTP/2, it resets the request's stream only. [on_error] gets
    [`Aborted] if the request has not ended. The slice given last is no
    longer valid, unless [keep_slice] (false by default), for an abort that
    the slice's holder does not know of, such as a timer's: it then stays
    valid until {!release_slice}. *)

val release_slice : request -> unit
(** The slice that {!read_body_slice} gave last is no longer used. *)

val sent : request -> bool
(** What {!error}'s [sent] would be if the request ended now by {!abort}. *)

val silence_tls : unit -> unit
(** Keeps ocaml-tls from logging what it decrypts, until the program changes the
    level of its logs. To call before each call to ocaml-tls, unless
    [tls_tracing]. *)
