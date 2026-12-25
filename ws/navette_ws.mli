(** WebSocket client and server (RFC 6455), for httpc and httpd.

    They work with any driver. Apply {!Client.Make} or {!Server.Make} once, to
    yours. This client sends a message and reads one:

    {[
      module Ws = Navette_ws.Client.Make (Httpc_eio)

      let chat client =
        match Ws.connect client "wss://example.com/ws" with
        | Ok (`Connected ws) ->
            let _ = Ws.send ws (Text "hello") in
            let _ = Ws.receive ws in
            let _ = Ws.close ws in
            ()
        | Ok (`Rejected resp) ->
            Httpc_eio.Body.abort resp.body
        | Error e ->
            prerr_endline (Ws.error_to_string e)
    ]}

    The module does the opening handshake, chooses the subprotocol, joins the
    fragments of a message, checks that text is valid UTF-8, answers pings, and
    does the closing handshake.

    {1:time Time limits}

    Two things have a time limit, which {!type-config} sets:

    - {b Closing.} To close a WebSocket, each side sends a Close frame. Once one
      side has sent its own, the other has [close_timeout] seconds to answer
      ([5.] by default). After that, the connection closes. The same limit
      applies to writing a Close frame, when the other side does not read.
    - {b Silence}, if you ask for it. With [ping_interval], a Ping is sent when
      nothing has come from the other side for that many seconds. If nothing
      comes in the next [ping_timeout] seconds, the connection closes and
      [receive] returns [Error `Timeout]. This only works while a call to
      [receive] is waiting, because nothing else reads the answer.

    Other waits have no limit:

    - [receive] waits as long as the other side sends nothing. Upgraded
      connections have no read timeout and no idle timeout, on either side.
    - On the client, [send] waits as long as the server does not read. So does
      [receive], when it answers a Ping. On the server, the [write_timeout] of
      httpd limits both.

    To limit these waits, use your driver's own timeout, such as
    [Eio.Time.with_timeout] or [Lwt_unix.with_timeout], and call [abort] when it
    expires. *)

type message =
  | Text of string  (** Text, in valid UTF-8. *)
  | Binary of string  (** Any bytes. *)

type protocol_error =
  [ `Protocol_error of string | `Invalid_utf8 | `Message_too_big ]
(** What the other side can do wrong: break the rules of the protocol, send text
    that is not valid UTF-8, or send a message that is too large. *)

val default_close_timeout : float
(** Default time for the closing handshake, in seconds: [5.]. *)

val default_max_message : int
(** The largest message accepted by default: 16 MiB ([16 * 1024 * 1024]). Memory
    is only used for the bytes that have arrived, whatever length the other side
    announces. *)

type config = {
  max_message : int;
      (** The size in bytes of the largest message accepted
          ({!default_max_message}, 16 MiB, by default). *)
  auto_pong : bool;  (** Whether [receive] answers pings ([true] by default). *)
  close_timeout : float;
      (** The limit for closing, in seconds ({!default_close_timeout} by
          default). [infinity] sets no limit. *)
  ping_interval : float option;
      (** Sends pings, after this many seconds of silence, to detect a peer that
          has gone. [None], the default, sends none. *)
  ping_timeout : float option;
      (** The seconds that the peer has to answer one of these pings. [None],
          the default, means [ping_interval]. *)
}
(** The settings of a WebSocket, on either side. See {{!section-time}Time
    limits} for the last three.

    The functions that take a [config] raise [Invalid_argument] if [max_message]
    is negative, or if a duration is not positive or is [1e9] or more. Only
    [close_timeout] may be [infinity]. *)

val default_config : config
(** The defaults above. Change some of them with
    [{ default_config with ping_interval = Some 30. }]. Later versions may add
    fields. *)

(** The standard codes that say why a WebSocket closes. *)
module Close_code : sig
  val normal : int
  (** [1000] Normal Closure. *)

  val going_away : int
  (** [1001] Going Away. *)

  val protocol_error : int
  (** [1002] Protocol Error. *)

  val unsupported_data : int
  (** [1003] Unsupported Data. *)

  val invalid_payload : int
  (** [1007] Invalid Frame Payload Data. *)

  val policy_violation : int
  (** [1008] Policy Violation. *)

  val message_too_big : int
  (** [1009] Message Too Big. *)

  val mandatory_extension : int
  (** [1010] Mandatory Extension. *)

  val internal_error : int
  (** [1011] Internal Server Error. *)

  val service_restart : int
  (** [1012] Service Restart. *)

  val try_again_later : int
  (** [1013] Try Again Later. *)

  val bad_gateway : int
  (** [1014] Bad Gateway. *)

  val is_valid_wire : int -> bool
  (** Whether a Close frame may contain this code: [1000] to [1003], [1007] to
      [1014], or [3000] to [4999]. Other codes, such as [1005], [1006] and
      [1015], are reserved for programs to use internally, and must not be
      sent. *)
end

(** Functions for the opening handshake, for programs that do it themselves. *)
module Handshake : sig
  val magic_guid : string
  (** ["258EAFA5-E914-47DA-95CA-C5AB0DC85B11"]. *)

  val accept_key : string -> string
  (** The value of [Sec-WebSocket-Accept] that answers this [Sec-WebSocket-Key]:
      [Base64(SHA-1(key ^ magic_guid))]. *)

  val is_valid_key : string -> bool
  (** Whether this is a valid [Sec-WebSocket-Key]: 16 bytes in Base64, with or
      without spaces around them. *)

  val parse_protocols : string list -> (string list, string) result
  (** The subprotocols listed in the values of one or more
      [Sec-WebSocket-Protocol] headers, in order. It fails if one is not a valid
      token, or appears twice. *)
end

(** WebSocket frames, for programs that read and write them directly. *)
module Frame : sig
  type opcode = Continuation | Text | Binary | Close | Ping | Pong

  val opcode_to_string : opcode -> string

  type t = { fin : bool; opcode : opcode; payload : string }
  type frame = t

  val encode : mask:string option -> t -> string
  (** The bytes of a frame. A client must give a [mask], [Some key], where [key]
      is a string of 4 bytes. A server gives [None]. Raises [Invalid_argument]
      if [key] does not have 4 bytes, or if a control frame has [fin = false] or
      more than 125 bytes of payload. *)

  val encode_close :
    ?code:int -> ?reason:string -> mask:string option -> unit -> string
  (** The bytes of a Close frame, with [mask] as for {!encode}. Raises
      [Invalid_argument] if [code] is not allowed ({!Close_code.is_valid_wire}),
      if there is a [reason] without a [code], or if [reason] is longer than 123
      bytes or is not valid UTF-8. *)

  val decode_close_payload :
    string -> ((int * string) option, protocol_error) result
  (** The code and the reason in the payload of a Close frame, or [None] if it
      is empty. It fails if the payload has a single byte, if the code is not
      allowed, or if the reason is not valid UTF-8. *)

  (** A parser that takes its input piece by piece. *)
  module Parser : sig
    type t

    val create : mode:[ `Client | `Server ] -> t
    (** A new parser. With [`Client], it parses the frames that a client
        receives, which have no mask. With [`Server], it parses those that a
        server receives, which must have one. *)

    val step_bigstring :
      ?max_data_len:int ->
      t ->
      Bigstringaf.t ->
      off:int ->
      len:int ->
      int * [ `Need_input | `Frame of frame | `Error of protocol_error ]
    (** [step_bigstring p buf ~off ~len] gives [p] the next bytes, and returns
        how many it has used, with one of these:

        - [`Need_input]: the parser needs more bytes;
        - [`Frame frame]: a whole frame. If some bytes are left, call the
          function again with them;
        - [`Error e]: the input is not valid. All later calls return the same
          error.

        A data frame may have at most [max_data_len] bytes of payload
        ({!default_max_message} by default), and a control frame at most 125. A
        larger frame is refused as soon as its header has arrived. Memory is
        only used for the bytes received, whatever length the header
        announces. *)

    val step_bytes :
      ?max_data_len:int ->
      t ->
      bytes ->
      off:int ->
      len:int ->
      int * [ `Need_input | `Frame of frame | `Error of protocol_error ]

    val step_string :
      ?max_data_len:int ->
      t ->
      string ->
      off:int ->
      len:int ->
      int * [ `Need_input | `Frame of frame | `Error of protocol_error ]
  end
end

(** The client. *)
module Client : sig
  module Make (C : Httpc.Client.S) : sig
    type t
    (** An open WebSocket. Only one fiber may call {!receive} at a time. Any
        number of others may call the other functions meanwhile. *)

    type error =
      [ `Http of Httpc.Client.error
      | `Handshake of string
      | `Protocol_error of string
      | `Invalid_utf8
      | `Message_too_big
      | `Timeout
        (** The server did not read a Close frame within [close_timeout], or
            sent nothing within [ping_timeout] after a Ping (see
            {{!section-time}Time limits}). *)
      | `Closed ]
    (** Later versions may add cases, so a match on it should end with a case
        for the others. *)

    val error_to_string : error -> string

    val connect :
      C.t ->
      ?start_timeout:float ->
      ?attempt_timeout:float ->
      ?headers_timeout:float ->
      ?response_timeout:float ->
      ?read_timeout:float ->
      ?headers:(string * string) list ->
      ?protocols:string list ->
      ?config:config ->
      ?on_pong:(string -> unit) ->
      ?rng:(int -> string) ->
      string ->
      ([ `Connected of t | `Rejected of C.response ], error) result C.io
    (** [connect client url] opens a WebSocket. The URL starts with [ws://] or
        [wss://], or with [http://] or [https://], which mean the same here. The
        connection can go through a proxy.

        - The result is [Ok (`Connected ws)] if the server accepts.
        - The result is [Ok (`Rejected resp)] if the server sends another
          response than a [101], such as a [401]. You must read its body to the
          end, or call {!C.Body.abort}, to free the connection.
        - The result is [Error (`Handshake msg)] if the server's [101] response
          is not a valid WebSocket handshake. The connection is then closed.

        The optional arguments are:

        - [start_timeout], [attempt_timeout], [headers_timeout],
          [response_timeout] and [read_timeout]: limits for the opening, as in {!C.upgrade}.
          [headers_timeout] is the one that covers it all, from the call: the
          wait for a connection, its opening and the handshake;
        - [headers]: headers to add to the request;
        - [protocols]: the subprotocols that the client accepts, the preferred
          one first;
        - [config]: the settings, {!default_config} by default;
        - [on_pong]: a function called with the payload of each Pong received;
        - [rng]: a function that returns the given number of random bytes. By
          default, it is [Mirage_crypto_rng.generate], whose generator is seeded
          from the system if needed.

        Raises [Invalid_argument] if [protocols] contains the same name twice or
        an invalid one, or if [config] is not valid (see {!type-config}). *)

    val connect_with :
      ?headers:(string * string) list ->
      ?protocols:string list ->
      ?config:config ->
      ?on_pong:(string -> unit) ->
      ?rng:(int -> string) ->
      (headers:(string * string) list ->
      protocol:string ->
      ( [ `Upgraded of C.Upgraded.t | `Response of C.response ],
        Httpc.Client.error )
      result
      C.io) ->
      ([ `Connected of t | `Rejected of C.response ], error) result C.io
    (** [connect_with upgrade] is like {!connect}, but the request is sent by
        [upgrade], which must be a [GET] with these [headers] and [protocol]. It
        opens a WebSocket through a session of [navette-httpc-session], with its
        base URL, its credentials and its cookies:

        {[
          Ws.connect_with (fun ~headers ~protocol ->
              Session.upgrade session ~headers ~protocol `GET "events")
        ]} *)

    val of_upgraded :
      ?protocol:string ->
      ?config:config ->
      ?on_pong:(string -> unit) ->
      ?rng:(int -> string) ->
      C.Upgraded.t ->
      t
    (** A WebSocket over a connection that has already switched protocols, for
        programs that do the opening handshake themselves. *)

    val protocol : t -> string option
    (** The subprotocol that both sides agreed on, if any. *)

    val headers : t -> (string * string) list
    (** The headers of the server's [101 Switching Protocols] response. *)

    val close_code : t -> int option
    (** The code in the server's Close frame. [None] if the frame has not
        arrived, or has no code. *)

    val close_reason : t -> string option
    (** The reason in the server's Close frame. [None] if the frame has not
        arrived, or has no code. *)

    val receive : t -> (message option, error) result C.io
    (** The next message. It waits as long as the server sends nothing (see
        {{!section-time}Time limits}).

        - The result is [Ok None] when the WebSocket is closed normally: the
          server sent a Close frame, or the connection ended after {!send_close}
          or {!close}.
        - The result is [Error `Closed] if the connection ended without a Close
          frame from the server.
        - The result is [Error `Timeout] if the server did not answer a Ping
          sent because of [ping_interval].
        - If the server breaks the protocol, or sends invalid UTF-8 or a message
          that is too large, [receive] tries to send a Close frame that says so,
          closes the connection, and returns the error. Later calls return the
          same error.

        [receive] also answers the pings of the server, unless [auto_pong] is
        [false], and its Close frame.

        Raises [Invalid_argument] if another call to [receive] is in progress.
        While a call to {!close} waits for the server's Close frame, it returns
        [Ok None]. *)

    val send : t -> message -> (unit, error) result C.io
    (** Sends a message. The result is [Error `Invalid_utf8] if a {!Text} is not
        valid UTF-8, and [Error `Closed] if the WebSocket is closing or closed.
        Several fibers may call it at once.

        If the connection fails, the result is [Error (`Http _)]. Call
        {!receive} then: the server may have sent a Close frame that says why,
        with {!close_code}, before it closed the connection. The connection
        closes after [close_timeout] at most. *)

    val send_text : t -> string -> (unit, error) result C.io
    (** [send_text t s] is [send t (Text s)]. *)

    val send_binary : t -> string -> (unit, error) result C.io
    (** [send_binary t s] is [send t (Binary s)]. *)

    val ping : ?payload:string -> t -> (unit, error) result C.io
    (** Sends a Ping. Raises [Invalid_argument] if [payload] is longer than 125
        bytes. *)

    val pong : ?payload:string -> t -> (unit, error) result C.io
    (** Sends a Pong that does not answer a Ping. Raises [Invalid_argument] if
        [payload] is longer than 125 bytes. *)

    val send_close :
      ?code:int -> ?reason:string -> t -> (unit, error) result C.io
    (** Sends a Close frame, with the code [1000] by default, and returns. After
        that, {!send} fails, but {!receive} still gives the messages that were
        on their way, then [Ok None].

        If the server's Close frame does not come within [close_timeout], the
        connection closes, and {!receive} returns [Ok None]. If the Close frame
        cannot be written within [close_timeout], the connection closes, and the
        result is [Error `Timeout].

        It does nothing if the WebSocket is already closing or closed. Raises
        [Invalid_argument] if [code] or [reason] is not valid (see
        {!Frame.encode_close}). *)

    val close : ?code:int -> ?reason:string -> t -> (unit, error) result C.io
    (** Closes the WebSocket: sends a Close frame as {!send_close} does, if none
        was sent, waits for the server's, and closes the connection. The
        messages that arrive in the meantime are lost. This takes at most
        [close_timeout], counted from the first Close frame sent.

        If another fiber is waiting in {!receive}, [close] returns as soon as
        its Close frame is written. That {!receive} still gives the messages
        that come before the server's Close frame, then [Ok None].

        The errors and the exceptions are those of {!send_close}. It does
        nothing if the WebSocket is already closed. *)

    val abort : t -> unit
    (** Closes the connection at once, without a Close frame. It may be called
        several times. *)
  end
end

(** The server. It also works in the handlers of [Httpd_router]. *)
module Server : sig
  module Make (S : Httpd.Server.S) : sig
    type t
    (** An open WebSocket. The rules of {!Client.Make.t} about fibers apply here
        too. *)

    type error =
      [ `Http of Httpd.Server.error
      | `Protocol_error of string
      | `Invalid_utf8
      | `Message_too_big
      | `Timeout
      | `Closed ]
    (** The same errors as {!Client.Make.error}. Later versions may add cases
        here too. *)

    val error_to_string : error -> string

    val upgrade :
      ?headers:(string * string) list ->
      ?origins:[ `Any | `Same_host | `List of string list ] ->
      ?select_protocol:(string list -> string option) ->
      ?config:config ->
      ?on_pong:(string -> unit) ->
      S.request ->
      (t -> unit S.io) ->
      S.response
    (** [upgrade req handler] is the response to a request that opens a
        WebSocket. Your httpd handler should return it. If the request is valid,
        the server accepts the WebSocket and calls [handler]. Otherwise, the
        response is an error: [400], [405] or [426] if [req] is not a valid
        WebSocket request, and [403] if its origin is not allowed.

        [origins] says which web pages may open a WebSocket. A browser lets a
        page of any site connect to any server, and sends the user's cookies
        with the request. So a server that relies on cookies must check the
        [Origin] header (RFC 6455 section 10.2):

        - [`Same_host], the default, accepts the pages whose host and port are
          those of the [Host] header;
        - [`List] accepts the pages of the given origins, such as [`List
          ["https://example.com"]]. Use it for the pages of other sites, or
          behind a proxy that changes [Host];
        - [`Any] accepts all pages.

        A request without an [Origin] is accepted, since it does not come from a
        browser.

        [select_protocol] chooses the subprotocol. It is called with those that
        the client offers, the preferred one first, if there are any. It must
        return one of them, or [None]. Otherwise, [upgrade] raises
        [Invalid_argument].

        [headers] are added to the [101] response. The other arguments are those
        of {!Client.Make.connect}, which also says when [upgrade] raises
        [Invalid_argument].

        When [handler] returns, the WebSocket is closed as with {!close}, with
        the code [1000], unless it is closed already. If [handler] raises an
        exception, the code is [1011], and the exception goes to the server's
        [on_error]. If [handler] is cancelled, the connection closes without a
        Close frame. *)

    val of_upgraded :
      ?protocol:string ->
      ?headers:(string * string) list ->
      ?config:config ->
      ?on_pong:(string -> unit) ->
      S.Upgraded.t ->
      t
    (** A WebSocket over a connection that has already switched protocols, for
        programs that do the opening handshake themselves. *)

    val protocol : t -> string option
    (** The subprotocol that both sides agreed on, if any. *)

    val headers : t -> (string * string) list
    (** The headers of the client's upgrade request. *)

    val close_code : t -> int option
    val close_reason : t -> string option

    val receive : t -> (message option, error) result S.io
    (** Like {!Client.Make.receive}. *)

    val send : t -> message -> (unit, error) result S.io
    (** Like {!Client.Make.send}, but if the client does not read, it fails
        after the server's [write_timeout]. *)

    val send_text : t -> string -> (unit, error) result S.io
    val send_binary : t -> string -> (unit, error) result S.io
    val ping : ?payload:string -> t -> (unit, error) result S.io
    val pong : ?payload:string -> t -> (unit, error) result S.io

    val send_close :
      ?code:int -> ?reason:string -> t -> (unit, error) result S.io
    (** Like {!Client.Make.send_close}. *)

    val close : ?code:int -> ?reason:string -> t -> (unit, error) result S.io
    (** Like {!Client.Make.close}. *)

    val abort : t -> unit
    (** Like {!Client.Make.abort}. *)
  end
end
