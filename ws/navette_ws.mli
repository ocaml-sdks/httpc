(** RFC 6455 WebSocket client and server over {!Httpc} and {!Httpd}.

    [navette-ws] builds WebSocket framing, opening handshake validation,
    subprotocol negotiation, fragmentation reassembly, UTF-8 validation,
    automatic ping/pong, and close handshakes on top of {!Httpc.Client.S.upgrade}
    and {!Httpd.Server.S.upgrade}. It is parameterized over any driver
    ([Httpc_eio], [Httpc_lwt], [Httpc_async], OpenSSL drivers, and the
    virtual test runner) with zero runtime-specific code.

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

    {1:time Time limits}

    What navette-ws limits in time:
    - the closing handshake. Once a side has sent its Close frame, by
      [send_close] or [close], the peer has [close_timeout] seconds (5 by
      default) to answer with its own, after which the connection closes.
      The Close frame itself, if the socket does not take it, has as long,
      and so has the echo of a peer's Close, or the Close sent after a
      protocol error.
    - if asked, the peer's silence: with [ping_interval], a Ping goes out
      after that many seconds without a byte from the peer, and if nothing
      comes within [ping_timeout], the connection is dropped and
      [receive] returns [Error `Timeout]. Only [receive] reads, and so sees
      the Pong: the connection is dropped only if a [receive] has been
      waiting since the Ping. Off by default.

    What is the caller's: the time a message takes to come, and to go.
    [receive] waits as long as the peer says nothing (the upgraded
    connection has no read or idle timeout, on either side); [send] waits
    as long as the peer does not read, on the client (the server has its
    [write_timeout]), and so does the Pong that [receive] writes to answer
    a Ping. To bound them, run them under the driver's own timeout, such as
    {!Httpc.Client.S.Io.with_timeout}, and call [abort] when it passes. *)

type message =
  | Text of string  (** Valid UTF-8 text message. *)
  | Binary of string  (** Arbitrary binary payload. *)

type protocol_error =
  [ `Protocol_error of string | `Invalid_utf8 | `Message_too_big ]
(** Errors reported when a peer violates RFC 6455 framing, UTF-8, or message
    size rules. *)

val default_close_timeout : float
(** Default time for the closing handshake, in seconds: [5.]. *)

val default_max_message : int
(** Default maximum reassembled message size: 16 MiB ([16 * 1024 * 1024]).
    A peer that declares a large message must send its bytes for the memory
    to be taken: buffers grow as they come. *)

(** Standard RFC 6455 and IANA WebSocket close status codes. *)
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
  (** [is_valid_wire code] is [true] iff [code] may appear on the wire in a
      WebSocket Close frame ([1000..1003], [1007..1014], or [3000..4999]).
      Codes such as [1005], [1006], and [1015] are pseudo-codes that must
      never be sent on the wire. *)
end

(** RFC 6455 opening handshake helpers. *)
module Handshake : sig
  val magic_guid : string
  (** ["258EAFA5-E914-47DA-95CA-C5AB0DC85B11"]. *)

  val accept_key : string -> string
  (** [accept_key key] computes the RFC 6455 [Sec-WebSocket-Accept] value:
      [Base64(SHA-1(key ^ magic_guid))]. *)

  val is_valid_key : string -> bool
  (** [is_valid_key s] is [true] iff [s] (trimmed of optional whitespace) is a
      canonical RFC 4648 Base64 encoding of 16 bytes. *)

  val parse_protocols : string list -> (string list, string) result
  (** [parse_protocols values] parses one or more [Sec-WebSocket-Protocol]
      header values into an ordered list of unique RFC 9110 tokens. *)
end

(** Low-level RFC 6455 frame representation, encoder, and incremental parser. *)
module Frame : sig
  type opcode = Continuation | Text | Binary | Close | Ping | Pong

  val opcode_to_string : opcode -> string

  type t = { fin : bool; opcode : opcode; payload : string }
  type frame = t

  val encode : mask:string option -> t -> string
  (** [encode ~mask frame] serializes [frame] to wire bytes. Pass [Some key]
      (a 4-byte string) for client-to-server frames and [None] for
      server-to-client frames. Raises [Invalid_argument] if a control frame
      has [fin = false] or payload longer than 125 bytes, or if [mask] is not
      4 bytes. *)

  val encode_close :
    ?code:int -> ?reason:string -> mask:string option -> unit -> string
  (** [encode_close ?code ?reason ~mask ()] serializes a Close control frame.
      Raises [Invalid_argument] if [reason] is non-empty without [code], if
      [code] fails {!Close_code.is_valid_wire}, if [reason] exceeds 123 bytes
      or is not valid UTF-8, or if [mask] is not 4 bytes. *)

  val decode_close_payload :
    string -> ((int * string) option, protocol_error) result
  (** Decodes a Close frame's payload into [None] (empty payload) or
      [Some (code, reason)], rejecting length 1, invalid wire status codes,
      and non-UTF-8 reasons. *)

  (** Incremental zero-copy RFC 6455 frame parser. *)
  module Parser : sig
    type t

    val create : mode:[ `Client | `Server ] -> t
    (** [create ~mode] initializes a frame parser:
        - [`Client]: expects unmasked server-to-client frames;
        - [`Server]: expects masked client-to-server frames. *)

    val step_bigstring :
      ?max_data_len:int ->
      t ->
      Bigstringaf.t ->
      off:int ->
      len:int ->
      int * [ `Need_input | `Frame of frame | `Error of protocol_error ]
    (** Feeds up to [len] bytes starting at [off], returning
        [(consumed, event)]. [max_data_len] caps data frame payloads,
        checked on the frame's header (default {!default_max_message});
        control frames are always capped at 125 bytes. The payload's buffer
        grows as its bytes come, from 64 KiB, so that the memory held
        follows the bytes received, not the length that a header declares.
        Once [`Error] is returned, the parser remains in the failed state. *)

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

(** WebSocket client over any {!Httpc.Client.S} driver. *)
module Client : sig
  module Make (C : Httpc.Client.S) : sig
    type t
    (** An open client WebSocket connection. One fiber may call {!receive}
        while other fibers call {!send}, {!ping}, {!pong}, {!send_close}, or
        {!close}. *)

    type error =
      [ `Http of Httpc.Client.error
      | `Handshake of string
      | `Protocol_error of string
      | `Invalid_utf8
      | `Message_too_big
      | `Timeout
        (** The peer did not take a Close frame within [close_timeout], or
              said nothing within [ping_timeout] of a keep-alive's Ping. *)
      | `Closed ]

    val error_to_string : error -> string

    val connect :
      C.t ->
      ?timeout:float ->
      ?response_timeout:float ->
      ?read_timeout:float ->
      ?headers:(string * string) list ->
      ?protocols:string list ->
      ?max_message:int ->
      ?auto_pong:bool ->
      ?on_pong:(string -> unit) ->
      ?rng:(int -> string) ->
      ?close_timeout:float ->
      ?ping_interval:float ->
      ?ping_timeout:float ->
      string ->
      ([ `Connected of t | `Rejected of C.response ], error) result C.io
    (** [connect client url] performs an RFC 6455 opening handshake over
        {!C.upgrade} (supporting [ws://], [wss://], [http://], [https://],
        TLS, and proxy CONNECT tunnels).

        - Returns [Ok (`Connected ws)] once the server answers [101] with a
          valid [Sec-WebSocket-Accept], no unexpected extensions, and (if set)
          an offered [Sec-WebSocket-Protocol].
        - Returns [Ok (`Rejected resp)] if the server answered with a non-101
          HTTP response (such as [401] or [403]). The caller owns [resp.body]
          and should read or {!C.Body.abort} it.
        - Returns [Error (`Handshake msg)] if the [101] response broke the
          WebSocket handshake (the upgraded connection is closed before
          returning).

        [max_message] caps reassembled message sizes (default
        {!default_max_message}, 16 MiB). [auto_pong] defaults to [true]
        (incoming pings are answered automatically inside {!receive}).
        [on_pong], if provided, is invoked with the payload of each incoming
        pong frame. [rng] defaults to [Mirage_crypto_rng.generate], seeding
        from the OS via [Mirage_crypto_rng_unix.use_default] if needed.

        [close_timeout] (default {!default_close_timeout}; [infinity] waits
        without limit) bounds the closing handshake. [ping_interval], if
        given, turns on the keep-alive, with [ping_timeout] (by default,
        [ping_interval]) for the answer: see {{!section-time}Time limits}.

        Raises [Invalid_argument] if [max_message < 0], [protocols] contains
        an invalid or duplicate token, or a duration is not positive or is
        [1e9] or more ([close_timeout] may be [infinity]). *)

    val of_upgraded :
      ?protocol:string ->
      ?max_message:int ->
      ?auto_pong:bool ->
      ?on_pong:(string -> unit) ->
      ?rng:(int -> string) ->
      ?close_timeout:float ->
      ?ping_interval:float ->
      ?ping_timeout:float ->
      C.Upgraded.t ->
      t
    (** Wraps an already-upgraded client connection in WebSocket framing
        (client mode: outgoing frames masked, incoming frames unmasked). *)

    val protocol : t -> string option
    (** The negotiated [Sec-WebSocket-Protocol], if any. *)

    val headers : t -> (string * string) list
    (** The headers of the server's [101 Switching Protocols] response. *)

    val close_code : t -> int option
    (** The status code from the server's Close frame once received, or [None]
        before or if the server closed without a status code. *)

    val close_reason : t -> string option
    (** The UTF-8 reason text from the server's Close frame once received with
        a status code, or [None] otherwise. *)

    val receive : t -> (message option, error) result C.io
    (** Reads the next complete {!message}, reassembling fragmented frames and
        handling control frames (automatic Pong replies when [auto_pong] is
        [true], and Close echoing).

        Returns [Ok None] on a clean close (peer sent a Close frame, or the
        connection ended after {!send_close} / {!close}). Returns
        [Error `Closed] if the peer dropped the connection without a WebSocket
        Close frame, and [Error `Timeout] if the keep-alive gave up. On a
        protocol error, invalid UTF-8, or oversized message, attempts to send
        a matching Close frame ([1002], [1007], or [1009]), closes the
        connection, and returns the error, then and at each later call.

        It waits for as long as the peer sends nothing, without a time limit
        of its own (see {{!section-time}Time limits}). While {!close} waits
        for the peer's Close, it returns [Ok None].

        Only one fiber may call {!receive} at a time; concurrent calls raise
        [Invalid_argument]. *)

    val send : t -> message -> (unit, error) result C.io
    (** Sends a {!Text} or {!Binary} message. Returns [Error `Invalid_utf8] if
        a {!Text} payload is not valid UTF-8, or [Error `Closed] once closing
        or closed. Safe to call concurrently from multiple fibers and alongside
        {!receive}. *)

    val send_text : t -> string -> (unit, error) result C.io
    (** Shortcut for [send t (Text s)]. *)

    val send_binary : t -> string -> (unit, error) result C.io
    (** Shortcut for [send t (Binary s)]. *)

    val ping : ?payload:string -> t -> (unit, error) result C.io
    (** Sends a Ping control frame. Raises [Invalid_argument] if [payload]
        exceeds 125 bytes. *)

    val pong : ?payload:string -> t -> (unit, error) result C.io
    (** Sends an unsolicited Pong control frame. Raises [Invalid_argument] if
        [payload] exceeds 125 bytes. *)

    val send_close :
      ?code:int -> ?reason:string -> t -> (unit, error) result C.io
    (** Sends a Close frame (default code [1000]) and prevents further sends,
        while leaving the read side open so {!receive} can read any in-flight
        messages and the peer's Close frame. If that Close does not come
        within [close_timeout], the connection closes, and {!receive} returns
        [Ok None]. If the Close frame cannot be written within
        [close_timeout], the connection closes, and the result is
        [Error `Timeout]. Idempotent if already closing or closed. Raises
        [Invalid_argument] on invalid [code] or [reason]. *)

    val close : ?code:int -> ?reason:string -> t -> (unit, error) result C.io
    (** Sends a Close frame (default code [1000]) if not already sent, waits
        for the peer's Close, dropping the messages that come before it, and
        closes the connection. The whole takes [close_timeout] at most, from
        the first Close frame sent. If another fiber is in {!receive}, [close]
        returns once its Close frame is written, and that {!receive} goes on
        with the messages that come before the peer's Close, then returns
        [Ok None]. Results are as
        {!send_close}'s. Idempotent if already closed. Raises
        [Invalid_argument] on invalid [code] or [reason]. *)

    val abort : t -> unit
    (** Synchronously closes the underlying connection without sending a Close
        frame. Idempotent. *)
  end
end

(** WebSocket server over any {!Httpd.Server.S} driver (also plugs directly
    into [Httpd_router] handlers). *)
module Server : sig
  module Make (S : Httpd.Server.S) : sig
    type t
    (** An open server WebSocket connection. *)

    type error =
      [ `Http of Httpd.Server.error
      | `Protocol_error of string
      | `Invalid_utf8
      | `Message_too_big
      | `Timeout
      | `Closed ]
    (** As {!Client.Make.error}. *)

    val error_to_string : error -> string

    val upgrade :
      ?headers:(string * string) list ->
      ?origins:[ `Any | `Same_host | `List of string list ] ->
      ?select_protocol:(string list -> string option) ->
      ?max_message:int ->
      ?auto_pong:bool ->
      ?on_pong:(string -> unit) ->
      ?close_timeout:float ->
      ?ping_interval:float ->
      ?ping_timeout:float ->
      S.request ->
      (t -> unit S.io) ->
      S.response
    (** [upgrade req handler] validates [req] as an RFC 6455 opening handshake
        and returns either:
        - a [101 Switching Protocols] {!S.type-response} that runs [handler ws] on
          the upgraded WebSocket connection; or
        - an HTTP error response ([400], [405], or [426]) if [req] is not a
          valid WebSocket upgrade request, or [403] if its [Origin] is not
          allowed.

        [origins] says which web pages may connect. Browsers let any site open
        a WebSocket to any server, and send the user's cookies with it: a
        server that trusts them must check the [Origin] header (RFC 6455
        section 10.2). [`Same_host], the default, wants the host and port of
        the request's [Host]; behind a proxy that changes [Host], or for
        pages of other sites, give their origins, such as
        [`List ["https://example.com"]]. [`Any] checks nothing. A request
        without [Origin], which does not come from a browser, is accepted.

        If [select_protocol] is provided and the client offered subprotocols,
        it is called with the offered list in preference order; returning
        [Some proto] negotiates [proto] (raising [Invalid_argument] if [proto]
        was not offered by the client). [headers] are extra headers included in
        the [101] response. [close_timeout], [ping_interval] and
        [ping_timeout] are as {!Client.Make.connect}'s.

        When [handler] returns, the connection is closed as {!close} does,
        with [1000], unless it was already; when it raises, with [1011], and
        the exception goes on to the server's [on_error]. If it is cancelled,
        the connection is dropped. Raises [Invalid_argument] as
        {!Client.Make.connect}. *)

    val of_upgraded :
      ?protocol:string ->
      ?headers:(string * string) list ->
      ?max_message:int ->
      ?auto_pong:bool ->
      ?on_pong:(string -> unit) ->
      ?close_timeout:float ->
      ?ping_interval:float ->
      ?ping_timeout:float ->
      S.Upgraded.t ->
      t
    (** Wraps an already-upgraded server connection in WebSocket framing
        (server mode: outgoing frames unmasked, incoming frames masked). *)

    val protocol : t -> string option
    (** The negotiated [Sec-WebSocket-Protocol], if any. *)

    val headers : t -> (string * string) list
    (** The headers of the client's upgrade request. *)

    val close_code : t -> int option
    val close_reason : t -> string option

    val receive : t -> (message option, error) result S.io
    (** As {!Client.Make.receive}. *)

    val send : t -> message -> (unit, error) result S.io
    (** As {!Client.Make.send}. A write that the client does not take fails
        after the server's [write_timeout]. *)

    val send_text : t -> string -> (unit, error) result S.io
    val send_binary : t -> string -> (unit, error) result S.io
    val ping : ?payload:string -> t -> (unit, error) result S.io
    val pong : ?payload:string -> t -> (unit, error) result S.io

    val send_close :
      ?code:int -> ?reason:string -> t -> (unit, error) result S.io
    (** As {!Client.Make.send_close}. *)

    val close : ?code:int -> ?reason:string -> t -> (unit, error) result S.io
    (** As {!Client.Make.close}. *)

    val abort : t -> unit
    (** As {!Client.Make.abort}. *)
  end
end
