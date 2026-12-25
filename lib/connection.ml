(* One connection, without I/O: TLS (Tls.Engine) under HTTP/1.1 (httpun's
   client connection) or HTTP/2 (h2's), or either in clear.

   The protocol is known once the TLS handshake is done (ALPN), or from
   the start, or once the driver says ([choose]); the codec is made then.
   Reading: the bytes from the socket go to TLS, and the data it decrypts
   to [plain], which the codec takes from as it can (httpun stops while a
   response body is not taken). Writing: what the codec writes is
   encrypted and handed to the driver; the codec is told it was written
   once the driver says so. *)

module H = Httpun

type tls =
  | No_tls
  | Handshaking of Tls.Engine.state
  | Established of Tls.Engine.state
  | Tls_closed

type protocol = [ `Http1 | `Http2 ]

(* TLS to an https:// proxy, under the connection's own bytes (TLS to the
   host, or HTTP in clear): its handshake, and the CONNECT exchange if any,
   were done before the connection was made. Its records to write, those
   that answer the proxy's included, wait in [records], in the order the
   state made them. *)
type proxy_tls = {
  mutable state : Tls.Engine.state option; (* [None] once closed *)
  records : string Queue.t;
}

type reason =
  [ `Closed_before_response
  | `Lost of string
  | `Malformed_response of string
  | `Failed of string
  | `Reset of int
  | `Refused
  | `Handshake_refused of string
  | `Aborted ]

type error = { sent : bool; reason : reason }

(* The codes of RFC 9113 §7. *)
let reset_to_string code =
  let name =
    match code with
    | 0x0 -> "NO_ERROR"
    | 0x1 -> "PROTOCOL_ERROR"
    | 0x2 -> "INTERNAL_ERROR"
    | 0x3 -> "FLOW_CONTROL_ERROR"
    | 0x4 -> "SETTINGS_TIMEOUT"
    | 0x5 -> "STREAM_CLOSED"
    | 0x6 -> "FRAME_SIZE_ERROR"
    | 0x7 -> "REFUSED_STREAM"
    | 0x8 -> "CANCEL"
    | 0x9 -> "COMPRESSION_ERROR"
    | 0xa -> "CONNECT_ERROR"
    | 0xb -> "ENHANCE_YOUR_CALM"
    | 0xc -> "INADEQUATE_SECURITY"
    | 0xd -> "HTTP_1_1_REQUIRED"
    | _ -> "unknown code"
  in
  Printf.sprintf
    "the server reset the stream before the response's end: %s (0x%x)" name code

let error_to_string e =
  match e.reason with
  | `Refused -> "the server refused the request, without processing it"
  | reason ->
      let reason =
        match reason with
        | `Closed_before_response -> "the connection closed before the response"
        | `Malformed_response m -> "malformed response: " ^ m
        | `Lost m | `Failed m | `Handshake_refused m -> m
        | `Reset code -> reset_to_string code
        | `Aborted -> "aborted"
        | `Refused -> assert false
      in
      if e.sent then reason else reason ^ " (the request was not sent)"

type response = { status : int; headers : (string * string) list }

(* The step functions of httpun's and h2's client connections. *)
type codec = {
  next_read_operation : unit -> [ `Read | `Yield | `Close ];
  read : Bigstringaf.t -> off:int -> len:int -> int;
  read_eof : Bigstringaf.t -> off:int -> len:int -> int;
  yield_reader : (unit -> unit) -> unit;
  next_write_operation :
    unit ->
    [ `Write of string list
    | `Write_iovecs of Bigstringaf.t H.IOVec.t list
    | `Yield
    | `Close ];
  report_write_result : [ `Ok of int | `Closed ] -> unit;
  yield_writer : (unit -> unit) -> unit;
  codec_shutdown : unit -> unit;
}

(* [W_pass] and [R_pass]: after [101 Switching Protocols], the bytes both
   ways, past httpun ([pass]). *)
type writer =
  | W1 of H.Body.Writer.t
  | W2 of H2.Body.Writer.t
  | W_pass
  | No_writer

type reader = R1 of H.Body.Reader.t | R2 of H2.Body.Reader.t | R_pass

type request = {
  conn : t;
  id : int; (* the HTTP/2 stream, 0 over HTTP/1.1 *)
  start_taken : int; (* [conn.taken] when the request started *)
  start_read : int; (* [conn.codec_read] when it started *)
  mutable writer : writer;
  mutable reader : reader option;
  mutable responded : bool;
  mutable ended : bool; (* [on_error] called, or the body read to its end *)
  mutable body_closed : bool;
  mutable refused : bool; (* the server says it did not process it *)
  mutable server_ended : bool; (* HTTP/2: END_STREAM from the server *)
  mutable cut : bool;
      (* HTTP/2: reset with NO_ERROR before END_STREAM, which h2 takes for
         the body's end *)
  mutable reset : int32 option;
      (* HTTP/2: the code of the server's reset, seen before h2 reads it: h2
         reports the errors that it finds itself in the same way *)
  mutable failed : reason option;
      (* HTTP/2: the server's error, that the caller gets once it has read
         what came before it (see [server_error]) *)
  mutable held : (Bigstringaf.t * int * int) option;
      (* the first of the chunks that came before [failed] *)
  mutable flushes : (unit -> unit) list; (* waiting for [flush] *)
  mutable pending_eof : (unit -> unit) option;
  mutable on_continue : ([ `Continue | `Final ] -> unit) option;
      (* the [on_eof] of a read in progress, called if the request fails *)
  meth : string;
  mutable until_close : bool;
      (* HTTP/1.1: the end of the connection is that of the response's body,
         which has neither a length nor chunks *)
  mutable expected : int64 option;
      (* HTTP/2: the body's length, from Content-Length *)
  mutable received : int64; (* HTTP/2: the bytes of the body read *)
  mutable pin : Bigstringaf.t option;
      (* HTTP/2: the [plain] that the chunk given last is a slice of, until
         the next read (see [read_body_slice]) *)
  mutable trailers : (string * string) list; (* the response's *)
  upgrade : bool; (* HTTP/1.1: asks to switch protocols *)
  on_response : response -> unit;
  on_error : error -> unit;
}

and h2 = {
  h2 : H2.Client_connection.t;
  tap : H2_tap.t;
  mutable settings : bool; (* the server's first SETTINGS arrived *)
  mutable max_concurrent : int option;
  mutable next_stream : int32;
  mutable streams_exhausted : bool;
  mutable goaway_received : bool;
      (* the server sent GOAWAY: h2 then ends the streams itself, refusing
         those it did not process *)
  mutable to_ack : int;
      (* PING and SETTINGS frames since the last write that ended: h2 queues
         an acknowledgement for each *)
}

and proto = Pending | P1 of H.Client_connection.t | P2 of h2

(* The connection handed over after [101 Switching Protocols]: a codec that
   passes the bytes on as they are. *)
and pass = {
  mutable on_read :
    ((Bigstringaf.t -> off:int -> len:int -> unit) * (unit -> unit)) option;
      (* a read waiting for bytes *)
  mutable reader_waiting : (unit -> unit) option; (* [yield_reader]'s *)
  mutable held : string; (* bytes that came with the end of the input *)
  mutable ready : (unit -> unit) option;
      (* a read's callback, called once [plain] has moved past its bytes *)
  mutable input_ended : bool;
  mutable live : bool;
      (* httpun's read of the 101's head has returned: [plain] holds the new
         protocol's bytes only *)
  queue : string Queue.t; (* written, and not taken yet *)
  mutable queued : int; (* the bytes written so far *)
  mutable done_ : int; (* those handed to the socket *)
  mutable skip : int;
      (* httpun's bytes in the write in flight at the switch, not the new
         protocol's *)
  mutable marks : (int * (unit -> unit)) list;
      (* flushes, waiting for [done_] to reach their count *)
  mutable writer_waiting : (unit -> unit) option; (* [yield_writer]'s *)
  mutable write_failed : bool;
      (* the socket takes no more bytes, but the server's last ones may
         still come: only the writing is over *)
  mutable closed : bool; (* both ways *)
}

and t = {
  stream_window : int; (* HTTP/2: each stream's *)
  tls_tracing : bool; (* whether ocaml-tls may log what it decrypts *)
  sensitive : string -> bool; (* headers never indexed by HPACK *)
  https : bool;
  http1 : bool; (* whether ALPN may settle on HTTP/1.1 *)
  mutable proto : proto;
  mutable codec : codec option;
  mutable tls : tls;
  out : string Queue.t; (* TLS records to write before the codec's bytes *)
  raw : Bigstringaf.t; (* where the socket's bytes are read *)
  mutable plain : Bigstringaf.t; (* decrypted bytes the codec has not taken *)
  mutable plain_off : int;
  mutable plain_len : int;
  mutable direct_read : bool; (* next_read handed out [plain] directly *)
  mutable pins : int;
      (* chunks given that are slices of [plain], which must stay as they
         are: [plain] is then not compacted (see [read_body_slice]) *)
  mutable prev_plain : (Bigstringaf.t * int) option;
      (* previous [plain] buffer still pinned by callers, with its pin count *)
  mutable spare : Bigstringaf.t option; (* reusable buffer for pinned swaps *)
  mutable handed : bool; (* see [handed_over] *)
  mutable response_head : bool; (* see [response_head_handed] *)
  mutable writing : int option; (* the codec's bytes in the write in flight *)
  mutable taken : int; (* the codec's bytes taken for writing *)
  mutable codec_read : int; (* bytes the codec has taken *)
  mutable head : int option;
      (* HTTP/1.1: a response's head is awaited; [plain] holds it until it
         is whole, before httpun sees it: the bytes looked at so far *)
  mutable interim : int; (* HTTP/1.1: interim responses (1xx) dropped *)
  mutable eof : bool; (* the input ended *)
  mutable cut_at_eof : bool;
      (* HTTP/1.1: bytes of a head were waiting when the input ended *)
  mutable reading_ended : bool;
  mutable failure : string option;
  mutable handshake_refused : bool;
      (* TLS 1.3: the server refused the handshake once the client's side
         had ended, before sending any data (see [tls_failure]) *)
  mutable heard : bool; (* data came from the server, after TLS's handshake *)
  mutable write_failure : string option;
      (* The socket failed while writing: the reading goes on, since the
         server may have answered (an early error, typically). *)
  active : (int, request) Hashtbl.t;
      (* by stream id: one per HTTP/2 stream, id 0 over HTTP/1.1 *)
  mutable writer_waiter : (unit -> unit) option;
  mutable codec_writer_waiting : bool;
  mutable on_change : unit -> unit;
  mutable on_goaway : last:int -> code:int -> debug:string -> unit;
  mutable shut : bool;
  mutable unsent_failed : bool;
      (* A request was reported [sent = false], on HTTP/1.1 or on a connection
         that fails or closes, while its bytes may still sit in the codec's
         buffer: do not flush the codec to the socket. *)
  mutable pass : pass option;
  mutable proxy_tls : proxy_tls option;
  mutable in_codec : bool; (* in the codec's [read] or [read_eof] *)
  mutable after_codec : (unit -> unit) list;
      (* what waits for the codec to return, the last first *)
}

(* Each stream may hold this many bytes of a response body not read yet, by
   default; the connection's window, shared by its streams, is the largest,
   so that streams whose bodies are not read do not hold back the others. *)
let default_stream_window = 4 * 1024 * 1024
let connection_window = Int32.max_int

(* The largest response head, status line and headers, or HTTP/2 block of
   headers; and the most interim responses (1xx) before the response. *)
let max_head = 256 * 1024
let max_interim = 16

(* Until the server says how many streams it takes. *)
let default_max_concurrent = 100

(* Before each call to ocaml-tls that may write logs: see [Tls_logs]. The
   sources are those of ocaml-tls, which has started before this module. *)
let silence_tls : unit -> unit = Navette_wire.Tls_logs.silence ()

let engine t f =
  if not t.tls_tracing then silence_tls ();
  f

let failure t = t.failure
let handshake_refused t = t.handshake_refused
let is_closed t = t.reading_ended
let set_on_change t f = t.on_change <- f
let set_on_goaway t f = t.on_goaway <- f

let protocol t =
  match t.proto with
  | Pending -> None
  | P1 _ -> Some `Http1
  | P2 _ -> Some `Http2

let is_ready t =
  t.failure = None && t.write_failure = None && (not t.reading_ended)
  && (not t.shut)
  && (match t.tls with No_tls | Established _ -> true | _ -> false)
  && match t.proto with Pending -> false | P1 _ -> true | P2 h -> h.settings

let is_tls_done t =
  match t.tls with
  | No_tls | Established _ -> true
  | Handshaking _ | Tls_closed -> false

let takes_no_more t =
  t.shut || t.write_failure <> None
  || match t.proto with P2 h -> h.streams_exhausted | Pending | P1 _ -> false

let is_going_away t =
  match t.proto with
  | P2 h -> H2.Client_connection.is_going_away h.h2
  | Pending | P1 _ -> false

(* The active requests in the order they started: stream ids grow. Over
   HTTP/1.1, there is one at most, with id 0. *)
let in_order t =
  Hashtbl.fold (fun _ r acc -> r :: acc) t.active []
  |> List.sort (fun a b -> Int.compare a.id b.id)

let is_active r =
  match Hashtbl.find_opt r.conn.active r.id with
  | Some x -> x == r
  | None -> false

let active t = Hashtbl.length t.active

(* Over HTTP/1.1, once no request is active: whether httpun keeps the
   connection. It closes it after a response that is the last one
   (Connection: close, HTTP/1.0), or bytes that no request asked for. The
   reading loop learns it from the next read operation, but it may have
   yielded since the bytes came: a request given to the connection meanwhile
   would never be written. Within a call of the codec, its state is not
   settled: the connection is asked again before a request starts. *)
let h1_persists t h1 =
  t.in_codec
  || t.plain_len = 0
     &&
     match H.Client_connection.next_read_operation h1 with
     | `Close -> false
     | `Read | `Yield -> true

let capacity t =
  if not (is_ready t) then 0
  else
    match t.proto with
    | Pending -> 0
    | P1 h1 -> if Hashtbl.length t.active = 0 && h1_persists t h1 then 1 else 0
    | P2 h ->
        if h.streams_exhausted || H2.Client_connection.is_going_away h.h2 then 0
        else
          max 0
            (Option.value h.max_concurrent ~default:default_max_concurrent
            - Hashtbl.length t.active)

let can_take t = capacity t > 0

let is_spent t =
  match t.proto with
  | P1 h1 -> Hashtbl.length t.active = 0 && not (h1_persists t h1)
  | Pending | P2 _ -> false

let wake_writer t =
  match t.writer_waiter with
  | None -> ()
  | Some k ->
      t.writer_waiter <- None;
      k ()

let on_writable t k = t.writer_waiter <- Some k

(* Requests *)

(* No request started now has its bytes written: what the codec holds is
   dropped ([unsent_failed]), or the socket takes nothing any more. *)
let writes_no_more t =
  t.unsent_failed || t.failure <> None || t.write_failure <> None || t.shut
  || t.eof || t.reading_ended

(* A request whose bytes were not handed to the socket is in the codec
   still. Over HTTP/1.1, a request that fails takes its connection with it,
   and [request_error] has those bytes dropped. Over HTTP/2, they stay in
   h2, since HPACK's state counts the headers among them: they go out once
   the socket takes them, the reset after them, and the server may process
   the request, unless the connection is over too. *)
let sent r =
  (not r.refused)
  && (r.conn.taken > r.start_taken
     ||
     match r.conn.proto with
     | P2 _ -> not (writes_no_more r.conn)
     | P1 _ | Pending -> false)

let body_closed r = r.body_closed
let trailers r = r.trailers

let call_flushes r =
  let ks = r.flushes in
  r.flushes <- [];
  List.iter (fun k -> k ()) ks

let remove r =
  let t = r.conn in
  if is_active r then Hashtbl.remove t.active r.id

(* [f], once the codec has returned to the connection: h2 calls the
   callbacks of a response before it updates the state of its stream. *)
let after_codec t f =
  if t.in_codec then t.after_codec <- f :: t.after_codec else f ()

(* The connection can take another request once this one has its response
   read to its end and its body closed. *)
let release r =
  if r.ended && r.body_closed && is_active r then (
    remove r;
    r.conn.on_change ())

(* [Expect: 100-continue]: what the server said first. *)
let continue_ r v =
  match r.on_continue with
  | Some k ->
      r.on_continue <- None;
      k v
  | None -> ()

let request_error r reason =
  continue_ r `Final;
  if not r.ended then (
    (match reason with
    | `Refused | `Handshake_refused _ -> r.refused <- true
    | _ -> ());
    let was_sent = sent r in
    (* Said not sent, so its bytes must not go. A request refused by the
       server over HTTP/2 leaves the others' bytes alone. *)
    (if not was_sent then
       match r.conn.proto with
       | P2 _ when not (writes_no_more r.conn) -> ()
       | P1 _ | P2 _ | Pending -> r.conn.unsent_failed <- true);
    r.ended <- true;
    remove r;
    call_flushes r;
    r.on_error { sent = was_sent; reason };
    (match r.pending_eof with
    | Some k ->
        r.pending_eof <- None;
        k ()
    | None -> ());
    r.conn.on_change ())

(* An error from the server, or of the connection. Over HTTP/2, h2 may hold
   chunks of the body that came before it and that the caller has not asked
   for, such as gRPC messages before a reset: the caller gets them first,
   then the error, however late it reads. The rest of the request's body is
   not sent meanwhile. A read that waits shows that h2 holds none. *)
let server_error r reason =
  match r.reader with
  | Some (R2 body) when (not r.ended) && r.failed = None && r.pending_eof = None
    ->
      (* h2 does not always close the body of a stream that fails. *)
      H2.Body.Reader.close body;
      H2.Body.Reader.schedule_read body ~on_eof:ignore
        ~on_read:(fun buf ~off ~len -> r.held <- Some (buf, off, len));
      if r.held = None then request_error r reason
      else (
        r.failed <- Some reason;
        r.body_closed <- true;
        call_flushes r;
        r.conn.on_change ())
  | _ -> if r.failed = None then request_error r reason

(* An HTTP/2 response with nothing more to come, in full or up to an error:
   h2 holds the rest of its body, which the caller reads to its end,
   whatever becomes of the connection. *)
let whole_h2 r =
  match r.reader with
  | Some (R2 _) -> (r.server_ended && not r.cut) || r.failed <> None
  | Some (R1 _ | R_pass) | None -> false

(* The requests fail with the connection's first failure, not with what
   followed from it, such as reading a socket closed because of it. An
   HTTP/2 response that came in full stands. *)
let fail t msg =
  if t.failure = None then t.failure <- Some msg;
  let msg = Option.value t.failure ~default:msg in
  let reason =
    if t.handshake_refused then `Handshake_refused msg else `Failed msg
  in
  List.iter
    (fun r -> if not (whole_h2 r) then server_error r reason)
    (in_order t);
  t.on_change ()

(* Over HTTP/2, a PING: [k true] once acknowledged, [k false] if the
   connection closes first. *)
let ping t k =
  match t.proto with
  | P2 h2
    when t.failure = None && t.write_failure = None && (not t.shut)
         && not t.reading_ended ->
      H2.Client_connection.ping h2.h2 (fun r -> k (Result.is_ok r));
      wake_writer t;
      true
  | _ -> false

let messages t =
  match t.proto with P2 h2 -> H2_tap.messages h2.tap | Pending | P1 _ -> 0

let shutdown t =
  if not t.shut then (
    t.shut <- true;
    (* An HTTP/2 response that came in full stands, as in [fail]. *)
    List.iter
      (fun r -> if not (whole_h2 r) then request_error r `Aborted)
      (in_order t);
    (match t.codec with
    | Some c -> c.codec_shutdown ()
    | None -> (
        match t.tls with
        | Handshaking st | Established st ->
            let _, alert = engine t Tls.Engine.send_close_notify st in
            Queue.push alert t.out;
            t.tls <- Tls_closed
        | No_tls | Tls_closed -> ()));
    wake_writer t;
    t.on_change ())

(* The response was read to its end. A body still open is not sent on:
   over HTTP/2, the stream is reset; over HTTP/1.1, the connection closes,
   since the server would take what follows for the next request. *)
let finish r =
  continue_ r `Final;
  if not r.ended then (
    r.ended <- true;
    let open_body = not r.body_closed in
    if open_body then (
      r.body_closed <- true;
      call_flushes r);
    (match r.writer with
    | W2 w -> (
        (* The request's body may still be in h2, closed by the caller
           but held back by the server's window: the stream is still open
           for the server, and counts against its limit, until a reset.
           h2 does nothing for a stream closed already, which it knows
           once it has returned: the response may end in the middle of
           its reading. *)
        match r.conn.proto with
        | P2 h ->
            after_codec r.conn (fun () ->
                H2.Client_connection.cancel_request h.h2
                  ~error_code:H2.Error_code.NoError w)
        | _ -> ())
    | W1 _ | W_pass | No_writer ->
        if open_body then (
          remove r;
          shutdown r.conn));
    release r)

(* The requests still open when the reading ends, over HTTP/2: h2 does not
   fail them, and a response the server ended is still read from h2's
   buffer. httpun reports its own, a response cut short, or none, but not a
   request that waits behind another one. *)
let end_reading t =
  if not t.reading_ended then (
    t.reading_ended <- true;
    List.iter
      (fun r ->
        if
          t.codec <> None
          &&
          if r.id > 0 then not (r.server_ended && not r.cut)
          else not r.responded
        then
          server_error r
            (match t.write_failure with
            | Some m when not r.responded -> `Lost m
            | _ ->
                if r.responded then `Failed "the connection closed"
                else `Closed_before_response))
      (in_order t);
    t.on_change ())

(* The codecs *)

let h1_codec h1 =
  {
    next_read_operation =
      (fun () ->
        match H.Client_connection.next_read_operation h1 with
        | `Read -> `Read
        | `Yield -> `Yield
        | `Close -> `Close);
    read = (fun bs ~off ~len -> H.Client_connection.read h1 bs ~off ~len);
    read_eof =
      (fun bs ~off ~len -> H.Client_connection.read_eof h1 bs ~off ~len);
    yield_reader = H.Client_connection.yield_reader h1;
    next_write_operation =
      (fun () ->
        match H.Client_connection.next_write_operation h1 with
        | `Write iovecs -> `Write_iovecs iovecs
        | `Yield -> `Yield
        | `Close _ -> `Close);
    report_write_result = H.Client_connection.report_write_result h1;
    yield_writer = H.Client_connection.yield_writer h1;
    codec_shutdown = (fun () -> H.Client_connection.shutdown h1);
  }

let h2_codec h2 =
  {
    next_read_operation =
      (fun () ->
        match H2.Client_connection.next_read_operation h2 with
        | `Read -> `Read
        | `Close -> `Close);
    read = (fun bs ~off ~len -> H2.Client_connection.read h2 bs ~off ~len);
    read_eof =
      (fun bs ~off ~len -> H2.Client_connection.read_eof h2 bs ~off ~len);
    yield_reader = H2.Client_connection.yield_reader h2;
    next_write_operation =
      (fun () ->
        match H2.Client_connection.next_write_operation h2 with
        | `Write iovecs -> `Write_iovecs iovecs
        | `Yield -> `Yield
        | `Close _ -> `Close);
    report_write_result = H2.Client_connection.report_write_result h2;
    yield_writer = H2.Client_connection.yield_writer h2;
    codec_shutdown = (fun () -> H2.Client_connection.shutdown h2);
  }

let h2_error_code : H2.Error_code.t -> int32 = function
  | NoError -> 0x0l
  | ProtocolError -> 0x1l
  | InternalError -> 0x2l
  | FlowControlError -> 0x3l
  | SettingsTimeout -> 0x4l
  | StreamClosed -> 0x5l
  | FrameSizeError -> 0x6l
  | RefusedStream -> 0x7l
  | Cancel -> 0x8l
  | CompressionError -> 0x9l
  | ConnectError -> 0xal
  | EnhanceYourCalm -> 0xbl
  | InadequateSecurity -> 0xcl
  | HTTP_1_1_Required -> 0xdl
  | UnknownError_code code -> code

(* A code takes 32 bits, more than an [int] has on a 32-bit machine. *)
let unsigned code = Option.value (Int32.unsigned_to_int code) ~default:max_int

let h2_error_to_string (e : H2.Client_connection.error) =
  match e with
  | `Malformed_response m -> "malformed response: " ^ m
  | `Invalid_response_body_length _ -> "invalid response body length"
  | `Protocol_error (code, "") -> H2.Error_code.to_string code
  | `Protocol_error (code, m) ->
      Printf.sprintf "%s: %s" (H2.Error_code.to_string code) m
  | `Exn e -> Printexc.to_string e

let start_codec t protocol =
  match t.proto with
  | P1 _ | P2 _ -> ()
  | Pending -> (
      match protocol with
      | `Http1 ->
          let h1 = H.Client_connection.create () in
          t.proto <- P1 h1;
          t.codec <- Some (h1_codec h1)
      | `Http2 ->
          let config =
            {
              H2.Config.default with
              initial_window_size = Int32.of_int t.stream_window;
              initial_connection_window_size = Some connection_window;
            }
          in
          (* A connection's error. After the server's GOAWAY, h2 fails each
             stream itself, saying which ones the server did not process;
             after an error in the server's bytes, it does not. *)
          let h2 =
            H2.Client_connection.create ~config
              ~error_handler:(fun e ->
                match t.proto with
                | P2 h when h.goaway_received ->
                    if t.failure = None then
                      t.failure <- Some (h2_error_to_string e);
                    t.on_change ()
                | _ ->
                    (* An error in the server's bytes: nothing else ends
                       the requests. *)
                    fail t (h2_error_to_string e))
              ()
          in
          t.proto <-
            P2
              {
                h2;
                tap = H2_tap.create ~max_block:max_head ();
                settings = false;
                max_concurrent = None;
                next_stream = 1l;
                streams_exhausted = false;
                goaway_received = false;
                to_ack = 0;
              };
          t.codec <- Some (h2_codec h2))

let not_http2 chosen =
  "the server does not speak HTTP/2: ALPN "
  ^ match chosen with Some p -> "chose " ^ p | None -> "chose nothing"

let choose t protocol =
  start_codec t protocol;
  wake_writer t;
  t.on_change ()

let create
    ?(sensitive = fun n -> n = "authorization" || n = "proxy-authorization")
    ?tls ?https ?(http1 = true) ?(protocol = `Http1)
    ?(stream_window = default_stream_window) ?(tls_tracing = false) () =
  let out = Queue.create () in
  let tls_state =
    match tls with
    | None -> No_tls
    | Some config ->
        if not tls_tracing then silence_tls ();
        let st, hello = Tls.Engine.client config in
        Queue.push hello out;
        Handshaking st
  in
  let t =
    {
      tls_tracing;
      sensitive;
      stream_window;
      https = Option.value https ~default:(tls <> None);
      http1;
      proto = Pending;
      codec = None;
      tls = tls_state;
      out;
      raw = Bigstringaf.create 0x4000;
      plain = Bigstringaf.create 0x10000;
      plain_off = 0;
      plain_len = 0;
      direct_read = false;
      pins = 0;
      prev_plain = None;
      spare = None;
      handed = false;
      response_head = false;
      writing = None;
      taken = 0;
      codec_read = 0;
      in_codec = false;
      after_codec = [];
      head = None;
      interim = 0;
      eof = false;
      cut_at_eof = false;
      reading_ended = false;
      failure = None;
      handshake_refused = false;
      heard = false;
      write_failure = None;
      active = Hashtbl.create 16;
      writer_waiter = None;
      codec_writer_waiting = false;
      on_change = ignore;
      on_goaway = (fun ~last:_ ~code:_ ~debug:_ -> ());
      shut = false;
      unsent_failed = false;
      pass = None;
      proxy_tls = None;
    }
  in
  (match (tls, protocol) with
  | None, ((`Http1 | `Http2) as p) -> start_codec t p
  | _ -> ());
  t

(* Reading *)

(* The bytes waiting move to the start of [plain], to make room for [room]
   bytes more after them. While a caller holds a slice of [plain], they go
   to a new buffer instead, and the old one is left to the caller. *)
let read_size = 0x8000
let default_buf_size = 0x10000

let take_spare t need =
  match t.spare with
  | Some b when Bigstringaf.length b >= need ->
      t.spare <- None;
      b
  | _ -> Bigstringaf.create need

let compact ?(room = 0) t =
  if t.pins > 0 then (
    let fresh = take_spare t (max default_buf_size (t.plain_len + room)) in
    Bigstringaf.blit t.plain ~src_off:t.plain_off fresh ~dst_off:0
      ~len:t.plain_len;
    t.prev_plain <- Some (t.plain, t.pins);
    t.plain <- fresh;
    t.plain_off <- 0;
    t.pins <- 0)
  else if
    t.plain_len = 0 && room <= default_buf_size
    && Bigstringaf.length t.plain > default_buf_size
  then (
    t.plain <- take_spare t default_buf_size;
    t.plain_off <- 0)
  else if t.plain_off > 0 then (
    Bigstringaf.blit t.plain ~src_off:t.plain_off t.plain ~dst_off:0
      ~len:t.plain_len;
    t.plain_off <- 0)

let make_plain_room t n =
  if t.pins = 0 && t.plain_len = 0 then (
    if n <= default_buf_size && Bigstringaf.length t.plain > default_buf_size
    then t.plain <- take_spare t default_buf_size;
    t.plain_off <- 0);
  if t.plain_off + t.plain_len + n > Bigstringaf.length t.plain then (
    compact ~room:n t;
    if t.plain_off + t.plain_len + n > Bigstringaf.length t.plain then (
      let bigger =
        Bigstringaf.create
          (max (2 * Bigstringaf.length t.plain) (t.plain_len + n))
      in
      Bigstringaf.blit t.plain ~src_off:t.plain_off bigger ~dst_off:0
        ~len:t.plain_len;
      t.plain <- bigger;
      t.plain_off <- 0))

(* Plain bytes from the server: decrypted by ocaml-tls, or the first [n]
   bytes of the reading buffer, as the socket gave them (no TLS, or the
   runner's). *)
type input = Str of string | Big of Bigstringaf.t * int

let input_length = function Str s -> String.length s | Big (_, n) -> n

let append_plain t data =
  let n = input_length data in
  if n > 0 then (
    (* With a slice of [plain] held, the bytes go after those waiting if
       they fit. *)
    if t.pins = 0 || t.plain_off + t.plain_len + n > Bigstringaf.length t.plain
    then compact ~room:n t;
    if t.plain_off + t.plain_len + n > Bigstringaf.length t.plain then (
      let bigger =
        Bigstringaf.create
          (max (2 * Bigstringaf.length t.plain) (t.plain_len + n))
      in
      Bigstringaf.blit t.plain ~src_off:t.plain_off bigger ~dst_off:0
        ~len:t.plain_len;
      t.plain <- bigger;
      t.plain_off <- 0);
    let dst_off = t.plain_off + t.plain_len in
    (match data with
    | Str s -> Bigstringaf.blit_from_string s ~src_off:0 t.plain ~dst_off ~len:n
    | Big (b, _) -> Bigstringaf.blit b ~src_off:0 t.plain ~dst_off ~len:n);
    t.plain_len <- t.plain_len + n)

(* Gives the codec what it takes of [plain]. *)
(* The response is not one to read: its requests fail, and the connection
   reads no more. *)
let fail_malformed t m =
  if t.failure = None then t.failure <- Some ("malformed response: " ^ m);
  t.head <- None;
  List.iter
    (fun r -> if not (whole_h2 r) then server_error r (`Malformed_response m))
    (in_order t);
  Option.iter (fun c -> c.codec_shutdown ()) t.codec;
  end_reading t;
  wake_writer t;
  t.on_change ()

(* h2 or httpun raising on what the server sent: h2's HPACK decoder did on
   an integer too long, and httpun does on a response that no request waits
   for. The connection reads no more, and leaves the pool. Its requests fail,
   but those whose response has come whole: its body is still read from the
   codec's buffer. *)
let codec_raised t e =
  t.plain_len <- 0;
  let m =
    Printf.sprintf "%s raised %s"
      (match t.proto with P2 _ -> "h2" | _ -> "httpun")
      (Printexc.to_string e)
  in
  if t.failure = None then t.failure <- Some ("malformed response: " ^ m);
  t.head <- None;
  let whole r =
    match r.reader with
    | Some (R1 reader) -> H.Body.Reader.is_closed reader
    | Some (R2 _) -> whole_h2 r
    | Some R_pass | None -> false
  in
  List.iter
    (fun r -> if not (whole r) then server_error r (`Malformed_response m))
    (in_order t);
  Option.iter (fun c -> c.codec_shutdown ()) t.codec;
  end_reading t;
  wake_writer t;
  t.on_change ()

(* After a switch of protocols: the read that got bytes is told. *)
let fire_pass t =
  match t.pass with
  | Some ({ ready = Some k; _ } as p) ->
      p.ready <- None;
      k ()
  | _ -> ()

(* A call of the codec's reading, then what waits for it to return. *)
let in_codec t f =
  t.in_codec <- true;
  let result = match f () with v -> Ok v | exception e -> Error e in
  t.in_codec <- false;
  let waiting = List.rev t.after_codec in
  t.after_codec <- [];
  List.iter (fun f -> f ()) waiting;
  match result with Ok v -> v | Error e -> raise e

(* The codec takes what it can of the first [len] bytes of [plain]. *)
let codec_take t c len =
  match in_codec t (fun () -> c.read t.plain ~off:t.plain_off ~len) with
  | used ->
      t.plain_off <- t.plain_off + used;
      t.plain_len <- t.plain_len - used;
      t.codec_read <- t.codec_read + used;
      fire_pass t;
      used
  | exception (Out_of_memory as e) -> raise e
  | exception e ->
      codec_raised t e;
      0

let rec pump t =
  match t.codec with
  | None -> ()
  | Some _ when t.head <> None -> ()
  | Some c -> (
      if t.plain_len > 0 then
        match c.next_read_operation () with
        | `Read -> if codec_take t c t.plain_len > 0 then pump t
        | `Yield | `Close -> ())

let max_to_ack = 10_000

(* What h2 does not report, after h2 has read the frames: a response is
   delivered before a reset that follows it is looked at. *)
let tap_events t h events =
  List.iter
    (function
      | H2_tap.Settings ->
          h.to_ack <- h.to_ack + 1;
          if not h.settings then (
            h.settings <- true;
            t.on_change ())
      | H2_tap.Ping -> h.to_ack <- h.to_ack + 1
      | H2_tap.Max_concurrent_streams n ->
          h.max_concurrent <- Some n;
          t.on_change ()
      | H2_tap.Goaway _ -> t.on_change ()
      | H2_tap.Rst_stream { stream; code = 0l } -> (
          (* NO_ERROR: the server needs no more of the request, after a
             complete response; before it, the response is cut short. *)
          match Hashtbl.find_opt t.active stream with
          | Some r when r.cut -> server_error r (`Reset 0)
          | Some r ->
              if not r.body_closed then (
                r.body_closed <- true;
                call_flushes r);
              release r
          | None -> ())
      | H2_tap.Rst_stream _ | H2_tap.End_stream _ | H2_tap.Control_frame
      | H2_tap.Ping_ack | H2_tap.Header_block_too_large ->
          ())
    events;
  (* A server that sends PINGs or SETTINGS and does not read what the
     client writes makes h2's queue of acknowledgements grow for as long as
     the connection lives: it stops at Go's limit (maxQueuedControlFrames). *)
  if h.to_ack > max_to_ack then (
    fail t
      (Printf.sprintf
         "the server sent %d PING or SETTINGS frames without reading their \
          acknowledgements"
         h.to_ack);
    Option.iter (fun c -> c.codec_shutdown ()) t.codec;
    wake_writer t)

(* What the frames say before h2 reads them: whether a reset comes before the
   end of the response, and its code; and a GOAWAY, told before what follows
   from it. *)
let scan t events =
  List.iter
    (function
      | H2_tap.End_stream stream -> (
          match Hashtbl.find_opt t.active stream with
          | Some r -> r.server_ended <- true
          | None -> ())
      | H2_tap.Rst_stream { stream; code } -> (
          match Hashtbl.find_opt t.active stream with
          | Some r when not r.server_ended ->
              if code = 0l then r.cut <- true else r.reset <- Some code
          | _ -> ())
      | H2_tap.Goaway { last; code; debug } ->
          t.on_goaway ~last ~code:(unsigned code) ~debug
      | _ -> ())
    events

let headers_size l =
  List.fold_left (fun n (k, v) -> n + String.length k + String.length v + 4) 0 l

(* Trailers are checked as headers are, the size of their block too. h2
   refuses pseudo-headers, upper-case names, and bytes that a field may not
   hold, itself; httpun reads the fields of a trailer section as those of a
   head, within 64 KiB. *)
let bad_trailers trailers =
  if headers_size trailers > max_head then
    Some (Printf.sprintf "trailers larger than %d KiB" (max_head / 1024))
  else
    match
      List.find_opt (fun (n, _) -> String.length n > 0 && n.[0] = ':') trailers
    with
    | Some (n, _) -> Some ("a pseudo-header in the trailers: " ^ n)
    | None ->
        Option.map
          (fun m -> "in the trailers, " ^ m)
          (Syntax.bad_header trailers)

(* The end of the head in [plain], looking from [from] bytes in: an empty
   line. httpun ends lines at CRLF only, and so does this. *)
let head_end t from =
  let b = t.plain and o = t.plain_off and n = t.plain_len in
  let rec go i =
    if i + 3 >= n then None
    else if
      Bigstringaf.get b (o + i) = '\r'
      && Bigstringaf.get b (o + i + 1) = '\n'
      && Bigstringaf.get b (o + i + 2) = '\r'
      && Bigstringaf.get b (o + i + 3) = '\n'
    then Some (i + 4)
    else go (i + 1)
  in
  go from

(* An interim response's head: a status from 100 to 199, but 101, which
   hands the connection over. The status has three digits (RFC 9112 §4):
   "HTTP/1.1 1000" is left to httpun, which fails it. *)
let is_interim s =
  String.length s >= 13
  && String.sub s 0 7 = "HTTP/1."
  && s.[7] >= '0'
  && s.[7] <= '9'
  && s.[8] = ' '
  && s.[9] = '1'
  && (s.[12] = ' ' || s.[12] = '\r')
  &&
  match (s.[10], s.[11]) with
  | ('0' .. '9' as a), ('0' .. '9' as b) -> not (a = '0' && b = '1')
  | _ -> false

(* HTTP/1.1: a response's head stays in [plain], away from httpun, until it
   is whole ([t.head] is the number of bytes looked at). Interim responses
   are dropped (httpun would take them for the response); a head too large,
   or too many interim ones, fail, and the bytes waiting are dropped. *)
let rec head_bytes t scanned =
  let failed m =
    t.plain_len <- 0;
    fail_malformed t m
  in
  match head_end t (max 0 (scanned - 3)) with
  | None ->
      if t.plain_len > max_head then
        failed (Printf.sprintf "a head larger than %d KiB" (max_head / 1024))
      else t.head <- Some t.plain_len
  | Some i when i > max_head ->
      failed (Printf.sprintf "a head larger than %d KiB" (max_head / 1024))
  | Some i ->
      let start =
        Bigstringaf.substring t.plain ~off:t.plain_off ~len:(min i 13)
      in
      if is_interim start then (
        (if String.sub start 9 3 = "100" then
           match in_order t with r :: _ -> continue_ r `Continue | [] -> ());
        t.interim <- t.interim + 1;
        if t.interim > max_interim then
          failed
            (Printf.sprintf "more than %d interim responses (1xx)" max_interim)
        else (
          t.plain_off <- t.plain_off + i;
          t.plain_len <- t.plain_len - i;
          head_bytes t 0))
      else (
        t.head <- None;
        (* A request that asks to switch protocols: httpun takes the head
           only, since what follows a 101 is the new protocol's. *)
        (match (in_order t, t.codec) with
        | r :: _, Some c when r.upgrade ->
            ignore (codec_take t c i);
            Option.iter (fun p -> p.live <- true) t.pass
        | _ -> ());
        pump t)

let feed t data =
  match t.proto with
  | P2 h ->
      if t.failure = None then
        let events =
          match data with
          | Str s -> H2_tap.feed h.tap s
          | Big (b, n) -> H2_tap.feed_bigstring h.tap b ~len:n
        in
        if List.mem H2_tap.Header_block_too_large events then
          fail_malformed t
            (Printf.sprintf "headers larger than %d KiB" (max_head / 1024))
        else (
          if
            List.exists (function H2_tap.Goaway _ -> true | _ -> false) events
          then h.goaway_received <- true;
          append_plain t data;
          scan t events;
          pump t;
          tap_events t h events)
  | P1 _ -> (
      match t.head with
      | Some scanned ->
          if t.failure = None then (
            append_plain t data;
            head_bytes t scanned)
      | None ->
          append_plain t data;
          pump t)
  | Pending ->
      if t.failure = None then (
        append_plain t data;
        pump t)

let feed_plain t ~off ~len =
  match t.proto with
  | P2 h ->
      if t.failure = None then
        let events = H2_tap.feed_bigstring ~off h.tap t.plain ~len in
        if List.mem H2_tap.Header_block_too_large events then
          fail_malformed t
            (Printf.sprintf "headers larger than %d KiB" (max_head / 1024))
        else (
          if
            List.exists (function H2_tap.Goaway _ -> true | _ -> false) events
          then h.goaway_received <- true;
          scan t events;
          pump t;
          tap_events t h events)
  | P1 _ -> (
      match t.head with
      | Some scanned -> if t.failure = None then head_bytes t scanned
      | None -> pump t)
  | Pending -> if t.failure = None then pump t

let read_eof t =
  t.direct_read <- false;
  if not t.eof then (
    t.eof <- true;
    (* A head cut short: httpun takes its bytes, then says so. It may take
       none of a status line, as "HTTP/1.1 20". *)
    t.cut_at_eof <- t.head <> None && t.plain_len > 0;
    if t.head <> None then (
      t.head <- None;
      pump t);
    compact t;
    (match t.codec with
    | Some c -> (
        match
          in_codec t (fun () ->
              c.read_eof t.plain ~off:t.plain_off ~len:t.plain_len)
        with
        | used -> t.codec_read <- t.codec_read + used
        | exception (Out_of_memory as e) -> raise e
        | exception e -> codec_raised t e)
    | None -> ());
    t.plain_len <- 0;
    fire_pass t;
    end_reading t;
    wake_writer t)

(* Whether no byte of the response has come. *)
let unanswered r =
  let t = r.conn in
  (not r.responded)
  &&
  match t.proto with
  | P2 _ -> true
  | P1 _ | Pending ->
      t.interim = 0 && t.codec_read = r.start_read && t.plain_len = 0

(* A request without an answer is lost with the socket: the server may have
   closed the connection, idle, just before. *)
let read_failed t msg =
  let msg = "read: " ^ msg in
  if t.failure = None && not t.handshake_refused then (
    t.failure <- Some msg;
    List.iter
      (fun r -> if unanswered r then request_error r (`Lost msg))
      (in_order t));
  fail t msg;
  read_eof t

(* The socket's end, without TLS's closing message: it may come from anyone
   on the path, and not from the server. Only a body that lasts until the
   connection's end needs to tell the two apart: the others have an end of
   their own, and many servers close idle connections so. *)
let read_cut t =
  if List.exists (fun r -> r.until_close && not r.ended) (in_order t) then
    read_failed t
      "the connection closed without TLS's closing message, so the body may be \
       cut short"
  else read_eof t

(* Whether TLS, by ocaml-tls, still expects something from the server, or
   from the proxy: its closing message, at least. *)
let tls_open t =
  (match t.tls with
    | Established _ -> true
    | No_tls | Handshaking _ | Tls_closed -> false)
  || match t.proxy_tls with Some { state = Some _; _ } -> true | _ -> false

let handed_over t =
  let handed = t.handed in
  t.handed <- false;
  handed

let has_pinned t = t.pins > 0 || t.prev_plain <> None

let response_head_handed t =
  let h = t.response_head in
  t.response_head <- false;
  h

let close_tls t =
  match t.tls with
  | Established st | Handshaking st ->
      let _, alert = engine t Tls.Engine.send_close_notify st in
      Queue.push alert t.out;
      t.tls <- Tls_closed
  | No_tls | Tls_closed -> ()

let read_from_socket t =
  if t.tls = No_tls && t.proxy_tls = None then (
    make_plain_room t read_size;
    t.direct_read <- true;
    `Read (t.plain, t.plain_off + t.plain_len, read_size))
  else (
    t.direct_read <- false;
    `Read (t.raw, 0, Bigstringaf.length t.raw))

let rec next_read t =
  if t.reading_ended then `Close
  else if
    t.eof
    || t.codec = None
       && (t.failure <> None || t.shut || t.tls = Tls_closed
          ||
          match t.proxy_tls with
          | Some { state = None; _ } -> true
          | _ -> false)
  then (
    end_reading t;
    `Close)
  else
    match t.codec with
    | None -> read_from_socket t
    | Some c -> (
        match c.next_read_operation () with
        | `Close ->
            end_reading t;
            `Close
        | `Yield -> `Yield
        | `Read ->
            if t.plain_len > 0 then (
              let before = t.plain_len in
              pump t;
              if t.plain_len < before then next_read t else read_from_socket t)
            else read_from_socket t)

(* Whether a request waits for the server: for its response, for more of the
   response's body, or for room to send its own. A request whose caller has
   not asked for what comes next does not: the server may have sent all it
   can. *)
let awaiting t =
  Hashtbl.fold
    (fun _ r found ->
      found || (not r.responded) || r.pending_eof <> None || r.flushes <> [])
    t.active false

let on_readable t k =
  match t.codec with Some c -> c.yield_reader k | None -> k ()

(* With TLS 1.3, the client's side of the handshake ends with its Finished,
   which the server checks with the client's certificate, if it asked for
   one: a server that refuses the certificate, or wants one and got none,
   sends its alert after the client saw the handshake end, and may have
   been sent a request. It processed none: it takes no data before the
   client's Finished. So an alert about the handshake, before any data
   from the server, fails the requests as the handshake would have. The
   alerts are those of RFC 8446 §6.2 about certificates and the
   handshake. *)
let handshake_alert a = List.mem a [ 40; 42; 43; 44; 45; 46; 48; 49; 51; 116 ]

let refuses_handshake = function
  | `Alert a -> handshake_alert (Tls.Packet.alert_type_to_int a)
  | _ -> false

(* ocaml-tls names some alerts "unknown" with their number: among them
   those of a server that refuses a client's certificate. *)
let failure_to_string = function
  | `Alert (Tls.Packet.UNKNOWN n) as f -> (
      match n with
      | 43 -> "alert unsupported certificate"
      | 44 -> "alert certificate revoked"
      | 48 -> "alert unknown ca"
      | 49 -> "alert access denied"
      | 51 -> "alert decrypt error"
      | 116 -> "alert certificate required"
      | _ -> Tls.Engine.string_of_failure f)
  | f -> Tls.Engine.string_of_failure f

let tls_failure t failure alert =
  (match t.tls with
  | Established st when (not t.heard) && t.failure = None -> (
      match Tls.Engine.epoch st with
      | Ok { protocol_version = `TLS_1_3; _ } when refuses_handshake failure ->
          t.handshake_refused <- true
      | _ -> ())
  | _ -> ());
  Queue.push alert t.out;
  t.tls <- Tls_closed;
  fail t ("TLS: " ^ failure_to_string failure);
  Option.iter (fun c -> c.codec_shutdown ()) t.codec;
  wake_writer t

(* Bytes from the server, under the proxy's TLS if any. *)
let received t data =
  match t.tls with
  | No_tls ->
      t.heard <- true;
      feed t data
  | Tls_closed -> ()
  | Handshaking st | Established st -> (
      let bytes =
        match data with
        | Str s -> s
        | Big (b, n) -> Bigstringaf.substring b ~off:0 ~len:n
      in
      let was_handshaking =
        match t.tls with Handshaking _ -> true | _ -> false
      in
      match engine t Tls.Engine.handle_tls st bytes with
      | exception e ->
          (* ocaml-tls returns its failures, but what it calls may raise:
               x509 1.2.0 raises [Not_found] on a certificate with a CRL
               reason that RFC 5280 does not assign (mirleft/ocaml-x509#202).
               The connection fails, without an alert, as the state is
               lost. *)
          t.tls <- Tls_closed;
          fail t ("TLS: " ^ Printexc.to_string e);
          Option.iter (fun c -> c.codec_shutdown ()) t.codec;
          wake_writer t
      | Error (failure, `Response alert) -> tls_failure t failure alert
      | Ok (st, eof, `Response resp, `Data data) ->
          Option.iter (fun r -> Queue.push r t.out) resp;
          if Tls.Engine.handshake_in_progress st then t.tls <- Handshaking st
          else (
            t.tls <- Established st;
            if was_handshaking then (
              let chosen =
                match Tls.Engine.epoch st with
                | Ok { alpn_protocol; _ } -> alpn_protocol
                | Error () -> None
              in
              if chosen = Some "h2" then start_codec t `Http2
              else if t.http1 then start_codec t `Http1
              else (
                close_tls t;
                fail t (not_http2 chosen);
                end_reading t);
              t.on_change ()));
          if t.failure = None then
            Option.iter
              (fun d ->
                t.heard <- true;
                feed t (Str d))
              data;
          wake_writer t;
          if eof <> None then read_eof t)

let early t s = if s <> "" then received t (Str s)

let set_proxy_tls t st =
  t.proxy_tls <- Some { state = Some st; records = Queue.create () }

let proxy_tls_failed t p msg =
  p.state <- None;
  fail t ("TLS to the proxy: " ^ msg);
  Option.iter (fun c -> c.codec_shutdown ()) t.codec;
  wake_writer t

let read_done t n =
  if n <= 0 then if tls_open t then read_cut t else read_eof t
  else if t.direct_read then (
    t.direct_read <- false;
    t.heard <- true;
    let at = t.plain_off + t.plain_len in
    t.plain_len <- t.plain_len + n;
    feed_plain t ~off:at ~len:n)
  else
    match t.proxy_tls with
    | None -> received t (Big (t.raw, n))
    | Some { state = None; _ } -> ()
    | Some ({ state = Some st; _ } as p) -> (
        match
          engine t Tls.Engine.handle_tls st
            (Bigstringaf.substring t.raw ~off:0 ~len:n)
        with
        | exception e -> proxy_tls_failed t p (Printexc.to_string e)
        | Error (failure, `Response alert) ->
            Queue.push alert p.records;
            proxy_tls_failed t p (failure_to_string failure)
        | Ok (st, eof, `Response resp, `Data data) ->
            p.state <- Some st;
            Option.iter
              (fun r ->
                Queue.push r p.records;
                wake_writer t)
              resp;
            Option.iter (fun d -> received t (Str d)) data;
            if eof <> None then (
              p.state <- None;
              match t.tls with
              | Established _ -> read_cut t
              | No_tls | Handshaking _ | Tls_closed -> read_eof t))

let handshake_refused_by_runner t msg =
  if (not t.heard) && t.failure = None then (
    t.handshake_refused <- true;
    fail t msg;
    read_eof t)
  else read_failed t msg

(* Writing *)

let take_out t codec_bytes =
  let strings = List.of_seq (Queue.to_seq t.out) in
  Queue.clear t.out;
  t.writing <- Some codec_bytes;
  t.taken <- t.taken + codec_bytes;
  `Write strings

let wait_codec t c =
  if not t.codec_writer_waiting then (
    t.codec_writer_waiting <- true;
    c.yield_writer (fun () ->
        t.codec_writer_waiting <- false;
        wake_writer t))

let strings_of_iovecs iovecs =
  List.map
    (fun { H.IOVec.buffer; off; len } -> Bigstringaf.substring buffer ~off ~len)
    iovecs

let next_write_inner t =
  if not (Queue.is_empty t.out) then take_out t 0
  else
    match (t.tls, t.codec) with
    | Handshaking _, _ ->
        if t.failure = None && t.write_failure = None then `Yield else `Close
    | Tls_closed, _ -> `Close
    | (No_tls | Established _), None ->
        if t.shut || t.failure <> None || t.write_failure <> None then `Close
        else `Yield
    | (No_tls | Established _), Some _ when t.unsent_failed ->
        if t.write_failure = None then close_tls t;
        if Queue.is_empty t.out then `Close else take_out t 0
    | (No_tls | Established _), Some c -> (
        match c.next_write_operation () with
        | `Write_iovecs iovecs -> (
            let n =
              List.fold_left (fun acc { H.IOVec.len; _ } -> acc + len) 0 iovecs
            in
            match t.tls with
            | Established st -> (
                match
                  engine t Tls.Engine.send_application_data st
                    (strings_of_iovecs iovecs)
                with
                | Some (st, record) ->
                    t.tls <- Established st;
                    Queue.push record t.out;
                    take_out t n
                | None ->
                    fail t "TLS: cannot send";
                    `Close)
            | _ ->
                t.writing <- Some n;
                t.taken <- t.taken + n;
                `Write_iovecs iovecs)
        | `Write data -> (
            let n = List.fold_left (fun n s -> n + String.length s) 0 data in
            match t.tls with
            | Established st -> (
                match engine t Tls.Engine.send_application_data st data with
                | Some (st, record) ->
                    t.tls <- Established st;
                    Queue.push record t.out;
                    take_out t n
                | None ->
                    fail t "TLS: cannot send";
                    `Close)
            | _ ->
                List.iter (fun s -> Queue.push s t.out) data;
                take_out t n)
        | `Yield ->
            wait_codec t c;
            `Yield
        | `Close ->
            if t.write_failure = None then close_tls t;
            if Queue.is_empty t.out then `Close else take_out t 0)

(* Under the proxy's TLS: what the connection writes, encrypted, after the
   records waiting; and its close_notify once the connection's writing is
   over. *)
let next_write_iovecs t =
  match t.proxy_tls with
  | None -> next_write_inner t
  | Some p when not (Queue.is_empty p.records) ->
      let records = List.of_seq (Queue.to_seq p.records) in
      Queue.clear p.records;
      `Write records
  | Some { state = None; _ } -> `Close
  | Some ({ state = Some st; _ } as p) -> (
      let op =
        match next_write_inner t with
        | `Write_iovecs iovecs -> `Write (strings_of_iovecs iovecs)
        | (`Write _ | `Yield | `Close) as w -> w
      in
      match op with
      | `Write strings when List.exists (fun s -> s <> "") strings -> (
          match engine t Tls.Engine.send_application_data st strings with
          | Some (st, record) ->
              p.state <- Some st;
              `Write [ record ]
          | None ->
              (match t.writing with
              | Some n ->
                  t.taken <- t.taken - n;
                  t.writing <- None
              | None -> ());
              proxy_tls_failed t p "cannot send";
              `Close)
      | (`Write _ | `Yield) as w -> w
      | `Close ->
          if t.write_failure <> None then (
            p.state <- None;
            `Close)
          else
            let _, alert = engine t Tls.Engine.send_close_notify st in
            p.state <- None;
            `Write [ alert ])

let next_write t =
  match next_write_iovecs t with
  | `Write_iovecs iovecs -> `Write (strings_of_iovecs iovecs)
  | (`Write _ | `Yield | `Close) as w -> w

let write_done t =
  match t.writing with
  | None -> ()
  | Some n -> (
      t.writing <- None;
      (match t.proto with P2 h when n > 0 -> h.to_ack <- 0 | _ -> ());
      if n > 0 then
        match t.codec with
        | Some c -> c.report_write_result (`Ok n)
        | None -> ())

let write_failed t msg =
  t.writing <- None;
  if t.write_failure = None then t.write_failure <- Some ("write: " ^ msg);
  Option.iter (fun c -> c.report_write_result `Closed) t.codec;
  List.iter call_flushes (in_order t);
  wake_writer t;
  t.on_change ()

(* Requests *)

let h2_forbidden =
  [
    "connection";
    "keep-alive";
    "proxy-connection";
    "transfer-encoding";
    "upgrade";
    "host";
  ]

(* HTTP/2's headers: [:authority] for [Host], names in lowercase, without
   those of HTTP/1.1's connections. Credentials are never indexed by
   HPACK. *)
let h2_headers ~sensitive headers ~length =
  let authority =
    List.find_map
      (fun (n, v) -> if String.lowercase_ascii n = "host" then Some v else None)
      headers
  in
  let nominated =
    List.concat_map
      (fun (n, v) ->
        if String.lowercase_ascii n = "connection" then
          List.filter_map
            (fun s ->
              let s = String.lowercase_ascii (String.trim s) in
              if s = "" then None else Some s)
            (String.split_on_char ',' v)
        else [])
      headers
  in
  let headers =
    List.filter_map
      (fun (n, v) ->
        let n = String.lowercase_ascii n in
        if List.mem n h2_forbidden || List.mem n nominated then None
        else if n = "te" && String.lowercase_ascii v <> "trailers" then None
        else Some (n, v))
      headers
  in
  let headers =
    match length with
    | `Fixed n -> headers @ [ ("content-length", Int64.to_string n) ]
    | `Chunked | `None -> headers
  in
  List.fold_left
    (fun h (n, v) -> H2.Headers.add h ~sensitive:(sensitive n) n v)
    (match authority with
    | Some a -> H2.Headers.add H2.Headers.empty ":authority" a
    | None -> H2.Headers.empty)
    headers

(* httpun's parse errors, in words: a line it reads ends at a CR, LF or
   NUL, then must end with CRLF. *)
let parse_error = function
  | "header>eol: string" -> "a CR, LF or NUL inside a header line"
  | "trailers>header>eol: string" -> "a CR, LF or NUL inside a trailer line"
  | "eol: string" ->
      "a line that does not end with CRLF, or a control character in the \
       status line"
  | m -> m

(* After [101 Switching Protocols]. Reading: [plain]'s bytes go to the
   read waiting, copied, since [plain] is reused; none waiting, they stay.
   Writing: what [write] was given, in order. *)
let wake = function Some k -> k () | None -> ()

let pass_flushed p =
  let ready, waiting = List.partition (fun (n, _) -> n <= p.done_) p.marks in
  p.marks <- waiting;
  List.iter (fun (_, k) -> k ()) (List.rev ready)

let pass_codec p =
  let deliver bs ~off ~len =
    match p.on_read with
    | Some (on_read, _) when len > 0 ->
        p.on_read <- None;
        let chunk = Bigstringaf.copy bs ~off ~len in
        p.ready <- Some (fun () -> on_read chunk ~off:0 ~len);
        len
    | _ -> 0
  in
  {
    next_read_operation =
      (fun () ->
        if p.closed || p.input_ended then `Close
        else if p.on_read <> None && p.live then `Read
        else `Yield);
    read = deliver;
    read_eof =
      (fun bs ~off ~len ->
        let used = deliver bs ~off ~len in
        p.held <- Bigstringaf.substring bs ~off:(off + used) ~len:(len - used);
        p.input_ended <- true;
        (match p.on_read with
        | Some (_, on_eof) ->
            p.on_read <- None;
            p.ready <- Some on_eof
        | None -> ());
        len);
    yield_reader = (fun k -> p.reader_waiting <- Some k);
    next_write_operation =
      (fun () ->
        if not (Queue.is_empty p.queue) then (
          let data = List.of_seq (Queue.to_seq p.queue) in
          Queue.clear p.queue;
          `Write data)
        else if p.closed || p.write_failed then `Close
        else `Yield);
    report_write_result =
      (function
      | `Ok n ->
          let theirs = min n p.skip in
          p.skip <- p.skip - theirs;
          p.done_ <- p.done_ + n - theirs;
          pass_flushed p
      | `Closed ->
          p.write_failed <- true;
          Queue.clear p.queue;
          p.done_ <- p.queued;
          pass_flushed p);
    yield_writer = (fun k -> p.writer_waiting <- Some k);
    codec_shutdown =
      (fun () ->
        p.closed <- true;
        let r = p.reader_waiting and w = p.writer_waiting in
        p.reader_waiting <- None;
        p.writer_waiting <- None;
        wake r;
        wake w);
  }

(* The server switched protocols, as the request asked: httpun, which read
   the 101's head and no more, is left. *)
let switch t r =
  let p =
    {
      on_read = None;
      reader_waiting = None;
      held = "";
      ready = None;
      input_ended = false;
      live = false;
      queue = Queue.create ();
      queued = 0;
      done_ = 0;
      skip = Option.value t.writing ~default:0;
      marks = [];
      writer_waiting = None;
      write_failed = false;
      closed = false;
    }
  in
  t.pass <- Some p;
  t.codec <- Some (pass_codec p);
  t.codec_writer_waiting <- false;
  r.responded <- true;
  r.reader <- Some R_pass;
  r.writer <- W_pass;
  r.body_closed <- false;
  call_flushes r;
  wake_writer t

let write_failure t = t.write_failure

let request ?(upgrade = false) ?body t ~meth ~target ~headers ~length
    ~on_response ~on_error =
  if not (can_take t) then
    invalid_arg "Httpc.Connection.request: the connection cannot take it";
  if upgrade && protocol t <> Some `Http1 then
    invalid_arg "Httpc.Connection.request: an upgrade needs HTTP/1.1";
  let id =
    match t.proto with
    | P2 h ->
        let id = h.next_stream in
        if Int32.compare id (Int32.sub Int32.max_int 1l) >= 0 then
          h.streams_exhausted <- true
        else h.next_stream <- Int32.add id 2l;
        Int32.to_int id
    | Pending | P1 _ -> 0
  in
  let r =
    {
      conn = t;
      id;
      start_taken = t.taken;
      start_read = t.codec_read;
      writer = No_writer;
      reader = None;
      responded = false;
      ended = false;
      body_closed = false;
      refused = false;
      server_ended = false;
      cut = false;
      flushes = [];
      reset = None;
      failed = None;
      held = None;
      pending_eof = None;
      on_continue = None;
      meth;
      until_close = false;
      expected = None;
      received = 0L;
      pin = None;
      trailers = [];
      upgrade;
      on_response;
      on_error;
    }
  in
  Hashtbl.replace t.active r.id r;
  (match t.proto with
  | Pending -> assert false
  | P1 h1 -> (
      let headers =
        match length with
        | `Fixed n -> headers @ [ ("Content-Length", Int64.to_string n) ]
        | `Chunked -> headers @ [ ("Transfer-Encoding", "chunked") ]
        | `None -> headers
      in
      let req =
        H.Request.create
          ~headers:(H.Headers.of_list headers)
          (H.Method.of_string meth) target
      in
      t.head <- Some 0;
      t.interim <- 0;
      let error_handler (e : H.Client_connection.error) =
        let reason =
          match e with
          | `Malformed_response "unexpected eof"
            when (not r.responded) && t.interim = 0
                 && t.codec_read = r.start_read
                 && not t.cut_at_eof -> (
              match t.write_failure with
              | Some m -> `Lost m
              | None -> `Closed_before_response)
          (* The connection ended: the response is not malformed. *)
          | `Malformed_response "unexpected eof" ->
              `Failed (Option.value t.failure ~default:"the connection closed")
          | `Malformed_response m -> `Malformed_response (parse_error m)
          | `Invalid_response_body_length resp ->
              `Malformed_response
                (Option.value ~default:"invalid body length"
                   (Syntax.bad_header (H.Headers.to_list resp.headers)))
          | `Exn e -> (
              match t.failure with
              | Some m -> `Failed m
              | None -> `Failed (Printexc.to_string e))
        in
        request_error r reason
      in
      let response_handler (resp : H.Response.t) body =
        continue_ r `Final;
        let headers = H.Headers.to_list resp.headers in
        if not r.ended then
          match Syntax.bad_header headers with
          | Some m ->
              (* The framing of what follows cannot be trusted. *)
              fail_malformed t m
          | None when H.Status.to_code resp.status = 101 && r.upgrade ->
              switch t r;
              r.on_response { status = 101; headers }
          | None when H.Status.to_code resp.status = 101 ->
              (* A server must not switch unasked (RFC 9110 §7.8). httpun
                 has handed the connection over: it carries no other
                 request. *)
              fail_malformed t "a 101 Switching Protocols, unasked"
          | None ->
              r.responded <- true;
              r.reader <- Some (R1 body);
              r.until_close <-
                (let request_method =
                   match H.Method.of_string r.meth with
                   | #H.Method.standard as m -> m
                   | `Other _ -> `GET
                 in
                 H.Response.body_length ~request_method resp = `Close_delimited);
              (if not (H.Body.Reader.is_closed body) then
                 let small_fixed =
                   r.meth = "HEAD"
                   ||
                   match H.Headers.get resp.headers "content-length" with
                   | Some v -> (
                       match Int64.of_string_opt (String.trim v) with
                       | Some n -> n <= 16384L
                       | None -> false)
                   | None -> false
                 in
                 if not small_fixed then t.response_head <- true);
              r.on_response { status = H.Status.to_code resp.status; headers }
      in
      match body with
      | Some s ->
          H.Client_connection.request_with_string h1 req s
            ~flush_headers_immediately:true ~error_handler ~response_handler;
          r.body_closed <- true
      | None ->
          r.writer <-
            W1
              (H.Client_connection.request h1 req
                 ~flush_headers_immediately:true ~error_handler
                 ~response_handler))
  | P2 h ->
      let req =
        H2.Request.create
          ~headers:(h2_headers ~sensitive:t.sensitive headers ~length)
          ~scheme:(if t.https then "https" else "http")
          (H2.Method.of_string meth) target
      in
      let error_handler (e : H2.Client_connection.error) =
        server_error r
          (match e with
          | `Protocol_error (H2.Error_code.RefusedStream, _) -> `Refused
          | `Malformed_response "unexpected eof"
            when (not r.responded) && t.failure = None -> (
              match t.write_failure with
              | Some m -> `Lost m
              | None -> `Closed_before_response)
          (* The connection ended: the response is not malformed. *)
          | `Malformed_response "unexpected eof" ->
              `Failed (Option.value t.failure ~default:"the connection closed")
          | `Malformed_response m -> `Malformed_response m
          | `Invalid_response_body_length _ ->
              `Malformed_response "invalid body length"
          | `Protocol_error (code, "") when r.reset = Some (h2_error_code code)
            ->
              `Reset (unsigned (h2_error_code code))
          | `Protocol_error _ | `Exn _ -> (
              match t.failure with
              | Some m -> `Failed m
              | None -> `Failed (h2_error_to_string e)))
      in
      let cancel_h2_error msg =
        r.body_closed <- true;
        (match r.writer with
        | W2 w ->
            after_codec t (fun () ->
                H2.Client_connection.cancel_request h.h2 w;
                wake_writer t)
        | W1 _ | W_pass | No_writer -> ());
        request_error r (`Malformed_response msg)
      in
      let response_handler (resp : H2.Response.t) body =
        if r.ended then H2.Body.Reader.close body
        else if headers_size (H2.Headers.to_list resp.headers) > max_head then (
          (* A small block may stand for large headers: each byte may
             repeat an entry of HPACK's table, up to 4 KiB. *)
          H2.Body.Reader.close body;
          cancel_h2_error
            (Printf.sprintf "headers larger than %d KiB" (max_head / 1024)))
        else
          let headers = H2.Headers.to_list resp.headers in
          let status = H2.Status.to_code resp.status in
          match Syntax.bad_header headers with
          | Some m ->
              H2.Body.Reader.close body;
              cancel_h2_error m
          | None ->
              (* A body shorter than its Content-Length is malformed (RFC
                 9113, 8.1.1), but for HEAD, 204 and 304, which have
                 none. *)
              if not (r.meth = "HEAD" || status = 204 || status = 304) then
                r.expected <-
                  List.find_map
                    (fun (n, v) ->
                      if n = "content-length" then Int64.of_string_opt v
                      else None)
                    headers;
              r.responded <- true;
              r.reader <- Some (R2 body);
              (* A body of a frame or less has no next chunk to read in
                 place: no yield for it. *)
              (match r.expected with
              | Some n when n <= 16384L -> ()
              | _ -> if not r.server_ended then t.response_head <- true);
              r.on_response { status; headers }
      in
      (* h2 gives the trailers before the end of the body, which the caller
         may not have read yet: they are kept until then. *)
      let trailers_handler trailers =
        if not r.ended then
          let trailers = H2.Headers.to_list trailers in
          match bad_trailers trailers with
          | None -> r.trailers <- trailers
          | Some m -> cancel_h2_error m
      in
      let w =
        match body with
        | Some s ->
            r.body_closed <- true;
            H2.Client_connection.request_with_string h.h2 req s
              ~flush_headers_immediately:true ~trailers_handler ~error_handler
              ~response_handler
        | None ->
            let end_stream =
              match length with
              | `None | `Fixed 0L -> true
              | `Fixed _ | `Chunked -> false
            in
            H2.Client_connection.request h.h2 ~flush_headers_immediately:true
              ~end_stream ~trailers_handler req ~error_handler ~response_handler
      in
      if not r.ended then r.writer <- W2 w);
  wake_writer t;
  r

let write r s =
  if not (r.ended || r.body_closed) then
    match r.writer with
    | W1 w -> H.Body.Writer.write_string w s
    | W2 w -> H2.Body.Writer.write_string w s
    | W_pass -> (
        match r.conn.pass with
        | Some p when (not (p.closed || p.write_failed)) && s <> "" ->
            Queue.push s p.queue;
            p.queued <- p.queued + String.length s;
            let w = p.writer_waiting in
            p.writer_waiting <- None;
            wake w;
            wake_writer r.conn
        | _ -> ())
    | No_writer -> ()

let flush r k =
  if r.ended || r.body_closed || r.conn.write_failure <> None then k ()
  else
    (* [k] once, by the codec or by [call_flushes], whichever comes
       first: [call_flushes] empties the list before it calls. *)
    let fired = ref false in
    let rec once () =
      if not !fired then (
        fired := true;
        r.flushes <- List.filter (fun f -> f != once) r.flushes;
        k ())
    in
    r.flushes <- once :: r.flushes;
    (match r.writer with
    | W1 w -> H.Body.Writer.flush w (fun _ -> once ())
    | W2 w -> H2.Body.Writer.flush w (fun _ -> once ())
    | W_pass -> (
        match r.conn.pass with
        | Some p when p.done_ < p.queued ->
            p.marks <- (p.queued, once) :: p.marks
        | _ -> once ())
    | No_writer -> once ());
    wake_writer r.conn

let on_continue r k =
  if r.ended || r.responded then k `Final
  else
    match r.conn.proto with
    | P1 _ -> r.on_continue <- Some k
    | P2 _ | Pending -> k `Continue

let close_body r =
  if not r.body_closed then (
    r.body_closed <- true;
    (match r.writer with
    | W1 w -> H.Body.Writer.close w
    | W2 w -> H2.Body.Writer.close w
    | W_pass -> (
        match r.conn.pass with
        | Some p when not p.closed ->
            p.closed <- true;
            let w = p.writer_waiting in
            p.writer_waiting <- None;
            wake w
        | _ -> ())
    | No_writer -> ());
    wake_writer r.conn;
    release r)

(* A slice of the chunk given last stays valid until the next read. httpun
   copies each chunk of a body out of the bytes read, into a bigstring of
   its own (Angstrom's [take_bigstring]), that it hands over and then
   forgets. h2 reads in place: a chunk that comes while a read waits is a
   slice of [plain], whose bytes then stay where they are until the next
   read ([pin]); one that comes before is h2's copy. *)
let unpin r =
  match r.pin with
  | Some b -> (
      r.pin <- None;
      if b == r.conn.plain then r.conn.pins <- r.conn.pins - 1
      else
        match r.conn.prev_plain with
        | Some (pb, n) when b == pb ->
            if n <= 1 then (
              r.conn.prev_plain <- None;
              if Bigstringaf.length pb <= default_buf_size then
                r.conn.spare <- Some pb)
            else r.conn.prev_plain <- Some (pb, n - 1)
        | _ -> ())
  | None -> ()

(* The chunk that [server_error] took from h2 comes first. *)
let read_h2 r reader ~on_eof ~on_read =
  match r.held with
  | Some (buf, off, len) ->
      r.held <- None;
      on_read buf ~off ~len
  | None -> H2.Body.Reader.schedule_read_in_place reader ~on_eof ~on_read

let read_body_slice r ~on_chunk ~on_eof =
  unpin r;
  match r.reader with
  | None -> invalid_arg "Httpc.Connection.read_body: no response yet"
  | Some _ when r.ended -> on_eof ()
  | Some reader -> (
      (* One of the callbacks, once: h2's, or [on_eof] after an error. *)
      let live = ref true in
      let once () =
        if !live then (
          live := false;
          r.pending_eof <- None;
          true)
        else false
      in
      r.pending_eof <- Some (fun () -> if once () then on_eof ());
      let on_read buf ~off ~len =
        if once () then (
          if buf == r.conn.plain then (
            r.pin <- Some buf;
            r.conn.pins <- r.conn.pins + 1;
            if not r.server_ended then r.conn.handed <- true);
          r.received <- Int64.add r.received (Int64.of_int len);
          on_chunk buf ~off ~len)
      in
      let reset_if_uploading () =
        if not r.body_closed then (
          r.body_closed <- true;
          match (r.writer, r.conn.proto) with
          | W2 w, P2 h ->
              after_codec r.conn (fun () ->
                  H2.Client_connection.cancel_request h.h2 w;
                  wake_writer r.conn)
          | _ -> ())
      in
      let on_eof () =
        if once () then (
          (match (r.expected, reader) with
          | _ when r.failed <> None -> Option.iter (request_error r) r.failed
          | _ when r.cut ->
              reset_if_uploading ();
              request_error r (`Reset 0)
          | _, R2 _ when not r.server_ended ->
              (* A body that ends without the server's END_STREAM is cut
                 short, whether or not h2 has reported an error for it. *)
              reset_if_uploading ();
              request_error r
                (match r.conn.failure with
                | Some m -> `Failed m
                | None ->
                    `Malformed_response
                      "the stream ended before the end of the response")
          | Some n, _ when r.received < n ->
              reset_if_uploading ();
              request_error r
                (`Malformed_response
                   (Printf.sprintf
                      "the body ended before its length (%Ld of %Ld bytes)"
                      r.received n))
          | _, R1 body -> (
              (* httpun has read the trailer section of a chunked body. A
                 bad one fails the connection too, as bad headers do. *)
              let trailers = H.Headers.to_list (H.Body.Reader.trailers body) in
              match bad_trailers trailers with
              | None ->
                  r.trailers <- trailers;
                  finish r
              | Some m -> fail_malformed r.conn m)
          | _ -> finish r);
          on_eof ())
      in
      match reader with
      | R1 reader ->
          H.Body.Reader.schedule_read_in_place reader ~on_eof ~on_read
      | R2 reader ->
          read_h2 r reader ~on_eof ~on_read;
          wake_writer r.conn
      | R_pass -> (
          match r.conn.pass with
          | None -> on_eof ()
          | Some p ->
              if p.held <> "" then (
                let s = p.held in
                p.held <- "";
                on_read
                  (Bigstringaf.of_string s ~off:0 ~len:(String.length s))
                  ~off:0 ~len:(String.length s))
              else if p.input_ended || p.closed then on_eof ()
              else (
                p.on_read <- Some (on_read, on_eof);
                pump r.conn;
                let k = p.reader_waiting in
                p.reader_waiting <- None;
                wake k)))

let expected_length r = r.expected

let read_body_into r ~on_chunk ~on_eof =
  unpin r;
  match r.reader with
  | None -> invalid_arg "Httpc.Connection.read_body_into: no response yet"
  | Some _ when r.ended -> on_eof ()
  | Some reader ->
      let done_ = ref false in
      let in_schedule = ref false in
      let reschedule = ref false in
      let reset_if_uploading () =
        if not r.body_closed then (
          r.body_closed <- true;
          match (r.writer, r.conn.proto) with
          | W2 w, P2 h ->
              after_codec r.conn (fun () ->
                  H2.Client_connection.cancel_request h.h2 w;
                  wake_writer r.conn)
          | _ -> ())
      in
      let finish_eof () =
        if not !done_ then (
          done_ := true;
          r.pending_eof <- None;
          on_eof ())
      in
      r.pending_eof <- Some finish_eof;
      let handle_eof () =
        if not !done_ then (
          (match (r.expected, reader) with
          | _ when r.failed <> None -> Option.iter (request_error r) r.failed
          | _ when r.cut ->
              reset_if_uploading ();
              request_error r (`Reset 0)
          | _, R2 _ when not r.server_ended ->
              reset_if_uploading ();
              request_error r
                (match r.conn.failure with
                | Some m -> `Failed m
                | None ->
                    `Malformed_response
                      "the stream ended before the end of the response")
          | Some n, _ when r.received < n ->
              reset_if_uploading ();
              request_error r
                (`Malformed_response
                   (Printf.sprintf
                      "the body ended before its length (%Ld of %Ld bytes)"
                      r.received n))
          | _, R1 body -> (
              let trailers = H.Headers.to_list (H.Body.Reader.trailers body) in
              match bad_trailers trailers with
              | None ->
                  r.trailers <- trailers;
                  finish r
              | Some m -> fail_malformed r.conn m)
          | _ -> finish r);
          finish_eof ())
      in
      let rec arm () =
        if (not !done_) && not r.ended then (
          in_schedule := true;
          reschedule := false;
          schedule_once ();
          in_schedule := false;
          if !reschedule && (not !done_) && not r.ended then arm ())
      and on_read buf ~off ~len =
        if not !done_ then (
          r.received <- Int64.add r.received (Int64.of_int len);
          if on_chunk buf ~off ~len then (
            if (not !done_) && not r.ended then
              if !in_schedule then reschedule := true else arm ())
          else (
            done_ := true;
            r.pending_eof <- None))
      and schedule_once () =
        match reader with
        | R1 reader ->
            H.Body.Reader.schedule_read_in_place reader ~on_eof:handle_eof
              ~on_read
        | R2 reader ->
            read_h2 r reader ~on_eof:handle_eof ~on_read;
            wake_writer r.conn
        | R_pass -> (
            match r.conn.pass with
            | None -> handle_eof ()
            | Some p ->
                if p.held <> "" then (
                  let s = p.held in
                  p.held <- "";
                  on_read
                    (Bigstringaf.of_string s ~off:0 ~len:(String.length s))
                    ~off:0 ~len:(String.length s))
                else if p.input_ended || p.closed then handle_eof ()
                else (
                  p.on_read <- Some (on_read, handle_eof);
                  pump r.conn;
                  let k = p.reader_waiting in
                  p.reader_waiting <- None;
                  wake k))
      in
      arm ()

let read_body r ~on_chunk ~on_eof =
  read_body_slice r
    ~on_chunk:(fun buf ~off ~len ->
      let s = Bigstringaf.substring buf ~off ~len in
      unpin r;
      on_chunk s)
    ~on_eof

let release_slice = unpin

(* The chunks of a body that nobody will read, once its stream is closed:
   reading them gives their bytes back to the connection's window. *)
let drop_body r =
  r.held <- None;
  match r.reader with
  | Some (R2 body) when H2.Body.Reader.is_closed body ->
      let rec go () =
        let more = ref false in
        H2.Body.Reader.schedule_read body ~on_eof:ignore
          ~on_read:(fun _ ~off:_ ~len:_ -> more := true);
        if !more then go ()
      in
      go ()
  | _ -> ()

(* Over HTTP/2, the stream is reset, and the connection goes on; over
   HTTP/1.1, the connection closes. *)
let abort ?(keep_slice = false) r =
  if not keep_slice then unpin r;
  if not r.ended then
    match (r.writer, r.conn.proto) with
    | W2 w, P2 h ->
        r.body_closed <- true;
        after_codec r.conn (fun () ->
            H2.Client_connection.cancel_request h.h2 w;
            drop_body r;
            wake_writer r.conn);
        request_error r `Aborted
    | _ ->
        request_error r `Aborted;
        shutdown r.conn
