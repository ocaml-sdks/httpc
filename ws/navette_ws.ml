type message = Text of string | Binary of string

type protocol_error =
  [ `Protocol_error of string | `Invalid_utf8 | `Message_too_big ]

let default_max_message = 16 * 1024 * 1024
let default_close_timeout = 5.

type config = {
  max_message : int;
  auto_pong : bool;
  close_timeout : float;
  ping_interval : float option;
  ping_timeout : float option;
}

let default_config =
  {
    max_message = default_max_message;
    auto_pong = true;
    close_timeout = default_close_timeout;
    ping_interval = None;
    ping_timeout = None;
  }

module Close_code = Frame.Close_code
module Hs = Handshake

module Handshake = struct
  let magic_guid = Hs.magic_guid
  let accept_key = Hs.accept_key
  let is_valid_key = Hs.is_valid_key
  let parse_protocols = Hs.parse_protocols
end

module Frame = Frame

let default_rng n =
  try Mirage_crypto_rng.generate n
  with
  | Mirage_crypto_rng.No_default_generator
  | Mirage_crypto_rng.Unseeded_generator
  ->
    Mirage_crypto_rng_unix.use_default ();
    Mirage_crypto_rng.generate n

let next_mask ~masked ~rng =
  if not masked then None
  else
    let k = rng 4 in
    if String.length k <> 4 then
      invalid_arg "Navette_ws: rng returned wrong number of bytes";
    Some k

module type TRANSPORT = sig
  type 'a io
  type http_error
  type upgraded
  type slice

  val slice_buf : slice -> Bigstringaf.t
  val slice_off : slice -> int
  val slice_len : slice -> int
  val read_slice : upgraded -> (slice option, http_error) result io
  val write : upgraded -> string -> (unit, http_error) result io
  val close : upgraded -> unit

  val with_timeout :
    upgraded -> float -> (unit -> 'a io) -> [ `Ok of 'a | `Timeout ] io

  val timer : upgraded -> float -> (unit -> unit) -> unit -> unit
  val spawn : upgraded -> (unit -> unit io) -> unit
  val now : unit -> float
  val return : 'a -> 'a io
  val bind : 'a io -> ('a -> 'b io) -> 'b io
  val protect : (unit -> 'a io) -> finally:(unit -> unit) -> 'a io
  val http_error_to_string : http_error -> string
end

let check_duration what d =
  if not (d > 0. && d < 1e9) then
    invalid_arg
      (Printf.sprintf "Navette_ws: %s must be positive and below 1e9" what)

let check_close_timeout d =
  if not (d > 0. && (d < 1e9 || d = infinity)) then
    invalid_arg
      "Navette_ws: close_timeout must be positive, and infinity or below 1e9"

let check_config c =
  if c.max_message < 0 then
    invalid_arg "Navette_ws: max_message must be non-negative";
  check_close_timeout c.close_timeout;
  Option.iter (check_duration "ping_interval") c.ping_interval;
  Option.iter (check_duration "ping_timeout") c.ping_timeout

module Conn (T : TRANSPORT) = struct
  let ( let* ) = T.bind

  type error =
    [ `Http of T.http_error
    | `Protocol_error of string
    | `Invalid_utf8
    | `Message_too_big
    | `Timeout
    | `Closed ]

  let base_error_to_string = function
    | `Http e -> T.http_error_to_string e
    | (`Protocol_error _ | `Invalid_utf8 | `Message_too_big) as e ->
        Frame.protocol_error_to_string e
    | `Timeout -> "WebSocket peer did not answer in time"
    | `Closed -> "WebSocket connection closed"

  type frag_kind = Frag_text | Frag_binary

  type t = {
    u : T.upgraded;
    masked_send : bool;
    rng : int -> string;
    max_message : int;
    auto_pong : bool;
    on_pong : (string -> unit) option;
    protocol : string option;
    headers : (string * string) list;
    close_timeout : float;
    ping_interval : float option;
    ping_timeout : float;
    parser : Frame.Parser.t;
    mutable buf : bytes;
    mutable pos : int;
    mutable len : int;
    mutable frag : (frag_kind * Buffer.t * int) option;
    mutable reading : bool;
    mutable draining : bool; (* [close] reads until the peer's Close *)
    mutable closing : bool;
    mutable closed : bool;
    mutable broken : bool;
    mutable timed_out : bool; (* no answer to a keep-alive's ping *)
    mutable close_expired : bool; (* [close_timeout] ended the connection *)
    mutable failure : protocol_error option; (* the peer broke the protocol *)
    mutable close_code : int option;
    mutable close_reason : string option;
    mutable close_timer : unit -> unit;
    mutable ping_timer : unit -> unit;
    mutable ping_pending : bool; (* a keep-alive's Ping being written *)
    mutable last_heard : float; (* when bytes last came *)
    mutable read_since : float; (* when the read in progress began *)
  }

  let stop_timers t =
    let c = t.close_timer and p = t.ping_timer in
    t.close_timer <- ignore;
    t.ping_timer <- ignore;
    c ();
    p ()

  (* Every way the connection ends goes through here, so that no timer
     outlives it. *)
  let shut t =
    stop_timers t;
    T.close t.u

  let abort t =
    t.closing <- true;
    t.closed <- true;
    t.broken <- true;
    shut t

  let stop_pings t =
    let p = t.ping_timer in
    t.ping_timer <- ignore;
    p ()

  (* The connection closes in [close_timeout], if nothing did before. *)
  let limit_closing t =
    if Float.is_finite t.close_timeout then
      t.close_timer <-
        T.timer t.u t.close_timeout (fun () ->
            t.close_timer <- ignore;
            if not t.closed then (
              t.close_expired <- true;
              t.closed <- true;
              shut t))

  (* After a write that fails, nothing more is written, but [receive] still
     reads what the peer sent, for [close_timeout] at most: a peer that
     refuses a message sends a Close that says why, then closes. *)
  let write_raw t wire =
    let* r = T.write t.u wire in
    match r with
    | Ok () -> T.return (Ok ())
    | Error e ->
        if not (t.broken || t.closing || t.closed) then (
          stop_pings t;
          limit_closing t);
        t.broken <- true;
        T.return (Error (`Http e))

  let write_frame t frame =
    if t.closing || t.closed || t.broken then T.return (Error `Closed)
    else
      let mask = next_mask ~masked:t.masked_send ~rng:t.rng in
      let wire = Frame.encode ~mask frame in
      write_raw t wire

  (* A Close frame, which the peer may never read: [close_timeout] at
     most, after which the connection closes. *)
  let write_close t wire =
    let* r = T.with_timeout t.u t.close_timeout (fun () -> T.write t.u wire) in
    match r with
    | `Ok (Ok ()) -> T.return (Ok ())
    | `Ok (Error _) when t.close_expired ->
        (* The close timer, whose shutdown ended the write. *)
        T.return (Error `Timeout)
    | `Ok (Error e) ->
        t.broken <- true;
        t.closed <- true;
        shut t;
        T.return (Error (`Http e))
    | `Timeout ->
        t.broken <- true;
        t.closed <- true;
        shut t;
        T.return (Error `Timeout)

  (* Once a Close is sent, the peer has [close_timeout] to answer with its
     own, after which the connection closes; the pings stop. *)
  let start_closing t =
    t.closing <- true;
    stop_pings t;
    limit_closing t

  (* The keep-alive: a Ping after [ping_interval] seconds without a byte
     from the peer. If nothing comes within [ping_timeout] while a read
     waits, which would have seen the Pong, the connection is dropped;
     without a read waiting since the Ping, nothing can be told. *)
  let rec arm_ping t d =
    t.ping_timer <-
      T.timer t.u d (fun () ->
          t.ping_timer <- ignore;
          ping_check t)

  and ping_check t =
    match t.ping_interval with
    | None -> ()
    | Some interval ->
        if not (t.closing || t.closed || t.broken) then (
          let quiet = T.now () -. t.last_heard in
          if quiet < interval then arm_ping t (interval -. quiet)
          else
            let sent = T.now () in
            (* One at a time: a Ping that the socket does not take yet is
               enough. *)
            if not t.ping_pending then (
              t.ping_pending <- true;
              T.spawn t.u (fun () ->
                  T.protect
                    (fun () ->
                      let* _ =
                        write_frame t
                          { fin = true; opcode = Ping; payload = "" }
                      in
                      T.return ())
                    ~finally:(fun () -> t.ping_pending <- false)));
            t.ping_timer <-
              T.timer t.u t.ping_timeout (fun () ->
                  t.ping_timer <- ignore;
                  if not (t.closing || t.closed || t.broken) then
                    if t.last_heard >= sent then ping_check t
                    else if t.read_since <= sent then (
                      t.timed_out <- true;
                      t.closed <- true;
                      t.broken <- true;
                      shut t)
                    else if Float.is_finite t.read_since then
                      let left = t.ping_timeout -. (T.now () -. t.read_since) in
                      arm_ping t (Float.min interval (Float.max 0. left))
                    else arm_ping t interval))

  let create ~mode ?protocol ?(headers = []) ?(config = default_config) ?on_pong
      ?(rng = default_rng) u =
    check_config config;
    let ({ max_message; auto_pong; close_timeout; ping_interval; ping_timeout }
          : config) =
      config
    in
    let ping_timeout =
      match (ping_timeout, ping_interval) with
      | Some d, _ | None, Some d -> d
      | None, None -> 1.
    in
    let masked_send = match mode with `Client -> true | `Server -> false in
    let t =
      {
        u;
        masked_send;
        rng;
        max_message;
        auto_pong;
        on_pong;
        protocol;
        headers;
        close_timeout;
        ping_interval;
        ping_timeout;
        parser = Frame.Parser.create ~mode;
        buf = Bytes.empty;
        pos = 0;
        len = 0;
        frag = None;
        reading = false;
        draining = false;
        closing = false;
        closed = false;
        broken = false;
        timed_out = false;
        close_expired = false;
        failure = None;
        close_code = None;
        close_reason = None;
        close_timer = ignore;
        ping_timer = ignore;
        ping_pending = false;
        last_heard = T.now ();
        read_since = infinity;
      }
    in
    Option.iter (arm_ping t) ping_interval;
    t

  let protocol t = t.protocol
  let headers t = t.headers
  let close_code t = t.close_code
  let close_reason t = t.close_reason

  let send t msg =
    match msg with
    | Text s ->
        if s <> "" && not (String.is_valid_utf_8 s) then
          T.return (Error `Invalid_utf8)
        else write_frame t { fin = true; opcode = Text; payload = s }
    | Binary s -> write_frame t { fin = true; opcode = Binary; payload = s }

  let send_text t s = send t (Text s)
  let send_binary t s = send t (Binary s)

  let ping ?(payload = "") t =
    if String.length payload > 125 then
      invalid_arg "Navette_ws.ping: payload exceeds 125 bytes";
    write_frame t { fin = true; opcode = Ping; payload }

  let pong ?(payload = "") t =
    if String.length payload > 125 then
      invalid_arg "Navette_ws.pong: payload exceeds 125 bytes";
    write_frame t { fin = true; opcode = Pong; payload }

  let make_close_wire ?(code = Close_code.normal) ?(reason = "") t =
    let mask = next_mask ~masked:t.masked_send ~rng:t.rng in
    Frame.encode_close ~code ~reason ~mask ()

  let send_close ?(code = Close_code.normal) ?(reason = "") t =
    let wire = make_close_wire ~code ~reason t in
    if t.closing || t.closed || t.broken then (
      t.closing <- true;
      T.return (Ok ()))
    else (
      start_closing t;
      write_close t wire)

  (* The last Close, then the end of the connection, even if the [receive]
     that writes it is cancelled. *)
  let close_with t wire res =
    T.protect
      (fun () ->
        let* _ = write_close t wire in
        T.return res)
      ~finally:(fun () -> shut t)

  let fail_protocol t (err : protocol_error) =
    let code =
      match err with
      | `Protocol_error _ -> Close_code.protocol_error
      | `Invalid_utf8 -> Close_code.invalid_payload
      | `Message_too_big -> Close_code.message_too_big
    in
    let should_send = not (t.closing || t.closed || t.broken) in
    t.closing <- true;
    t.closed <- true;
    t.broken <- true;
    t.failure <- Some err;
    t.frag <- None;
    if should_send then
      let mask = next_mask ~masked:t.masked_send ~rng:t.rng in
      let wire = Frame.encode_close ~code ~mask () in
      close_with t wire (Error (err :> error))
    else (
      shut t;
      T.return (Error (err :> error)))

  let handle_close_frame t payload =
    match Frame.decode_close_payload payload with
    | Error err -> fail_protocol t err
    | Ok decoded ->
        t.frag <- None;
        (match decoded with
        | None -> ()
        | Some (code, reason) ->
            t.close_code <- Some code;
            t.close_reason <- Some reason);
        let should_echo = not (t.closing || t.broken) in
        t.closed <- true;
        t.closing <- true;
        if should_echo then
          let mask = next_mask ~masked:t.masked_send ~rng:t.rng in
          let wire =
            match decoded with
            | None -> Frame.encode_close ~mask ()
            | Some (code, _) -> Frame.encode_close ~code ~mask ()
          in
          close_with t wire (Ok None)
        else (
          shut t;
          T.return (Ok None))

  let stash_bigstring t bs ~off ~len =
    if len > 0 then (
      if Bytes.length t.buf < len then t.buf <- Bytes.create len;
      Bigstringaf.blit_to_bytes bs ~src_off:off t.buf ~dst_off:0 ~len;
      t.pos <- 0;
      t.len <- len)

  let max_empty_continuations = 1024

  let remaining_budget t =
    match t.frag with
    | None -> t.max_message
    | Some (_, b, _) -> max 0 (t.max_message - Buffer.length b)

  let dispatch_frame t (frame : Frame.t) =
    match frame.opcode with
    | Ping ->
        if t.auto_pong && not (t.closing || t.closed || t.broken) then
          `Send_pong frame.payload
        else `Continue
    | Pong ->
        (match t.on_pong with Some f -> f frame.payload | None -> ());
        `Continue
    | Close -> `Close frame.payload
    | Text | Binary -> (
        match t.frag with
        | Some _ ->
            `Fail
              (`Protocol_error
                 "received new data frame while fragmented message is in \
                  progress")
        | None ->
            if String.length frame.payload > t.max_message then
              `Fail `Message_too_big
            else if frame.fin then
              match frame.opcode with
              | Text ->
                  if
                    frame.payload <> ""
                    && not (String.is_valid_utf_8 frame.payload)
                  then `Fail `Invalid_utf8
                  else `Message (Text frame.payload)
              | Binary -> `Message (Binary frame.payload)
              | _ -> assert false
            else
              let kind =
                match frame.opcode with
                | Text -> Frag_text
                | Binary -> Frag_binary
                | _ -> assert false
              in
              let b = Buffer.create (max 256 (String.length frame.payload)) in
              Buffer.add_string b frame.payload;
              t.frag <- Some (kind, b, 0);
              `Continue)
    | Continuation -> (
        match t.frag with
        | None ->
            `Fail
              (`Protocol_error
                 "received continuation frame with no fragmented message")
        | Some (kind, b, empty_count) ->
            if Buffer.length b + String.length frame.payload > t.max_message
            then `Fail `Message_too_big
            else if
              (not frame.fin) && frame.payload = ""
              && empty_count >= max_empty_continuations
            then `Fail (`Protocol_error "too many empty continuation frames")
            else (
              Buffer.add_string b frame.payload;
              if frame.fin then (
                t.frag <- None;
                let data = Buffer.contents b in
                match kind with
                | Frag_text ->
                    if data <> "" && not (String.is_valid_utf_8 data) then
                      `Fail `Invalid_utf8
                    else `Message (Text data)
                | Frag_binary -> `Message (Binary data))
              else (
                if frame.payload = "" then
                  t.frag <- Some (kind, b, empty_count + 1)
                else if empty_count > 0 then t.frag <- Some (kind, b, 0);
                `Continue)))

  (* What [receive] gives once the connection is closed. *)
  let ended t =
    match t.failure with
    | Some err -> Error (err :> error)
    | None ->
        if t.timed_out then Error `Timeout
        else if t.broken && not t.closing then Error `Closed
        else Ok None

  let receive_ t =
    if t.reading then invalid_arg "Navette_ws.receive: concurrent receive";
    if t.closed then T.return (ended t)
    else (
      t.reading <- true;
      T.protect
        (fun () ->
          let rec from_buf () =
            if t.closed then T.return (ended t)
            else if t.pos < t.len then (
              let max_data_len = remaining_budget t in
              let consumed, ev =
                Frame.Parser.step_bytes ~max_data_len t.parser t.buf ~off:t.pos
                  ~len:(t.len - t.pos)
              in
              t.pos <- t.pos + consumed;
              if t.pos = t.len then (
                t.pos <- 0;
                t.len <- 0);
              match ev with
              | `Need_input -> read_more ()
              | `Error err -> fail_protocol t err
              | `Frame frame -> handle_after_buf frame)
            else read_more ()
          and handle_after_buf frame =
            match dispatch_frame t frame with
            | `Continue -> from_buf ()
            | `Message msg -> T.return (Ok (Some msg))
            | `Close payload -> handle_close_frame t payload
            | `Fail err -> fail_protocol t err
            | `Send_pong payload ->
                let mask = next_mask ~masked:t.masked_send ~rng:t.rng in
                let wire =
                  Frame.encode ~mask { fin = true; opcode = Pong; payload }
                in
                (* After an error too: see [write_raw]. *)
                let* _ = write_raw t wire in
                from_buf ()
          and from_slice bs ~off ~len =
            if t.closed then T.return (ended t)
            else
              let max_data_len = remaining_budget t in
              let consumed, ev =
                Frame.Parser.step_bigstring ~max_data_len t.parser bs ~off ~len
              in
              let next_off = off + consumed in
              let next_len = len - consumed in
              match ev with
              | `Need_input -> read_more ()
              | `Error err -> fail_protocol t err
              | `Frame ({ opcode = Pong; _ } as frame)
                when Option.is_some t.on_pong ->
                  (* Kept first: [on_pong] may raise. *)
                  stash_bigstring t bs ~off:next_off ~len:next_len;
                  handle_after_buf frame
              | `Frame frame -> (
                  match dispatch_frame t frame with
                  | `Continue ->
                      if next_len > 0 then
                        from_slice bs ~off:next_off ~len:next_len
                      else read_more ()
                  | `Message msg ->
                      stash_bigstring t bs ~off:next_off ~len:next_len;
                      T.return (Ok (Some msg))
                  | `Close payload -> handle_close_frame t payload
                  | `Fail err -> fail_protocol t err
                  | `Send_pong payload ->
                      stash_bigstring t bs ~off:next_off ~len:next_len;
                      let mask = next_mask ~masked:t.masked_send ~rng:t.rng in
                      let wire =
                        Frame.encode ~mask
                          { fin = true; opcode = Pong; payload }
                      in
                      let* _ = write_raw t wire in
                      from_buf ())
          and read_more () =
            if t.closed then T.return (ended t)
            else (
              t.read_since <- T.now ();
              let* r = T.read_slice t.u in
              t.read_since <- infinity;
              if t.closed then T.return (ended t)
              else
                match r with
                | Ok (Some slice) ->
                    t.last_heard <- T.now ();
                    let off = T.slice_off slice in
                    let len = T.slice_len slice in
                    if len = 0 then read_more ()
                    else from_slice (T.slice_buf slice) ~off ~len
                | Ok None ->
                    t.frag <- None;
                    if t.closed || t.closing then (
                      t.closed <- true;
                      shut t;
                      T.return (ended t))
                    else (
                      t.closed <- true;
                      t.broken <- true;
                      shut t;
                      T.return (Error `Closed))
                | Error e ->
                    t.frag <- None;
                    if t.closed || t.closing then (
                      t.closed <- true;
                      shut t;
                      T.return (ended t))
                    else (
                      t.closed <- true;
                      t.broken <- true;
                      shut t;
                      T.return (Error (`Http e))))
          in
          from_buf ())
        ~finally:(fun () ->
          t.reading <- false;
          t.read_since <- infinity))

  (* A receive while [close] waits for the peer's Close: the connection is
     closing, and its messages are dropped. *)
  let receive t = if t.draining then T.return (Ok None) else receive_ t

  let close ?(code = Close_code.normal) ?(reason = "") t =
    let wire = make_close_wire ~code ~reason t in
    if t.closed || t.broken then (
      t.closing <- true;
      t.closed <- true;
      shut t;
      T.return (Ok ()))
    else
      let* r =
        if t.closing then T.return (Ok ())
        else (
          start_closing t;
          write_close t wire)
      in
      match r with
      | Error _ as e -> T.return e
      | Ok () ->
          if t.closed || t.reading || t.draining then
            (* The receive in progress reads the peer's Close, or the close
               timer ends the wait. *)
            T.return (Ok ())
          else (
            t.draining <- true;
            T.protect
              (fun () ->
                let rec drain () =
                  let* m = receive_ t in
                  match m with
                  | Ok (Some _) -> drain ()
                  | Ok None | Error _ -> T.return (Ok ())
                in
                drain ())
              ~finally:(fun () ->
                t.draining <- false;
                t.closed <- true;
                shut t))
end

module Client = struct
  module Make (C : Httpc.Client.S) = struct
    let ( let* ) = C.Io.bind

    module Transport = struct
      type 'a io = 'a C.io
      type http_error = Httpc.Client.error
      type upgraded = C.Upgraded.t
      type slice = C.Body.slice

      let slice_buf (s : slice) = s.buf
      let slice_off (s : slice) = s.off
      let slice_len (s : slice) = s.len
      let read_slice = C.Upgraded.read_slice
      let write = C.Upgraded.write
      let close = C.Upgraded.close
      let with_timeout = C.Upgraded.with_timeout
      let timer = C.Upgraded.timer
      let spawn = C.Upgraded.spawn
      let now = C.Io.now
      let return = C.Io.return
      let bind = C.Io.bind
      let protect = C.Io.protect
      let http_error_to_string = Httpc.Client.error_to_string
    end

    module Core = Conn (Transport)

    type t = Core.t

    type error =
      [ `Http of Httpc.Client.error
      | `Handshake of string
      | `Protocol_error of string
      | `Invalid_utf8
      | `Message_too_big
      | `Timeout
      | `Closed ]

    let error_to_string = function
      | `Handshake msg -> "WebSocket handshake error: " ^ msg
      | ( `Http _ | `Protocol_error _ | `Invalid_utf8 | `Message_too_big
        | `Timeout | `Closed ) as e ->
          Core.base_error_to_string e

    let of_upgraded ?protocol ?config ?on_pong ?rng u =
      Core.create ~mode:`Client ?protocol ~headers:(C.Upgraded.headers u)
        ?config ?on_pong ?rng u

    let connect_with ?(headers = []) ?(protocols = [])
        ?(config = default_config) ?on_pong ?(rng = default_rng) upgrade =
      check_config config;
      Hs.validate_client_protocols protocols;
      let key = Hs.generate_key ~rng in
      let expected_accept = Hs.accept_key key in
      let req_headers =
        let h = Navette_kit.Headers.remove headers "sec-websocket-extensions" in
        let h = Navette_kit.Headers.set h "Sec-WebSocket-Key" key in
        let h = Navette_kit.Headers.set h "Sec-WebSocket-Version" "13" in
        match protocols with
        | [] -> Navette_kit.Headers.remove h "sec-websocket-protocol"
        | ps ->
            Navette_kit.Headers.set h "Sec-WebSocket-Protocol"
              (String.concat ", " ps)
      in
      let* r = upgrade ~headers:req_headers ~protocol:"websocket" in
      match r with
      | Error e -> C.Io.return (Error (`Http e))
      | Ok (`Response resp) -> C.Io.return (Ok (`Rejected resp))
      | Ok (`Upgraded u) -> (
          match
            Hs.check_client_response ~expected_accept
              ~offered_protocols:protocols (C.Upgraded.headers u)
          with
          | Error msg ->
              C.Upgraded.close u;
              C.Io.return (Error (`Handshake msg))
          | Ok protocol ->
              let ws =
                Core.create ~mode:`Client ?protocol
                  ~headers:(C.Upgraded.headers u) ~config ?on_pong ~rng u
              in
              C.Io.return (Ok (`Connected ws)))

    let connect client ?start_timeout ?attempt_timeout ?headers_timeout
        ?response_timeout ?read_timeout ?headers ?protocols ?config ?on_pong
        ?rng url =
      connect_with ?headers ?protocols ?config ?on_pong ?rng
        (fun ~headers ~protocol ->
          C.upgrade client ?start_timeout ?attempt_timeout ?headers_timeout
            ?response_timeout ?read_timeout ~headers ~protocol `GET url)

    let protocol = Core.protocol
    let headers = Core.headers
    let close_code = Core.close_code
    let close_reason = Core.close_reason

    let lift_err (r : ('a, Core.error) result) : ('a, error) result =
      match r with Ok v -> Ok v | Error e -> Error (e :> error)

    let receive t =
      let* r = Core.receive t in
      C.Io.return (lift_err r)

    let send t m =
      let* r = Core.send t m in
      C.Io.return (lift_err r)

    let send_text t s =
      let* r = Core.send_text t s in
      C.Io.return (lift_err r)

    let send_binary t s =
      let* r = Core.send_binary t s in
      C.Io.return (lift_err r)

    let ping ?payload t =
      let* r = Core.ping ?payload t in
      C.Io.return (lift_err r)

    let pong ?payload t =
      let* r = Core.pong ?payload t in
      C.Io.return (lift_err r)

    let send_close ?code ?reason t =
      let* r = Core.send_close ?code ?reason t in
      C.Io.return (lift_err r)

    let close ?code ?reason t =
      let* r = Core.close ?code ?reason t in
      C.Io.return (lift_err r)

    let abort = Core.abort
  end
end

module Server = struct
  module Make (S : Httpd.Server.S) = struct
    let ( let* ) = S.Io.bind

    module Transport = struct
      type 'a io = 'a S.io
      type http_error = Httpd.Server.error
      type upgraded = S.Upgraded.t
      type slice = S.Body.slice

      let slice_buf (s : slice) = s.buf
      let slice_off (s : slice) = s.off
      let slice_len (s : slice) = s.len
      let read_slice = S.Upgraded.read_slice
      let write = S.Upgraded.write
      let close = S.Upgraded.close
      let with_timeout = S.Upgraded.with_timeout
      let timer = S.Upgraded.timer
      let spawn = S.Upgraded.spawn
      let now = S.Io.now
      let return = S.Io.return
      let bind = S.Io.bind
      let protect = S.Io.protect
      let http_error_to_string = Httpd.Server.error_to_string
    end

    module Core = Conn (Transport)

    type t = Core.t
    type error = Core.error

    let error_to_string = Core.base_error_to_string

    let of_upgraded ?protocol ?headers ?config ?on_pong u =
      Core.create ~mode:`Server ?protocol ?headers ?config ?on_pong u

    let upgrade ?(headers = []) ?(origins = `Same_host) ?select_protocol
        ?(config = default_config) ?on_pong (req : S.request) handler =
      check_config config;
      match
        Hs.check_server_request ~https:req.https ~origins ~protocol:req.protocol
          ~meth:req.meth ~headers:req.headers
      with
      | Hs.Reject { status; headers = err_headers; body } ->
          S.response
            ~headers:
              (("Content-Type", "text/plain; charset=utf-8") :: err_headers)
            status (S.String body)
      | Hs.Accept { accept; protocols; _ } ->
          let selected =
            match (select_protocol, protocols) with
            | Some f, (_ :: _ as offered) -> (
                match f offered with
                | None -> None
                | Some p ->
                    if not (List.mem p offered) then
                      invalid_arg
                        (Printf.sprintf
                           "Navette_ws.Server.upgrade: selected protocol %S \
                            was not offered by the client"
                           p);
                    Some p)
            | _ -> None
          in
          let resp_headers =
            let h =
              Navette_kit.Headers.remove headers "sec-websocket-extensions"
            in
            let h = Navette_kit.Headers.set h "Sec-WebSocket-Accept" accept in
            match selected with
            | None -> Navette_kit.Headers.remove h "sec-websocket-protocol"
            | Some p -> Navette_kit.Headers.set h "Sec-WebSocket-Protocol" p
          in
          S.upgrade ~headers:resp_headers ~protocol:"websocket" (fun u ->
              let ws =
                Core.create ~mode:`Server ?protocol:selected
                  ~headers:req.headers ~config ?on_pong u
              in
              (* A handler that ends without closing closes with 1000, or
                 with 1011 if it raised, and the exception goes on to the
                 server's [on_error]. A cancellation goes through, and the
                 connection is dropped. *)
              S.Io.protect
                (fun () ->
                  let* outcome =
                    S.Io.catch
                      (fun () -> S.Io.map (fun () -> Ok ()) (handler ws))
                      (fun e -> S.Io.return (Error e))
                  in
                  match outcome with
                  | Ok () ->
                      let* _ = Core.close ws in
                      S.Io.return ()
                  | Error e ->
                      let* _ = Core.close ~code:Close_code.internal_error ws in
                      S.Io.fail e)
                ~finally:(fun () -> Core.abort ws))

    let protocol = Core.protocol
    let headers = Core.headers
    let close_code = Core.close_code
    let close_reason = Core.close_reason
    let receive = Core.receive
    let send = Core.send
    let send_text = Core.send_text
    let send_binary = Core.send_binary
    let ping = Core.ping
    let pong = Core.pong
    let send_close = Core.send_close
    let close = Core.close
    let abort = Core.abort
  end
end
