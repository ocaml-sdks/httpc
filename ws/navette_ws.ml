type message = Text of string | Binary of string

type protocol_error =
  [ `Protocol_error of string | `Invalid_utf8 | `Message_too_big ]

let default_max_message = 16 * 1024 * 1024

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
  val return : 'a -> 'a io
  val bind : 'a io -> ('a -> 'b io) -> 'b io
  val protect : (unit -> 'a io) -> finally:(unit -> unit) -> 'a io
  val http_error_to_string : http_error -> string
end

module Conn (T : TRANSPORT) = struct
  let ( let* ) = T.bind

  type error =
    [ `Http of T.http_error
    | `Protocol_error of string
    | `Invalid_utf8
    | `Message_too_big
    | `Closed ]

  let base_error_to_string = function
    | `Http e -> T.http_error_to_string e
    | (`Protocol_error _ | `Invalid_utf8 | `Message_too_big) as e ->
        Frame.protocol_error_to_string e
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
    parser : Frame.Parser.t;
    mutable buf : bytes;
    mutable pos : int;
    mutable len : int;
    mutable frag : (frag_kind * Buffer.t) option;
    mutable reading : bool;
    mutable closing : bool;
    mutable closed : bool;
    mutable broken : bool;
    mutable failure : protocol_error option; (* the peer broke the protocol *)
    mutable close_code : int option;
    mutable close_reason : string option;
  }

  let create ~mode ?protocol ?(headers = [])
      ?(max_message = default_max_message) ?(auto_pong = true) ?on_pong
      ?(rng = default_rng) u =
    if max_message < 0 then
      invalid_arg "Navette_ws: max_message must be non-negative";
    let masked_send = match mode with `Client -> true | `Server -> false in
    {
      u;
      masked_send;
      rng;
      max_message;
      auto_pong;
      on_pong;
      protocol;
      headers;
      parser = Frame.Parser.create ~mode;
      buf = Bytes.empty;
      pos = 0;
      len = 0;
      frag = None;
      reading = false;
      closing = false;
      closed = false;
      broken = false;
      failure = None;
      close_code = None;
      close_reason = None;
    }

  let protocol t = t.protocol
  let headers t = t.headers
  let close_code t = t.close_code
  let close_reason t = t.close_reason

  let abort t =
    t.closing <- true;
    t.closed <- true;
    t.broken <- true;
    T.close t.u

  let write_raw t wire =
    let* r = T.write t.u wire in
    match r with
    | Ok () -> T.return (Ok ())
    | Error e ->
        t.broken <- true;
        t.closed <- true;
        T.close t.u;
        T.return (Error (`Http e))

  let write_frame t frame =
    if t.closing || t.closed || t.broken then T.return (Error `Closed)
    else
      let mask = next_mask ~masked:t.masked_send ~rng:t.rng in
      let wire = Frame.encode ~mask frame in
      write_raw t wire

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
      t.closing <- true;
      write_raw t wire)

  let close ?(code = Close_code.normal) ?(reason = "") t =
    let wire = make_close_wire ~code ~reason t in
    if t.closed || t.broken then (
      t.closing <- true;
      t.closed <- true;
      T.close t.u;
      T.return (Ok ()))
    else if t.closing then (
      t.closed <- true;
      T.close t.u;
      T.return (Ok ()))
    else (
      t.closing <- true;
      T.protect
        (fun () ->
          let* r = T.write t.u wire in
          t.closed <- true;
          T.close t.u;
          match r with
          | Ok () -> T.return (Ok ())
          | Error e ->
              t.broken <- true;
              T.return (Error (`Http e)))
        ~finally:(fun () ->
          t.closed <- true;
          T.close t.u))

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
    if should_send then (
      let mask = next_mask ~masked:t.masked_send ~rng:t.rng in
      let wire = Frame.encode_close ~code ~mask () in
      let* _ = T.write t.u wire in
      T.close t.u;
      T.return (Error (err :> error)))
    else (
      T.close t.u;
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
        if should_echo then (
          let mask = next_mask ~masked:t.masked_send ~rng:t.rng in
          let wire =
            match decoded with
            | None -> Frame.encode_close ~mask ()
            | Some (code, _) -> Frame.encode_close ~code ~mask ()
          in
          let* _ = T.write t.u wire in
          T.close t.u;
          T.return (Ok None))
        else (
          T.close t.u;
          T.return (Ok None))

  let stash_bigstring t bs ~off ~len =
    if len > 0 then (
      if Bytes.length t.buf < len then t.buf <- Bytes.create len;
      Bigstringaf.blit_to_bytes bs ~src_off:off t.buf ~dst_off:0 ~len;
      t.pos <- 0;
      t.len <- len)

  let remaining_budget t =
    match t.frag with
    | None -> t.max_message
    | Some (_, b) -> max 0 (t.max_message - Buffer.length b)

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
              t.frag <- Some (kind, b);
              `Continue)
    | Continuation -> (
        match t.frag with
        | None ->
            `Fail
              (`Protocol_error
                 "received continuation frame with no fragmented message")
        | Some (kind, b) ->
            if Buffer.length b + String.length frame.payload > t.max_message
            then `Fail `Message_too_big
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
              else `Continue))

  let receive t =
    if t.reading then invalid_arg "Navette_ws.receive: concurrent receive";
    if t.closed then
      match t.failure with
      | Some err -> T.return (Error (err :> error))
      | None ->
          if t.broken && not t.closing then T.return (Error `Closed)
          else T.return (Ok None)
    else (
      t.reading <- true;
      T.protect
        (fun () ->
          let rec from_buf () =
            if t.pos < t.len then (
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
            | `Send_pong payload -> (
                let mask = next_mask ~masked:t.masked_send ~rng:t.rng in
                let wire =
                  Frame.encode ~mask { fin = true; opcode = Pong; payload }
                in
                let* r = write_raw t wire in
                match r with Ok () -> from_buf () | Error _ as e -> T.return e)
          and from_slice bs ~off ~len =
            let max_data_len = remaining_budget t in
            let consumed, ev =
              Frame.Parser.step_bigstring ~max_data_len t.parser bs ~off ~len
            in
            let next_off = off + consumed in
            let next_len = len - consumed in
            match ev with
            | `Need_input -> read_more ()
            | `Error err -> fail_protocol t err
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
                | `Send_pong payload -> (
                    stash_bigstring t bs ~off:next_off ~len:next_len;
                    let mask = next_mask ~masked:t.masked_send ~rng:t.rng in
                    let wire =
                      Frame.encode ~mask { fin = true; opcode = Pong; payload }
                    in
                    let* r = write_raw t wire in
                    match r with
                    | Ok () -> from_buf ()
                    | Error _ as e -> T.return e))
          and read_more () =
            if t.closed then
              if t.broken && not t.closing then T.return (Error `Closed)
              else T.return (Ok None)
            else
              let* r = T.read_slice t.u in
              match r with
              | Ok (Some slice) ->
                  let off = T.slice_off slice in
                  let len = T.slice_len slice in
                  if len = 0 then read_more ()
                  else from_slice (T.slice_buf slice) ~off ~len
              | Ok None ->
                  t.closed <- true;
                  t.frag <- None;
                  if t.closing then T.return (Ok None)
                  else (
                    t.broken <- true;
                    T.close t.u;
                    T.return (Error `Closed))
              | Error e ->
                  t.closed <- true;
                  t.frag <- None;
                  if t.closing then T.return (Ok None)
                  else (
                    t.broken <- true;
                    T.close t.u;
                    T.return (Error (`Http e)))
          in
          from_buf ())
        ~finally:(fun () -> t.reading <- false))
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
      | `Closed ]

    let error_to_string = function
      | `Handshake msg -> "WebSocket handshake error: " ^ msg
      | ( `Http _ | `Protocol_error _ | `Invalid_utf8 | `Message_too_big
        | `Closed ) as e ->
          Core.base_error_to_string e

    let of_upgraded ?protocol ?max_message ?auto_pong ?on_pong ?rng u =
      Core.create ~mode:`Client ?protocol ~headers:(C.Upgraded.headers u)
        ?max_message ?auto_pong ?on_pong ?rng u

    let connect client ?timeout ?response_timeout ?read_timeout ?(headers = [])
        ?(protocols = []) ?(max_message = default_max_message)
        ?(auto_pong = true) ?on_pong ?(rng = default_rng) url =
      if max_message < 0 then
        invalid_arg
          "Navette_ws.Client.connect: max_message must be non-negative";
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
      let req : C.request =
        { meth = `GET; url; headers = req_headers; body = C.Empty }
      in
      let* r =
        C.upgrade client ?timeout ?response_timeout ?read_timeout
          ~protocol:"websocket" req
      in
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
                  ~headers:(C.Upgraded.headers u) ~max_message ~auto_pong
                  ?on_pong ~rng u
              in
              C.Io.return (Ok (`Connected ws)))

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
      let return = S.Io.return
      let bind = S.Io.bind
      let protect = S.Io.protect
      let http_error_to_string = Httpd.Server.error_to_string
    end

    module Core = Conn (Transport)

    type t = Core.t
    type error = Core.error

    let error_to_string = Core.base_error_to_string

    let of_upgraded ?protocol ?headers ?max_message ?auto_pong ?on_pong u =
      Core.create ~mode:`Server ?protocol ?headers ?max_message ?auto_pong
        ?on_pong u

    let upgrade ?(headers = []) ?(origins = `Same_host) ?select_protocol
        ?(max_message = default_max_message) ?(auto_pong = true) ?on_pong
        (req : S.request) handler =
      if max_message < 0 then
        invalid_arg
          "Navette_ws.Server.upgrade: max_message must be non-negative";
      match
        Hs.check_server_request ~origins ~protocol:req.protocol ~meth:req.meth
          ~headers:req.headers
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
                  ~headers:req.headers ~max_message ~auto_pong ?on_pong u
              in
              S.Io.protect
                (fun () -> handler ws)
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
