(* RFC 6455 section 5 WebSocket frame codec and incremental parser. *)

module Close_code = struct
  let normal = 1000
  let going_away = 1001
  let protocol_error = 1002
  let unsupported_data = 1003
  let invalid_payload = 1007
  let policy_violation = 1008
  let message_too_big = 1009
  let mandatory_extension = 1010
  let internal_error = 1011
  let service_restart = 1012
  let try_again_later = 1013
  let bad_gateway = 1014

  let is_valid_wire c =
    (c >= 1000 && c <= 1003)
    || (c >= 1007 && c <= 1014)
    || (c >= 3000 && c <= 4999)
end

type opcode = Continuation | Text | Binary | Close | Ping | Pong

let is_control = function Close | Ping | Pong -> true | _ -> false

let opcode_to_int = function
  | Continuation -> 0x0
  | Text -> 0x1
  | Binary -> 0x2
  | Close -> 0x8
  | Ping -> 0x9
  | Pong -> 0xA

let opcode_of_int = function
  | 0x0 -> Some Continuation
  | 0x1 -> Some Text
  | 0x2 -> Some Binary
  | 0x8 -> Some Close
  | 0x9 -> Some Ping
  | 0xA -> Some Pong
  | _ -> None

let opcode_to_string = function
  | Continuation -> "continuation"
  | Text -> "text"
  | Binary -> "binary"
  | Close -> "close"
  | Ping -> "ping"
  | Pong -> "pong"

type t = { fin : bool; opcode : opcode; payload : string }
type frame = t

type protocol_error =
  [ `Protocol_error of string | `Invalid_utf8 | `Message_too_big ]

let protocol_error_to_string = function
  | `Protocol_error msg -> "WebSocket protocol error: " ^ msg
  | `Invalid_utf8 -> "WebSocket invalid UTF-8 payload"
  | `Message_too_big -> "WebSocket message too big"

let encode ~mask { fin; opcode; payload } =
  let plen = String.length payload in
  if is_control opcode then (
    if not fin then
      invalid_arg "Navette_ws.Frame.encode: control frames must have FIN=1";
    if plen > 125 then
      invalid_arg
        "Navette_ws.Frame.encode: control frame payload exceeds 125 bytes");
  (match mask with
  | Some k when String.length k <> 4 ->
      invalid_arg "Navette_ws.Frame.encode: masking key must be 4 bytes"
  | _ -> ());
  let len_bytes = if plen <= 125 then 0 else if plen <= 65535 then 2 else 8 in
  let mask_bytes = match mask with Some _ -> 4 | None -> 0 in
  let hdr_len = 2 + len_bytes + mask_bytes in
  let out = Bytes.create (hdr_len + plen) in
  let b0 = (if fin then 0x80 else 0x00) lor opcode_to_int opcode in
  let mask_bit = if mask_bytes > 0 then 0x80 else 0x00 in
  let len7 = if plen <= 125 then plen else if plen <= 65535 then 126 else 127 in
  Bytes.set_uint8 out 0 b0;
  Bytes.set_uint8 out 1 (mask_bit lor len7);
  if len_bytes = 2 then Bytes.set_uint16_be out 2 plen
  else if len_bytes = 8 then Bytes.set_int64_be out 2 (Int64.of_int plen);
  (match mask with
  | None -> Bytes.blit_string payload 0 out hdr_len plen
  | Some k ->
      let mask_off = 2 + len_bytes in
      Bytes.blit_string k 0 out mask_off 4;
      let m0 = Char.code (String.unsafe_get k 0) in
      let m1 = Char.code (String.unsafe_get k 1) in
      let m2 = Char.code (String.unsafe_get k 2) in
      let m3 = Char.code (String.unsafe_get k 3) in
      let i = ref 0 in
      while !i + 4 <= plen do
        let p = !i in
        Bytes.unsafe_set out (hdr_len + p)
          (Char.unsafe_chr (Char.code (String.unsafe_get payload p) lxor m0));
        Bytes.unsafe_set out
          (hdr_len + p + 1)
          (Char.unsafe_chr
             (Char.code (String.unsafe_get payload (p + 1)) lxor m1));
        Bytes.unsafe_set out
          (hdr_len + p + 2)
          (Char.unsafe_chr
             (Char.code (String.unsafe_get payload (p + 2)) lxor m2));
        Bytes.unsafe_set out
          (hdr_len + p + 3)
          (Char.unsafe_chr
             (Char.code (String.unsafe_get payload (p + 3)) lxor m3));
        i := p + 4
      done;
      while !i < plen do
        let p = !i in
        let m = Char.code (String.unsafe_get k (p land 3)) in
        Bytes.unsafe_set out (hdr_len + p)
          (Char.unsafe_chr (Char.code (String.unsafe_get payload p) lxor m));
        incr i
      done);
  Bytes.unsafe_to_string out

let encode_close ?code ?(reason = "") ~mask () =
  let payload =
    match code with
    | None ->
        if reason <> "" then
          invalid_arg
            "Navette_ws.Frame.encode_close: reason requires a status code";
        ""
    | Some c ->
        if not (Close_code.is_valid_wire c) then
          invalid_arg
            (Printf.sprintf
               "Navette_ws.Frame.encode_close: invalid wire close code %d" c);
        if String.length reason > 123 then
          invalid_arg
            "Navette_ws.Frame.encode_close: close reason exceeds 123 bytes";
        if reason <> "" && not (String.is_valid_utf_8 reason) then
          invalid_arg "Navette_ws.Frame.encode_close: close reason is not UTF-8";
        let b = Bytes.create (2 + String.length reason) in
        Bytes.set_uint16_be b 0 c;
        Bytes.blit_string reason 0 b 2 (String.length reason);
        Bytes.unsafe_to_string b
  in
  encode ~mask { fin = true; opcode = Close; payload }

let decode_close_payload payload =
  let len = String.length payload in
  if len = 0 then Ok None
  else if len = 1 then
    Error (`Protocol_error "close frame payload has length 1")
  else if len > 125 then
    Error (`Protocol_error "close frame payload exceeds 125 bytes")
  else
    let code =
      (Char.code (String.unsafe_get payload 0) lsl 8)
      lor Char.code (String.unsafe_get payload 1)
    in
    if not (Close_code.is_valid_wire code) then
      Error
        (`Protocol_error (Printf.sprintf "invalid close status code %d" code))
    else
      let reason = if len = 2 then "" else String.sub payload 2 (len - 2) in
      if reason <> "" && not (String.is_valid_utf_8 reason) then
        Error `Invalid_utf8
      else Ok (Some (code, reason))

module Parser = struct
  type header_phase = Base2 | Ext_len of int | Mask4

  type state =
    | Header of {
        hdr : bytes;
        mutable hdr_pos : int;
        mutable hdr_need : int;
        mutable phase : header_phase;
        mutable fin : bool;
        mutable opcode : opcode;
        mutable masked : bool;
        mutable payload_len : int;
      }
    | Payload of {
        fin : bool;
        opcode : opcode;
        masked : bool;
        m0 : int;
        m1 : int;
        m2 : int;
        m3 : int;
        mutable payload : bytes;
            (* Grows as the payload comes, up to [payload_len]: a header
               alone does not make the parser hold what it declares. *)
        mutable filled : int;
        payload_len : int;
      }
    | Failed of protocol_error

  type parser = { expect_masked : bool; mutable state : state }
  type t = parser

  let fresh_header () =
    Header
      {
        hdr = Bytes.create 14;
        hdr_pos = 0;
        hdr_need = 2;
        phase = Base2;
        fin = true;
        opcode = Continuation;
        masked = false;
        payload_len = 0;
      }

  let create ~mode =
    let expect_masked = match mode with `Server -> true | `Client -> false in
    { expect_masked; state = fresh_header () }

  let reset_header p = p.state <- fresh_header ()

  let fail p err =
    p.state <- Failed err;
    `Error err

  let unmask_range ~m0 ~m1 ~m2 ~m3 buf start len =
    let stop = start + len in
    let i = ref start in
    while !i < stop do
      let idx = !i in
      let m = match idx land 3 with 0 -> m0 | 1 -> m1 | 2 -> m2 | _ -> m3 in
      let b = Char.code (Bytes.unsafe_get buf idx) lxor m in
      Bytes.unsafe_set buf idx (Char.unsafe_chr b);
      incr i
    done

  let initial_payload = 65536

  (* Room for [n] bytes, doubling, but never past the payload's length, so
     that the last buffer is the payload itself. *)
  let reserve payload ~filled ~payload_len n =
    if filled + n <= Bytes.length payload then payload
    else
      let cap = min payload_len (max (filled + n) (2 * Bytes.length payload)) in
      let b = Bytes.create cap in
      Bytes.blit payload 0 b 0 filled;
      b

  let finalize_header p ~fin ~opcode ~masked ~mask_off hdr ~payload_len =
    if payload_len = 0 then (
      reset_header p;
      `Frame { fin; opcode; payload = "" })
    else
      let m0, m1, m2, m3 =
        if masked then
          ( Bytes.get_uint8 hdr mask_off,
            Bytes.get_uint8 hdr (mask_off + 1),
            Bytes.get_uint8 hdr (mask_off + 2),
            Bytes.get_uint8 hdr (mask_off + 3) )
        else (0, 0, 0, 0)
      in
      p.state <-
        Payload
          {
            fin;
            opcode;
            masked;
            m0;
            m1;
            m2;
            m3;
            payload = Bytes.create (min payload_len initial_payload);
            filled = 0;
            payload_len;
          };
      `Continue

  let step_generic ~blit_to_bytes ~max_data_len p src ~off ~len =
    if off < 0 || len < 0 then
      invalid_arg "Navette_ws.Frame.Parser: negative offset or length";
    if max_data_len < 0 then
      invalid_arg "Navette_ws.Frame.Parser: negative max_data_len";
    let cap_int = min max_data_len Sys.max_string_length in
    let cap_i64 = Int64.of_int cap_int in
    let pos = ref off in
    let rem = ref len in
    let rec loop () =
      match p.state with
      | Failed err -> (!pos - off, `Error err)
      | Header h -> (
          if !rem = 0 then (!pos - off, `Need_input)
          else
            let want = h.hdr_need - h.hdr_pos in
            let take = min want !rem in
            blit_to_bytes src !pos h.hdr h.hdr_pos take;
            h.hdr_pos <- h.hdr_pos + take;
            pos := !pos + take;
            rem := !rem - take;
            if h.hdr_pos < h.hdr_need then (!pos - off, `Need_input)
            else
              match h.phase with
              | Base2 -> (
                  let b0 = Bytes.get_uint8 h.hdr 0 in
                  let b1 = Bytes.get_uint8 h.hdr 1 in
                  if b0 land 0x70 <> 0 then
                    (!pos - off, fail p (`Protocol_error "reserved RSV bit set"))
                  else
                    match opcode_of_int (b0 land 0x0f) with
                    | None ->
                        ( !pos - off,
                          fail p
                            (`Protocol_error
                               (Printf.sprintf "reserved opcode 0x%x"
                                  (b0 land 0x0f))) )
                    | Some opcode ->
                        let fin = b0 land 0x80 <> 0 in
                        let masked = b1 land 0x80 <> 0 in
                        let len7 = b1 land 0x7f in
                        if masked <> p.expect_masked then
                          let msg =
                            if p.expect_masked then "client frame is not masked"
                            else "server frame is masked"
                          in
                          (!pos - off, fail p (`Protocol_error msg))
                        else if is_control opcode && not fin then
                          ( !pos - off,
                            fail p (`Protocol_error "fragmented control frame")
                          )
                        else if is_control opcode && len7 > 125 then
                          ( !pos - off,
                            fail p
                              (`Protocol_error
                                 "control frame payload exceeds 125 bytes") )
                        else (
                          h.fin <- fin;
                          h.opcode <- opcode;
                          h.masked <- masked;
                          if len7 <= 125 then
                            if (not (is_control opcode)) && len7 > cap_int then
                              (!pos - off, fail p `Message_too_big)
                            else (
                              h.payload_len <- len7;
                              if masked then (
                                h.phase <- Mask4;
                                h.hdr_need <- 6;
                                loop ())
                              else
                                match
                                  finalize_header p ~fin ~opcode ~masked:false
                                    ~mask_off:2 h.hdr ~payload_len:len7
                                with
                                | `Frame f -> (!pos - off, `Frame f)
                                | `Continue -> loop ())
                          else if len7 = 126 then (
                            h.phase <- Ext_len 2;
                            h.hdr_need <- 4;
                            loop ())
                          else (
                            h.phase <- Ext_len 8;
                            h.hdr_need <- 10;
                            loop ())))
              | Ext_len n -> (
                  let len_res =
                    if n = 2 then
                      let v = Bytes.get_uint16_be h.hdr 2 in
                      if v < 126 then
                        Error
                          (`Protocol_error
                             "non-minimal 16-bit payload length")
                      else if v > cap_int then Error `Message_too_big
                      else Ok v
                    else if Bytes.get_uint8 h.hdr 2 land 0x80 <> 0 then
                      Error
                        (`Protocol_error
                           "64-bit payload length has most significant bit set")
                    else
                      let v64 = Bytes.get_int64_be h.hdr 2 in
                      if v64 < 0L then
                        Error (`Protocol_error "negative 64-bit payload length")
                      else if v64 < 65536L then
                        Error
                          (`Protocol_error
                             "non-minimal 64-bit payload length")
                      else if v64 > cap_i64 then Error `Message_too_big
                      else Ok (Int64.to_int v64)
                  in
                  match len_res with
                  | Error err -> (!pos - off, fail p err)
                  | Ok plen -> (
                      h.payload_len <- plen;
                      if h.masked then (
                        h.phase <- Mask4;
                        h.hdr_need <- 2 + n + 4;
                        loop ())
                      else
                        match
                          finalize_header p ~fin:h.fin ~opcode:h.opcode
                            ~masked:false ~mask_off:(2 + n) h.hdr
                            ~payload_len:plen
                        with
                        | `Frame f -> (!pos - off, `Frame f)
                        | `Continue -> loop ()))
              | Mask4 -> (
                  let mask_off = h.hdr_need - 4 in
                  match
                    finalize_header p ~fin:h.fin ~opcode:h.opcode ~masked:true
                      ~mask_off h.hdr ~payload_len:h.payload_len
                  with
                  | `Frame f -> (!pos - off, `Frame f)
                  | `Continue -> loop ()))
      | Payload pl ->
          if !rem = 0 then (!pos - off, `Need_input)
          else
            let want = pl.payload_len - pl.filled in
            let take = min want !rem in
            let start = pl.filled in
            pl.payload <-
              reserve pl.payload ~filled:start ~payload_len:pl.payload_len take;
            blit_to_bytes src !pos pl.payload start take;
            if pl.masked then
              unmask_range ~m0:pl.m0 ~m1:pl.m1 ~m2:pl.m2 ~m3:pl.m3 pl.payload
                start take;
            pl.filled <- start + take;
            pos := !pos + take;
            rem := !rem - take;
            if pl.filled < pl.payload_len then (!pos - off, `Need_input)
            else
              let frame =
                {
                  fin = pl.fin;
                  opcode = pl.opcode;
                  payload = Bytes.unsafe_to_string pl.payload;
                }
              in
              reset_header p;
              (!pos - off, `Frame frame)
    in
    loop ()

  let step_bigstring ?(max_data_len = 16 * 1024 * 1024) p bs ~off ~len =
    let n = Bigstringaf.length bs in
    if off < 0 || len < 0 || off > n || len > n - off then
      invalid_arg "Navette_ws.Frame.Parser.step_bigstring: bounds";
    let blit_bs src src_off dst dst_off len =
      Bigstringaf.blit_to_bytes src ~src_off dst ~dst_off ~len
    in
    step_generic ~blit_to_bytes:blit_bs ~max_data_len p bs ~off ~len

  let step_bytes ?(max_data_len = 16 * 1024 * 1024) p b ~off ~len =
    let n = Bytes.length b in
    if off < 0 || len < 0 || off > n || len > n - off then
      invalid_arg "Navette_ws.Frame.Parser.step_bytes: bounds";
    step_generic ~blit_to_bytes:Bytes.blit ~max_data_len p b ~off ~len

  let step_string ?(max_data_len = 16 * 1024 * 1024) p s ~off ~len =
    let n = String.length s in
    if off < 0 || len < 0 || off > n || len > n - off then
      invalid_arg "Navette_ws.Frame.Parser.step_string: bounds";
    step_generic ~blit_to_bytes:Bytes.blit_string ~max_data_len p s ~off ~len
end
