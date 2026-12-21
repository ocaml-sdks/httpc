(*----------------------------------------------------------------------------
  Copyright (c) 2016 Inhabited Type LLC.

  All rights reserved.

  Redistribution and use in source and binary forms, with or without
  modification, are permitted provided that the following conditions are met:

  1. Redistributions of source code must retain the above copyright notice, this
  list of conditions and the following disclaimer.

  2. Redistributions in binary form must reproduce the above copyright notice,
  this list of conditions and the following disclaimer in the documentation
  and/or other materials provided with the distribution.

  3. Neither the name of the author nor the names of his contributors may be
  used to endorse or promote products derived from this software without
  specific prior written permission.

  THIS SOFTWARE IS PROVIDED BY THE CONTRIBUTORS ``AS IS'' AND ANY EXPRESS OR
  IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF
  MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO
  EVENT SHALL THE AUTHORS OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
  INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
  LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR
  PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
  LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING
  NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE,
  EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
  ----------------------------------------------------------------------------*)

include Angstrom

module P = struct
  let is_space = function ' ' | '\t' -> true | _ -> false
  let is_cr = function '\r' -> true | _ -> false

  (* From RFC9110§5.5: "Field values containing CR, LF, or NUL characters are
   * invalid and dangerous". A field line ends at the first: a bare CR or LF,
   * or a NUL, then fails the [eol] that follows. *)
  let is_field_line_end = function '\r' | '\n' | '\000' -> true | _ -> false

  let is_hex = function
    | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
    | _ -> false

  let is_digit = function '0' .. '9' -> true | _ -> false

  (* VCHAR and obs-text, from RFC5234 and RFC9110§5.5: neither space nor
   * control character. *)
  let is_vchar_or_obs_text = function
    | '\033' .. '\126' | '\128' .. '\255' -> true
    | _ -> false

  (* From RFC9112§4:
   *   reason-phrase  = 1*( HTAB / SP / VCHAR / obs-text ) *)
  let is_reason_phrase_char = function
    | '\t' | ' ' -> true
    | c -> is_vchar_or_obs_text c

  let is_separator = function
    | ')' | '(' | '<' | '>' | '@' | ',' | ';' | ':' | '\\' | '"' | '/' | '['
    | ']' | '?' | '=' | '{' | '}' | ' ' | '\t' ->
      true
    | _ -> false

  (* From RFC9110§5.6.2:
   *   tchar = "!" / "#" / "$" / "%" / "&" / "'" / "*" / "+" / "-" / "." /
   *           "^" / "_" / "`" / "|" / "~" / DIGIT / ALPHA *)
  let is_token = function
    | '\000' .. '\032'
    | '\127' .. '\255'
    | ')' | '(' | '<' | '>' | '@' | ',' | ';' | ':' | '\\' | '"' | '/' | '['
    | ']' | '?' | '=' | '{' | '}' ->
      false
    | _ -> true
end

let unit = return ()
let token = take_while1 P.is_token
let spaces = skip_while P.is_space

let digit =
  satisfy P.is_digit >>| function
  | '0' -> 0
  | '1' -> 1
  | '2' -> 2
  | '3' -> 3
  | '4' -> 4
  | '5' -> 5
  | '6' -> 6
  | '7' -> 7
  | '8' -> 8
  | '9' -> 9
  | _ -> assert false

let eol = string "\r\n" <?> "eol"

let hex str =
  (* Int64.of_string reads hexadecimal numbers up to 2^64 - 1, those from 2^63
   * as negative numbers. *)
  match Int64.of_string ("0x" ^ str) with
  | n when Int64.compare n 0L >= 0 -> return n
  | _ | (exception _) -> fail "hex"

let skip_line = take_till P.is_field_line_end *> eol

(* Removes OWS, which is SP and HTAB, from both ends; String.trim removes LF,
 * FF and CR too. *)
let trim_ows s =
  let len = String.length s in
  let i = ref 0
  and j = ref len in
  while !i < len && P.is_space s.[!i] do
    incr i
  done;
  while !j > !i && P.is_space s.[!j - 1] do
    decr j
  done;
  if !i = 0 && !j = len then s else String.sub s !i (!j - !i)

let version =
  string "HTTP/"
  *> lift2
       (fun major minor -> { Version.major; minor })
       (digit <* char '.')
       digit

let header ~obs_fold =
  (* From RFC7230§3.2.4:

     "No whitespace is allowed between the header field-name and colon. In the
     past, differences in the handling of such whitespace have led to security
     vulnerabilities in request routing and response handling. A server MUST
     reject any received request message that contains whitespace between a
     header field-name and colon with a response code of 400 (Bad Request). A
     proxy MUST remove any such whitespace from a response message before
     forwarding the message downstream."

     This can be detected by checking the message and marks in a parse failure,
     which should look like this when serialized "... > header > :".

     From RFC9112§5.2:

     obs-fold = OWS CRLF RWS

     "A server that receives an obs-fold in a request message that is not within
     a "message/http" container MUST either reject the message by sending a 400
     (Bad Request), preferably with a representation explaining that obsolete
     line folding is unacceptable, or replace each received obs-fold with one or
     more SP octets prior to interpreting the field value or forwarding the
     message downstream. [...] A user agent that receives an obs-fold in a
     response message that is not within a "message/http" container MUST replace
     each received obs-fold with one or more SP octets prior to interpreting the
     field value."

     [obs_fold] says which: [`Reject] fails, [`Unfold] joins the lines with a
     space. *)
  let rec continuations acc =
    peek_char_fail >>= function
    | ' ' | '\t' ->
      (match obs_fold with
      | `Reject -> fail "obs-fold"
      | `Unfold ->
        spaces *> take_till P.is_field_line_end <* eol <* commit >>= fun line ->
        continuations (trim_ows line :: acc))
    | _ -> return acc
  in
  let field_line =
    lift2
      (fun key value -> key, value)
      (token <* char ':' <* spaces)
      (take_till P.is_field_line_end <* eol >>| trim_ows)
    <* commit
  in
  field_line
  >>= (fun (key, value) ->
  continuations [] >>| function
  | [] -> key, value
  | lines ->
    let lines = List.filter (fun s -> s <> "") (value :: List.rev lines) in
    key, String.concat " " lines)
  <?> "header"

let headers ~obs_fold =
  let cons x xs = x :: xs in
  let header = header ~obs_fold in
  fix (fun headers ->
    let _emp = return [] in
    let _rec = lift2 cons header headers in
    peek_char_fail >>= function '\r' -> _emp | _ -> _rec)
  >>| Headers.of_list

let request =
  (* Neither the method nor the request-target holds a space or a control
   * character: a reader that took a bare LF for the end of the line would see
   * a different request. *)
  let meth = take_while P.is_vchar_or_obs_text >>| Method.of_string in
  lift4
    (fun meth target version headers ->
       Request.create ~version ~headers meth target)
    (meth <* char ' ')
    (take_while P.is_vchar_or_obs_text <* char ' ')
    (version <* eol <* commit)
    (* A server may reject obs-fold or unfold it: rejecting is simpler, and
     * leaves no room for a reader before httpun to see another value. *)
    (headers ~obs_fold:`Reject <* eol)

let response =
  let status =
    (* From RFC9112§4:
     *   status-code    = 3DIGIT
     *
     * Status.of_string raises on fewer digits, and below 100. *)
    take_while P.is_digit >>= fun str ->
    if String.length str = 0
    then fail "status-code empty"
    else if String.length str > 3
    then fail (Printf.sprintf "status-code too long: %S" str)
    else if String.length str < 3
    then fail (Printf.sprintf "status-code too short: %S" str)
    else if str.[0] = '0'
    then fail (Printf.sprintf "status-code below 100: %S" str)
    else return (Status.of_string str)
  in
  lift4
    (fun version status reason headers ->
       Response.create ~reason ~version ~headers status)
    (version <* char ' ')
    (status <* char ' ')
    (* A bare LF, or another control character but HTAB, is an error: a reader
     * that took the LF for the end of the line would see a field line where
     * this one saw a reason phrase. *)
    (take_while P.is_reason_phrase_char <* eol <* commit)
    (headers ~obs_fold:`Unfold <* eol)

let finish body =
  Body.Reader.close body;
  commit

(* From RFC9112§7.1.2:
 *   trailer-section = *( field-line CRLF )
 *
 * The section, after the last chunk, ends with an empty line. Its lines are
 * read up to their CRLF and committed one by one, within
 * [max_trailer_section] bytes in all, so that a peer can't make the section
 * take more memory, nor keep the body going for ever without sending any of
 * it. Each line goes on to [headers], which parses the section as it comes: a
 * trailer field follows the rules of a header field, and a line that is not
 * one fails at once. *)
let max_trailer_section = 0x10000

let trailers ~obs_fold =
  (* A line, up to its CRLF, within [budget] bytes: the line and the budget
   * left. It ends at the CRLF, without looking further, so that the section's
   * end is read as soon as it comes. *)
  let read_line budget =
    let rec go acc budget =
      scan budget (fun n c -> if n = 0 || c = '\r' then None else Some (n - 1))
      >>= fun (s, budget) ->
      peek_char >>= function
      | None -> fail "expected more from trailer section"
      | Some _ when budget < 2 -> fail "trailer section too large"
      | Some _ ->
        char '\r' *> peek_char_fail >>= fun c ->
        if c = '\n'
        then
          advance 1 >>| fun () ->
          String.concat "" (List.rev ("\r\n" :: s :: acc)), budget - 2
        else go ("\r" :: s :: acc) (budget - 1)
    in
    go [] budget
  in
  (* [state], the parse of the section so far, takes [line]. *)
  let rec next state (line, budget) =
    if line = "\r\n"
    then
      match Buffered.feed (Buffered.feed state (`String line)) `Eof with
      | Buffered.Done (_, trailers) -> return trailers
      | Buffered.Fail (_, marks, msg) -> fail_with marks msg
      | Buffered.Partial _ -> assert false
    else
      match Buffered.feed state (`String line) with
      | Buffered.Partial _ as state -> read_line budget <* commit >>= next state
      | Buffered.Fail (_, marks, msg) -> fail_with marks msg
      | Buffered.Done _ -> assert false
  and fail_with marks msg =
    List.fold_right (fun mark p -> p <?> mark) marks (fail msg)
  in
  read_line max_trailer_section
  <* commit
  >>= ( function
   | "\r\n", _ -> return Headers.empty
   | first ->
     next
       (Buffered.parse ~initial_buffer_size:256 (headers ~obs_fold <* eol))
       first )
  <?> "trailers"

let schedule_size body n =
  let faraday = Body.Reader.unsafe_faraday body in
  (* XXX(seliopou): performance regression due to switching to a single output *
     format in Farady. Once a specialized operation is exposed to avoid the *
     intemediate copy, this should be back to the original performance. *)
  (if Faraday.is_closed faraday
   then advance n
   else take_bigstring n >>| fun s -> Faraday.schedule_bigstring faraday s)
  *> commit

let body ~obs_fold ~encoding body =
  let rec fixed n ~unexpected =
    if n = 0L
    then unit
    else
      at_end_of_input >>= function
      | true -> commit *> fail unexpected
      | false ->
        available >>= fun m ->
        let m' = Int64.(min (of_int m) n) in
        let n' = Int64.sub n m' in
        schedule_size body (Int64.to_int m') >>= fun () -> fixed n' ~unexpected
  in
  match encoding with
  | `Fixed n ->
    fixed n ~unexpected:"expected more from fixed body" >>= fun () ->
    finish body
  | `Chunked ->
    (* From RFC9112§7.1:
     *   chunked-body   = *chunk
     *                    last-chunk
     *                    trailer-section
     *                    CRLF
     *   chunk          = chunk-size [ chunk-ext ] CRLF
     *                    chunk-data CRLF
     *   last-chunk     = 1*("0") [ chunk-ext ] CRLF
     *
     * From RFC9112§7.1.1:
     *   chunk-ext      = *( BWS ";" BWS chunk-ext-name
     *                       [ BWS "=" BWS chunk-ext-val ] )
     *
     * The httpun API has no way of exposing chunk extensions to the user: the
     * parser skips them, up to [max_chunk_ext] bytes per chunk, so that a peer
     * can't keep the body going without sending any of it. *)
    let max_chunk_ext = 1024 in
    let chunk_ext =
      skip_while P.is_space *> peek_char >>= function
      | Some ';' ->
        (* Not [option]: it would take the failure below for an absent
         * extension. *)
        scan_state 0 (fun n c ->
          match c with
          | '\r' | '\n' -> None
          | _ -> if n > max_chunk_ext then None else Some (n + 1))
        >>= fun n ->
        if n > max_chunk_ext then fail "chunk extension too long" else unit
      | _ -> unit
    in
    fix (fun p ->
      let _hex =
        take_while1 P.is_hex
        >>= (fun size -> hex size)
        (* swallows chunk-ext, if present, and CRLF *)
        <* chunk_ext
        <* eol *> commit
      in
      _hex >>= fun size ->
      if size = 0L
      then (
        trailers ~obs_fold >>= fun trailers ->
        Body.Reader.set_trailers body trailers;
        finish body)
      else fixed size ~unexpected:"expected more from body chunk" *> eol *> p)
  | `Close_delimited ->
    fix (fun p ->
      let _rec = (available >>= fun n -> schedule_size body n) *> p in
      at_end_of_input >>= function true -> finish body | false -> _rec)

module Reader = struct
  module AU = Angstrom.Unbuffered

  type request_error =
    [ `Bad_request of Request.t
    | `Parse of string list * string
    ]

  type response_error =
    [ `Invalid_response_body_length of Response.t
    | `Parse of string list * string
    ]

  type 'error parse_state =
    | Done
    | Fail of 'error
    | Fixed_body of
        { body : Body.Reader.t
        ; mutable remaining : int64
        }
    | Partial of
        (Bigstringaf.t
         -> off:int
         -> len:int
         -> AU.more
         -> (unit, 'error) result AU.state)

  type 'error t =
    { parser : (unit, 'error) result Angstrom.t
    ; fast_start : Bigstringaf.t -> off:int -> len:int -> int
      (* Direct Bigstringaf.t fast path when [parse_state = Done]; returns
         consumed bytes (>= 0) on a complete valid head (and complete fixed body
         if any), or -1 to fall back to [parser]. *)
    ; mutable parse_state : 'error parse_state
      (* The state of the parse for the current request *)
    ; stop_between_messages : bool
      (* Whether a read ends at the end of a message: see
       * [Config.stop_between_requests]. *)
    ; mutable closed : bool
      (* Whether the input source has left the building, indicating that no *
         further input will be received. *)
    ; mutable wakeup : Optional_thunk.t
    }

  type request = request_error t
  type response = response_error t

  let no_fast_start _ ~off:_ ~len:_ = -1

  let create
        ?(fast_start = no_fast_start)
        ?(stop_between_messages = false)
        parser
    =
    { parser
    ; fast_start
    ; stop_between_messages
    ; parse_state = Done
    ; closed = false
    ; wakeup = Optional_thunk.none
    }

  let v1_1 = { Version.major = 1; minor = 1 }
  let v1_0 = { Version.major = 1; minor = 0 }

  let fast_version bs ~pos ~limit =
    if
      pos + 8 <= limit
      && Bigstringaf.unsafe_get bs pos = 'H'
      && Bigstringaf.unsafe_get bs (pos + 1) = 'T'
      && Bigstringaf.unsafe_get bs (pos + 2) = 'T'
      && Bigstringaf.unsafe_get bs (pos + 3) = 'P'
      && Bigstringaf.unsafe_get bs (pos + 4) = '/'
      && Bigstringaf.unsafe_get bs (pos + 6) = '.'
    then
      let d1 = Bigstringaf.unsafe_get bs (pos + 5) in
      let d2 = Bigstringaf.unsafe_get bs (pos + 7) in
      if P.is_digit d1 && P.is_digit d2
      then
        let major = Char.code d1 - 48 in
        let minor = Char.code d2 - 48 in
        let v =
          if major = 1 && minor = 1
          then v1_1
          else if major = 1 && minor = 0
          then v1_0
          else { Version.major; minor }
        in
        Some (v, pos + 8)
      else None
    else None

  let fast_method bs ~off ~len =
    match len with
    | 3
      when Bigstringaf.unsafe_get bs off = 'G'
           && Bigstringaf.unsafe_get bs (off + 1) = 'E'
           && Bigstringaf.unsafe_get bs (off + 2) = 'T' ->
      `GET
    | 3
      when Bigstringaf.unsafe_get bs off = 'P'
           && Bigstringaf.unsafe_get bs (off + 1) = 'U'
           && Bigstringaf.unsafe_get bs (off + 2) = 'T' ->
      `PUT
    | 4
      when Bigstringaf.unsafe_get bs off = 'P'
           && Bigstringaf.unsafe_get bs (off + 1) = 'O'
           && Bigstringaf.unsafe_get bs (off + 2) = 'S'
           && Bigstringaf.unsafe_get bs (off + 3) = 'T' ->
      `POST
    | 4
      when Bigstringaf.unsafe_get bs off = 'H'
           && Bigstringaf.unsafe_get bs (off + 1) = 'E'
           && Bigstringaf.unsafe_get bs (off + 2) = 'A'
           && Bigstringaf.unsafe_get bs (off + 3) = 'D' ->
      `HEAD
    | 6
      when Bigstringaf.unsafe_get bs off = 'D'
           && Bigstringaf.unsafe_get bs (off + 1) = 'E'
           && Bigstringaf.unsafe_get bs (off + 2) = 'L'
           && Bigstringaf.unsafe_get bs (off + 3) = 'E'
           && Bigstringaf.unsafe_get bs (off + 4) = 'T'
           && Bigstringaf.unsafe_get bs (off + 5) = 'E' ->
      `DELETE
    | _ -> Method.of_string (Bigstringaf.substring bs ~off ~len)

  let fast_headers bs ~pos ~limit =
    let rec loop pos acc =
      if pos + 1 >= limit
      then None
      else if Bigstringaf.unsafe_get bs pos = '\r'
      then
        if Bigstringaf.unsafe_get bs (pos + 1) = '\n'
        then Some (Headers.of_rev_list acc, pos + 2)
        else None
      else
        let name_start = pos in
        let p = ref pos in
        while !p < limit && P.is_token (Bigstringaf.unsafe_get bs !p) do
          incr p
        done;
        let name_end = !p in
        if
          name_end = name_start
          || name_end >= limit
          || Bigstringaf.unsafe_get bs name_end <> ':'
        then None
        else
          let p = ref (name_end + 1) in
          while !p < limit && P.is_space (Bigstringaf.unsafe_get bs !p) do
            incr p
          done;
          let val_start = !p in
          while
            !p < limit
            && not (P.is_field_line_end (Bigstringaf.unsafe_get bs !p))
          do
            incr p
          done;
          let line_end = !p in
          if
            line_end + 1 >= limit
            || Bigstringaf.unsafe_get bs line_end <> '\r'
            || Bigstringaf.unsafe_get bs (line_end + 1) <> '\n'
          then None
          else
            let next_pos = line_end + 2 in
            (* Bail out to Angstrom if the next line is an obs-fold
               continuation. *)
            if
              next_pos < limit
              && P.is_space (Bigstringaf.unsafe_get bs next_pos)
            then None
            else
              let ve = ref line_end in
              while
                !ve > val_start
                && P.is_space (Bigstringaf.unsafe_get bs (!ve - 1))
              do
                decr ve
              done;
              let name =
                Bigstringaf.substring
                  bs
                  ~off:name_start
                  ~len:(name_end - name_start)
              in
              let value =
                Bigstringaf.substring bs ~off:val_start ~len:(!ve - val_start)
              in
              loop next_pos ((name, value) :: acc)
    in
    loop pos []

  let ok = return (Ok ())
  let is_closed t = t.closed

  let on_wakeup t k =
    if is_closed t
    then failwith "on_wakeup on closed reader"
    else if Optional_thunk.is_some t.wakeup
    then failwith "on_wakeup: only one callback can be registered at a time"
    else t.wakeup <- Optional_thunk.some k

  let wakeup t =
    let f = t.wakeup in
    t.wakeup <- Optional_thunk.none;
    Optional_thunk.call_if_some f

  let request ?stop_between_messages handler =
    let rec parser t handler =
      request <* commit >>= fun request ->
      match Request.validate_headers request with
      | `Error `Bad_request -> return (Error (`Bad_request request))
      | `Ok ->
        (match Request.body_length request with
        | `Error `Bad_request -> return (Error (`Bad_request request))
        | `Fixed 0L ->
          handler request (Body.Reader.create_empty ());
          ok
        | (`Fixed _ | `Chunked) as encoding ->
          let request_body =
            Body.Reader.create
              Bigstringaf.empty
              ~when_ready_to_read:
                (Optional_thunk.some (fun () -> wakeup (Lazy.force t)))
          in
          handler request request_body;
          body ~obs_fold:`Reject ~encoding request_body *> ok)
    and fast_start t bs ~off ~len =
      let limit = off + len in
      let p = ref off in
      while
        !p < limit && P.is_vchar_or_obs_text (Bigstringaf.unsafe_get bs !p)
      do
        incr p
      done;
      let meth_end = !p in
      if
        meth_end = off
        || meth_end >= limit
        || Bigstringaf.unsafe_get bs meth_end <> ' '
      then -1
      else
        let target_start = meth_end + 1 in
        p := target_start;
        while
          !p < limit && P.is_vchar_or_obs_text (Bigstringaf.unsafe_get bs !p)
        do
          incr p
        done;
        let target_end = !p in
        if
          target_end = target_start
          || target_end >= limit
          || Bigstringaf.unsafe_get bs target_end <> ' '
        then -1
        else
          match fast_version bs ~pos:(target_end + 1) ~limit with
          | None -> -1
          | Some (version, v_end) ->
            if
              v_end + 1 >= limit
              || Bigstringaf.unsafe_get bs v_end <> '\r'
              || Bigstringaf.unsafe_get bs (v_end + 1) <> '\n'
            then -1
            else (
              match fast_headers bs ~pos:(v_end + 2) ~limit with
              | None -> -1
              | Some (headers, body_off) ->
                let meth = fast_method bs ~off ~len:(meth_end - off) in
                let target =
                  Bigstringaf.substring
                    bs
                    ~off:target_start
                    ~len:(target_end - target_start)
                in
                let req = Request.create ~version ~headers meth target in
                (match Request.validate_headers req with
                | `Error _ -> -1
                | `Ok ->
                  (match Request.body_length req with
                  | `Fixed 0L ->
                    handler req (Body.Reader.create_empty ());
                    body_off - off
                  | `Fixed n when n > 0L ->
                    let request_body =
                      Body.Reader.create
                        Bigstringaf.empty
                        ~when_ready_to_read:
                          (Optional_thunk.some (fun () -> wakeup (Lazy.force t)))
                    in
                    handler req request_body;
                    let reader = Lazy.force t in
                    if reader.closed
                    then body_off - off
                    else
                      let avail = limit - body_off in
                      let take =
                        Int64.to_int (Int64.min n (Int64.of_int avail))
                      in
                      if take > 0
                      then
                        Body.Reader.write_from_input
                          request_body
                          bs
                          ~off:body_off
                          ~len:take;
                      let rem = Int64.sub n (Int64.of_int take) in
                      if rem = 0L
                      then Body.Reader.close request_body
                      else
                        reader.parse_state <-
                          Fixed_body { body = request_body; remaining = rem };
                      body_off + take - off
                  | `Fixed _ | `Chunked | `Error _ -> -1)))
    and t =
      lazy
        (create
           ?stop_between_messages
           ~fast_start:(fun bs ~off ~len -> fast_start t bs ~off ~len)
           (parser t handler))
    in
    Lazy.force t

  let response request_queue =
    let parser t request_queue =
      (* The request that the response answers is known once its first byte
       * comes. *)
      peek_char >>= fun _ ->
      let exception Local of Respd.t in
      match
        Queue.iter
          (fun respd ->
             if respd.Respd.state = Awaiting_response then raise (Local respd))
          request_queue
      with
      | () ->
        (* Bytes that no request awaits: the server sent more than the
         * responses to the requests, or sent them before the request. They
         * are not parsed, and the connection ends. This is not an error of
         * the responses already read, which are complete, whatever the bytes
         * are. *)
        (Lazy.force t).closed <- true;
        ok
      | exception Local respd ->
        response <* commit >>= fun response ->
        let request = Respd.request respd in
        let proxy = false in
        (match Response.body_length ~request_method:request.meth response with
        | `Error `Bad_gateway ->
          assert (not proxy);
          assert false
        | `Error `Internal_server_error ->
          return (Error (`Invalid_response_body_length response))
        | `Fixed 0L ->
          respd.response_handler response (Body.Reader.create_empty ());
          ok
        | (`Fixed _ | `Chunked | `Close_delimited) as encoding ->
          (* We do not trust the length provided in the [`Fixed] case, as the
             client could DOS easily. *)
          let response_body =
            Body.Reader.create
              Bigstringaf.empty
              ~when_ready_to_read:
                (Optional_thunk.some (fun () -> wakeup (Lazy.force t)))
          in
          respd.response_handler response response_body;
          body ~obs_fold:`Unfold ~encoding response_body *> ok)
    in
    let fast_start t bs ~off ~len =
      let exception Local of Respd.t in
      match
        Queue.iter
          (fun respd ->
             if respd.Respd.state = Awaiting_response then raise (Local respd))
          request_queue
      with
      | () -> -1
      | exception Local respd ->
        let limit = off + len in
        (match fast_version bs ~pos:off ~limit with
        | None -> -1
        | Some (version, v_end) ->
          if v_end + 5 >= limit || Bigstringaf.unsafe_get bs v_end <> ' '
          then -1
          else
            let d0 = Bigstringaf.unsafe_get bs (v_end + 1) in
            let d1 = Bigstringaf.unsafe_get bs (v_end + 2) in
            let d2 = Bigstringaf.unsafe_get bs (v_end + 3) in
            if
              not
                (P.is_digit d0
                && P.is_digit d1
                && P.is_digit d2
                && d0 <> '0'
                && d0 <> '1'
                && Bigstringaf.unsafe_get bs (v_end + 4) = ' ')
            then -1
            else
              let reason_start = v_end + 5 in
              let p = ref reason_start in
              while
                !p < limit
                && P.is_reason_phrase_char (Bigstringaf.unsafe_get bs !p)
              do
                incr p
              done;
              let reason_end = !p in
              if
                reason_end + 1 >= limit
                || Bigstringaf.unsafe_get bs reason_end <> '\r'
                || Bigstringaf.unsafe_get bs (reason_end + 1) <> '\n'
              then -1
              else (
                match fast_headers bs ~pos:(reason_end + 2) ~limit with
                | None -> -1
                | Some (headers, body_off) ->
                  let code =
                    ((Char.code d0 - 48) * 100)
                    + ((Char.code d1 - 48) * 10)
                    + (Char.code d2 - 48)
                  in
                  let status = Status.of_code code in
                  let reason_len = reason_end - reason_start in
                  let reason =
                    if
                      reason_len = 2
                      && Bigstringaf.unsafe_get bs reason_start = 'O'
                      && Bigstringaf.unsafe_get bs (reason_start + 1) = 'K'
                    then "OK"
                    else
                      Bigstringaf.substring bs ~off:reason_start ~len:reason_len
                  in
                  let resp = Response.create ~reason ~version ~headers status in
                  let request = Respd.request respd in
                  (match
                     Response.body_length ~request_method:request.meth resp
                   with
                  | `Fixed 0L ->
                    respd.response_handler resp (Body.Reader.create_empty ());
                    body_off - off
                  | `Fixed n when n > 0L ->
                    let response_body =
                      Body.Reader.create
                        Bigstringaf.empty
                        ~when_ready_to_read:
                          (Optional_thunk.some (fun () -> wakeup (Lazy.force t)))
                    in
                    respd.response_handler resp response_body;
                    let reader = Lazy.force t in
                    if reader.closed
                    then body_off - off
                    else
                      let avail = limit - body_off in
                      let take =
                        Int64.to_int (Int64.min n (Int64.of_int avail))
                      in
                      if take > 0
                      then
                        Body.Reader.write_from_input
                          response_body
                          bs
                          ~off:body_off
                          ~len:take;
                      let rem = Int64.sub n (Int64.of_int take) in
                      if rem = 0L
                      then Body.Reader.close response_body
                      else
                        reader.parse_state <-
                          Fixed_body { body = response_body; remaining = rem };
                      body_off + take - off
                  | `Fixed _ | `Chunked | `Close_delimited | `Error _ -> -1)))
    in
    let rec t =
      lazy
        (create
           ~fast_start:(fun bs ~off ~len -> fast_start t bs ~off ~len)
           (parser t request_queue))
    in
    Lazy.force t

  let transition t state =
    match state with
    | AU.Done (consumed, Ok ()) ->
      t.parse_state <- Done;
      consumed
    | AU.Done (consumed, Error error) ->
      t.parse_state <- Fail error;
      consumed
    | AU.Fail (consumed, marks, msg) ->
      t.parse_state <- Fail (`Parse (marks, msg));
      consumed
    | AU.Partial { committed; continue } ->
      t.parse_state <- Partial continue;
      committed

  and start t state =
    match state with
    | AU.Done _ -> failwith "httpun.Parse.unable to start parser"
    | AU.Fail (0, marks, msg) -> t.parse_state <- Fail (`Parse (marks, msg))
    | AU.Partial { committed = 0; continue } ->
      t.parse_state <- Partial continue
    | _ -> assert false

  let rec _read_with_more t bs ~off ~len more =
    let initial = match t.parse_state with Done -> true | _ -> false in
    let consumed =
      match t.parse_state with
      | Fail _ -> 0
      (* Don't feed empty input when we're at a request boundary *)
      | Done when len = 0 -> 0
      | Done ->
        let n = t.fast_start bs ~off ~len in
        if n >= 0
        then (
          (match t.parse_state, more with
          | Fixed_body { remaining; _ }, AU.Complete when remaining > 0L ->
            t.parse_state <- Fail (`Parse ([], "expected more from fixed body"))
          | _ -> ());
          n)
        else (
          start t (AU.parse t.parser);
          _read_with_more t bs ~off ~len more)
      | Fixed_body st ->
        let take = Int64.to_int (Int64.min st.remaining (Int64.of_int len)) in
        if take > 0 then Body.Reader.write_from_input st.body bs ~off ~len:take;
        let rem = Int64.sub st.remaining (Int64.of_int take) in
        st.remaining <- rem;
        if rem = 0L
        then (
          Body.Reader.close st.body;
          t.parse_state <- Done)
        else if more = AU.Complete
        then
          t.parse_state <- Fail (`Parse ([], "expected more from fixed body"));
        take
      | Partial continue -> transition t (continue bs more ~off ~len)
    in
    (* Special case where the parser just started and was fed a zero-length *
       bigstring. Avoid putting them parser in an error state in this scenario.
       * If we were already in a `Partial` state, return the error. *)
    if initial && len = 0 then t.parse_state <- Done;
    match t.parse_state with
    | Done
      when consumed < len
           && (not t.closed)
           && not (t.stop_between_messages && consumed > 0) ->
      let off = off + consumed
      and len = len - consumed in
      consumed + _read_with_more t bs ~off ~len more
    | _ -> consumed

  let read_with_more t bs ~off ~len more =
    if off < 0 || len < 0 || len > Bigstringaf.length bs - off
    then invalid_arg "httpun.Parse.Reader.read_with_more: invalid bounds";
    let consumed = _read_with_more t bs ~off ~len more in
    (match more with Complete -> t.closed <- true | Incomplete -> ());
    consumed

  let force_close t = t.closed <- true

  let next t =
    match t.parse_state with
    | Fail failure -> `Error failure
    | _ when t.closed -> `Close
    | Done -> `Start
    | Fixed_body _ | Partial _ -> `Read
end
