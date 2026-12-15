(* One connection, without I/O: TLS (Tls.Engine) under httpun's client
   connection, or httpun's alone in clear.

   Reading: the bytes from the socket go to TLS, and the data it decrypts
   to [plain], which httpun takes from as it can (it stops while a
   response body is not taken). Writing: what httpun writes is encrypted
   and handed to the driver; httpun is told it was written once the
   driver says so, so that [h1_written] counts the bytes on the wire. *)

module H = Httpun

type tls =
  | No_tls
  | Handshaking of Tls.Engine.state
  | Established of Tls.Engine.state
  | Tls_closed

type error = {
  sent : bool;
  reason :
    [ `Closed_before_response
    | `Malformed_response of string
    | `Failed of string
    | `Aborted ];
}

let error_to_string e =
  let reason =
    match e.reason with
    | `Closed_before_response -> "the connection closed before the response"
    | `Malformed_response m -> "malformed response: " ^ m
    | `Failed m -> m
    | `Aborted -> "aborted"
  in
  if e.sent then reason else reason ^ " (the request was not sent)"

type response = { status : int; headers : (string * string) list }

type request = {
  conn : t;
  start_written : int; (* [conn.h1_written] when the request started *)
  start_read : int; (* [conn.h1_read] when it started *)
  writer : H.Body.Writer.t;
  mutable reader : H.Body.Reader.t option;
  mutable responded : bool;
  mutable ended : bool; (* [on_error] called, or the body read to its end *)
  mutable body_closed : bool;
  on_response : response -> unit;
  on_error : error -> unit;
}

and t = {
  h1 : H.Client_connection.t;
  mutable tls : tls;
  out : string Queue.t; (* TLS records to write before httpun's bytes *)
  raw : Bigstringaf.t; (* where the socket's bytes are read *)
  mutable plain : Bigstringaf.t; (* decrypted bytes httpun has not taken *)
  mutable plain_off : int;
  mutable plain_len : int;
  mutable writing : int option; (* httpun's bytes in the write in flight *)
  mutable h1_written : int; (* httpun's bytes written to the socket *)
  mutable h1_read : int; (* bytes httpun has taken *)
  mutable eof : bool; (* the input ended *)
  mutable reading_ended : bool;
  mutable failure : string option;
  mutable write_failure : string option;
      (* The socket failed while writing: the reading goes on, since the
         server may have answered (an early error, typically). *)
  mutable current : request option;
  mutable writer_waiter : (unit -> unit) option;
  mutable h1_writer_waiting : bool;
  mutable on_change : unit -> unit;
  mutable shut : bool;
}

let failure t = t.failure
let is_closed t = t.reading_ended
let set_on_change t f = t.on_change <- f

let is_ready t =
  t.failure = None && t.write_failure = None && (not t.reading_ended)
  && (not t.shut)
  && match t.tls with No_tls | Established _ -> true | _ -> false

let can_take t = is_ready t && t.current = None

let create ?tls () =
  let h1 = H.Client_connection.create () in
  let out = Queue.create () in
  let tls =
    match tls with
    | None -> No_tls
    | Some config ->
        let st, hello = Tls.Engine.client config in
        Queue.push hello out;
        Handshaking st
  in
  {
    h1;
    tls;
    out;
    raw = Bigstringaf.create 0x4000;
    plain = Bigstringaf.create 0x4000;
    plain_off = 0;
    plain_len = 0;
    writing = None;
    h1_written = 0;
    h1_read = 0;
    eof = false;
    reading_ended = false;
    failure = None;
    write_failure = None;
    current = None;
    writer_waiter = None;
    h1_writer_waiting = false;
    on_change = ignore;
    shut = false;
  }

let wake_writer t =
  match t.writer_waiter with
  | None -> ()
  | Some k ->
      t.writer_waiter <- None;
      k ()

let on_writable t k = t.writer_waiter <- Some k

(* The connection can take another request once the current one has its
   response read to its end and its body closed. *)
let release r =
  if r.ended && r.body_closed then
    match r.conn.current with
    | Some c when c == r ->
        r.conn.current <- None;
        r.conn.on_change ()
    | _ -> ()

(* The response was read to its end. *)
let finish r =
  if not r.ended then (
    r.ended <- true;
    release r)

let request_error r reason =
  if not r.ended then (
    let sent = r.conn.h1_written > r.start_written in
    r.ended <- true;
    (match r.conn.current with
    | Some c when c == r -> r.conn.current <- None
    | _ -> ());
    r.on_error { sent; reason };
    r.conn.on_change ())

let fail t msg =
  if t.failure = None then t.failure <- Some msg;
  Option.iter (fun r -> request_error r (`Failed msg)) t.current;
  t.on_change ()

let end_reading t =
  if not t.reading_ended then (
    t.reading_ended <- true;
    t.on_change ())

(* Reading *)

let compact t =
  if t.plain_off > 0 then (
    Bigstringaf.blit t.plain ~src_off:t.plain_off t.plain ~dst_off:0
      ~len:t.plain_len;
    t.plain_off <- 0)

let append_plain t data =
  let n = String.length data in
  if n > 0 then (
    compact t;
    if t.plain_len + n > Bigstringaf.length t.plain then (
      let bigger =
        Bigstringaf.create
          (max (2 * Bigstringaf.length t.plain) (t.plain_len + n))
      in
      Bigstringaf.blit t.plain ~src_off:0 bigger ~dst_off:0 ~len:t.plain_len;
      t.plain <- bigger);
    Bigstringaf.blit_from_string data ~src_off:0 t.plain ~dst_off:t.plain_len
      ~len:n;
    t.plain_len <- t.plain_len + n)

(* Gives httpun what it takes of [plain]. *)
let rec pump t =
  if t.plain_len > 0 then
    match H.Client_connection.next_read_operation t.h1 with
    | `Read ->
        let used =
          H.Client_connection.read t.h1 t.plain ~off:t.plain_off
            ~len:t.plain_len
        in
        t.plain_off <- t.plain_off + used;
        t.plain_len <- t.plain_len - used;
        t.h1_read <- t.h1_read + used;
        if used > 0 then pump t
    | `Yield | `Close -> ()

let read_eof t =
  if not t.eof then (
    t.eof <- true;
    compact t;
    let used =
      H.Client_connection.read_eof t.h1 t.plain ~off:t.plain_off
        ~len:t.plain_len
    in
    t.h1_read <- t.h1_read + used;
    t.plain_len <- 0;
    end_reading t;
    wake_writer t)

let rec next_read t =
  if t.reading_ended then `Close
  else if t.eof then (
    end_reading t;
    `Close)
  else
    match H.Client_connection.next_read_operation t.h1 with
    | `Close ->
        end_reading t;
        `Close
    | `Yield -> `Yield
    | `Read ->
        if t.plain_len > 0 then (
          let before = t.plain_len in
          pump t;
          if t.plain_len < before then next_read t
          else `Read (t.raw, 0, Bigstringaf.length t.raw))
        else `Read (t.raw, 0, Bigstringaf.length t.raw)

let on_readable t k = H.Client_connection.yield_reader t.h1 k

let tls_failure t failure alert =
  Queue.push alert t.out;
  t.tls <- Tls_closed;
  fail t ("TLS: " ^ Tls.Engine.string_of_failure failure);
  H.Client_connection.shutdown t.h1;
  wake_writer t

let read_done t n =
  if n <= 0 then read_eof t
  else
    let bytes = Bigstringaf.substring t.raw ~off:0 ~len:n in
    match t.tls with
    | No_tls ->
        append_plain t bytes;
        pump t
    | Tls_closed -> ()
    | Handshaking st | Established st -> (
        let was_handshaking =
          match t.tls with Handshaking _ -> true | _ -> false
        in
        match Tls.Engine.handle_tls st bytes with
        | Error (failure, `Response alert) -> tls_failure t failure alert
        | Ok (st, eof, `Response resp, `Data data) ->
            Option.iter (fun r -> Queue.push r t.out) resp;
            if Tls.Engine.handshake_in_progress st then t.tls <- Handshaking st
            else (
              t.tls <- Established st;
              if was_handshaking then t.on_change ());
            Option.iter (append_plain t) data;
            pump t;
            wake_writer t;
            if eof <> None then read_eof t)

let read_failed t msg =
  fail t ("read: " ^ msg);
  read_eof t

(* Writing *)

let take_out t h1_bytes =
  let strings = List.of_seq (Queue.to_seq t.out) in
  Queue.clear t.out;
  t.writing <- Some h1_bytes;
  `Write strings

let wait_h1 t =
  if not t.h1_writer_waiting then (
    t.h1_writer_waiting <- true;
    H.Client_connection.yield_writer t.h1 (fun () ->
        t.h1_writer_waiting <- false;
        wake_writer t))

let close_tls t =
  match t.tls with
  | Established st | Handshaking st ->
      let _, alert = Tls.Engine.send_close_notify st in
      Queue.push alert t.out;
      t.tls <- Tls_closed
  | No_tls | Tls_closed -> ()

let next_write t =
  if not (Queue.is_empty t.out) then take_out t 0
  else
    match t.tls with
    | Handshaking _ -> if t.failure = None then `Yield else `Close
    | Tls_closed -> `Close
    | No_tls | Established _ -> (
        match H.Client_connection.next_write_operation t.h1 with
        | `Write iovecs -> (
            let data =
              List.map
                (fun { H.IOVec.buffer; off; len } ->
                  Bigstringaf.substring buffer ~off ~len)
                iovecs
            in
            let n = List.fold_left (fun n s -> n + String.length s) 0 data in
            match t.tls with
            | Established st -> (
                match Tls.Engine.send_application_data st data with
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
            wait_h1 t;
            `Yield
        | `Close _ ->
            close_tls t;
            if Queue.is_empty t.out then `Close else take_out t 0)

let write_done t =
  match t.writing with
  | None -> ()
  | Some n ->
      t.writing <- None;
      t.h1_written <- t.h1_written + n;
      if n > 0 then H.Client_connection.report_write_result t.h1 (`Ok n)

(* The bytes of a failed write may have left, in part: they count as
   written, so that [sent] is [false] only when no byte of a request was
   handed to the socket. *)
let write_failed t msg =
  (match t.writing with
  | Some n -> t.h1_written <- t.h1_written + n
  | None -> ());
  t.writing <- None;
  if t.write_failure = None then t.write_failure <- Some ("write: " ^ msg);
  H.Client_connection.report_write_result t.h1 `Closed;
  wake_writer t;
  t.on_change ()

let shutdown t =
  if not t.shut then (
    t.shut <- true;
    Option.iter (fun r -> request_error r `Aborted) t.current;
    H.Client_connection.shutdown t.h1;
    wake_writer t;
    t.on_change ())

(* Requests *)

let sent r = r.conn.h1_written > r.start_written

let request t ~meth ~target ~headers ~length ~on_response ~on_error =
  if not (can_take t) then
    invalid_arg "Httpc.Connection.request: the connection cannot take it";
  let headers =
    match length with
    | `Fixed n -> headers @ [ ("Content-Length", Int64.to_string n) ]
    | `Chunked -> headers @ [ ("Transfer-Encoding", "chunked") ]
  in
  let req =
    H.Request.create
      ~headers:(H.Headers.of_list headers)
      (H.Method.of_string meth) target
  in
  let rec r =
    lazy
      (let error_handler (e : H.Client_connection.error) =
         let r = Lazy.force r in
         let reason =
           match e with
           | `Malformed_response "unexpected eof"
             when (not r.responded) && t.h1_read = r.start_read -> (
               match t.write_failure with
               | Some m -> `Failed m
               | None -> `Closed_before_response)
           | `Malformed_response m -> `Malformed_response m
           | `Invalid_response_body_length _ ->
               `Malformed_response "invalid body length"
           | `Exn e -> (
               match t.failure with
               | Some m -> `Failed m
               | None -> `Failed (Printexc.to_string e))
         in
         request_error r reason
       in
       let response_handler (resp : H.Response.t) body =
         let r = Lazy.force r in
         if not r.ended then (
           r.responded <- true;
           r.reader <- Some body;
           r.on_response
             {
               status = H.Status.to_code resp.status;
               headers = H.Headers.to_list resp.headers;
             })
       in
       let writer =
         H.Client_connection.request t.h1 req ~flush_headers_immediately:true
           ~error_handler ~response_handler
       in
       {
         conn = t;
         start_written = t.h1_written;
         start_read = t.h1_read;
         writer;
         reader = None;
         responded = false;
         ended = false;
         body_closed = false;
         on_response;
         on_error;
       })
  in
  let r = Lazy.force r in
  t.current <- Some r;
  wake_writer t;
  r

let write r s = if not r.ended then H.Body.Writer.write_string r.writer s

let flush r k =
  if r.ended then k ()
  else (
    H.Body.Writer.flush r.writer (fun _ -> k ());
    wake_writer r.conn)

let close_body r =
  if not r.body_closed then (
    r.body_closed <- true;
    H.Body.Writer.close r.writer;
    wake_writer r.conn;
    release r)

let read_body r ~on_chunk ~on_eof =
  match r.reader with
  | None -> invalid_arg "Httpc.Connection.read_body: no response yet"
  | Some reader ->
      if r.ended then on_eof ()
      else
        H.Body.Reader.schedule_read reader
          ~on_eof:(fun () ->
            finish r;
            on_eof ())
          ~on_read:(fun buf ~off ~len ->
            on_chunk (Bigstringaf.substring buf ~off ~len))

let abort r =
  if not r.ended then (
    request_error r `Aborted;
    shutdown r.conn)
