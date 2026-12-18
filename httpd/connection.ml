(* One connection from a client, without I/O: TLS (Tls.Engine) under
   HTTP/1.1 (Httpun.Server_connection) or HTTP/2 (H2.Server_connection), or
   either in clear. See connection.mli. *)

module H = Httpun

type protocol = [ `Http1 | `Http2 ]

type tls =
  | No_tls
  | Tls of { mutable st : Tls.Engine.state; mutable shaken : bool }
  | Tls_closed

(* The step functions of httpun's and h2's server connections. *)
type codec = {
  next_read_operation : unit -> [ `Read | `Yield | `Close ];
  read : Bigstringaf.t -> off:int -> len:int -> int;
  read_eof : Bigstringaf.t -> off:int -> len:int -> int;
  yield_reader : (unit -> unit) -> unit;
  next_write_operation : unit -> [ `Write of string list | `Yield | `Close ];
  report_write_result : [ `Ok of int | `Closed ] -> unit;
  yield_writer : (unit -> unit) -> unit;
  shutdown : unit -> unit;
}

type reqd = Q1 of H.Reqd.t | Q2 of H2.Reqd.t
type reader = R1 of H.Body.Reader.t | R2 of H2.Body.Reader.t | No_reader

type writer =
  | No_writer
  | W1 of H.Body.Writer.t
  | W2 of H2.Body.Writer.t
  | Dropped (* the response goes nowhere: the request ended *)

type request = {
  conn : t;
  q : reqd;
  meth : string;
  target : string;
  headers : (string * string) list;
  reader : reader;
  mutable body_ended : bool; (* the request's body was read to its end *)
  mutable pending_eof : (unit -> unit) option; (* of the read in progress *)
  mutable writer : writer;
  mutable responded : bool;
  mutable finished : bool; (* the response was sent in full *)
  mutable ended : string option; (* why the request ended early *)
  mutable flushes : (unit -> unit) list;
}

and t = {
  mutable tls : tls;
  protocols : protocol list; (* in clear: those the client may speak *)
  h2_config : H2.Config.t;
  on_request : request -> unit;
  mutable protocol : protocol option;
  mutable codec : codec option;
  mutable tap : H2_tap.t option;
  mutable rsts : bool; (* the tap saw a RST_STREAM, not looked at yet *)
  mutable active : request list; (* HTTP/2: the requests not ended *)
  (* Bytes in clear, not taken by the codec yet: [plain] from [poff], [plen]
     of them. *)
  mutable plain : Bigstringaf.t;
  mutable poff : int;
  mutable plen : int;
  raw : Bigstringaf.t; (* over TLS: where the socket's bytes go *)
  mutable tls_out : string list; (* TLS records to send, in order *)
  mutable codec_bytes : int; (* of the last [`Write], for the codec *)
  mutable eof : bool; (* the client's side has ended *)
  mutable reading_ended : bool;
  mutable writing_ended : bool;
  mutable failure : string option;
  mutable read_waiter : (unit -> unit) option;
  mutable write_waiter : (unit -> unit) option;
  mutable in_codec : bool;
  mutable after_codec : (unit -> unit) list;
  mutable handed_over : bool; (* a chunk of a body, in the read buffer *)
  mutable reader_yielded : bool; (* the codec will call back to read *)
  mutable writer_yielded : bool; (* the codec will call back to write *)
  mutable eof_shut : bool; (* shut down after the client's end *)
}

(* The most bytes in clear that the codec may leave untaken: a request's
   head, or an HTTP/2 frame, that has not arrived in full. *)
let max_plain = 1024 * 1024
let read_size = 16 * 1024
let preface = "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"
let protocol t = t.protocol
let failure t = t.failure
let is_closed t = t.reading_ended && t.writing_ended

let wake_reader t =
  match t.read_waiter with
  | None -> ()
  | Some k ->
      t.read_waiter <- None;
      k ()

let wake_writer t =
  match t.write_waiter with
  | None -> ()
  | Some k ->
      t.write_waiter <- None;
      k ()

(* What must wait until the codec has returned, such as calls back into it:
   the handler's own run from within [on_request], or a reset. *)
let after_codec t f =
  if t.in_codec then t.after_codec <- f :: t.after_codec else f ()

let in_codec t f =
  let outer = t.in_codec in
  t.in_codec <- true;
  let v = Fun.protect ~finally:(fun () -> t.in_codec <- outer) f in
  (if not outer then
     let rec drain () =
       match List.rev t.after_codec with
       | [] -> ()
       | l ->
           t.after_codec <- [];
           List.iter (fun f -> f ()) l;
           drain ()
     in
     drain ());
  v

(* {1 Requests} *)

let call_flushes r =
  let l = List.rev r.flushes in
  r.flushes <- [];
  List.iter (fun k -> k ()) l

let forget r = r.conn.active <- List.filter (fun r' -> r' != r) r.conn.active

(* The response was handed to the codec in full: the request is over,
   unless a read of its body is in progress, which the end of the
   connection must end. *)
let response_done r =
  r.finished <- true;
  if r.body_ended || r.pending_eof = None then forget r

(* The request ends early: the client reset its stream, or the connection
   ended. A read in progress ends, as do the flushes; what is written next
   is dropped. *)
let end_early r why =
  if r.ended = None && not (r.finished && r.body_ended) then (
    r.ended <- Some why;
    r.writer <- Dropped;
    forget r;
    (match r.pending_eof with
    | Some k ->
        r.pending_eof <- None;
        k ()
    | None -> ());
    call_flushes r)

let ended r = r.ended
let meth r = r.meth
let target r = r.target
let headers r = r.headers
let request_protocol r = match r.q with Q1 _ -> `Http1 | Q2 _ -> `Http2

let https r =
  match r.conn.tls with No_tls -> false | Tls _ | Tls_closed -> true

let read_body r ~on_chunk ~on_eof =
  let once = ref false in
  let eof () =
    if not !once then (
      once := true;
      r.pending_eof <- None;
      if r.ended = None then r.body_ended <- true;
      if r.finished then forget r;
      on_eof ())
  in
  let chunk buf ~off ~len =
    if not !once then (
      once := true;
      r.pending_eof <- None;
      r.conn.handed_over <- true;
      on_chunk buf ~off ~len)
  in
  if r.ended <> None || r.body_ended then on_eof ()
  else (
    r.pending_eof <- Some eof;
    match r.reader with
    | R1 b -> H.Body.Reader.schedule_read b ~on_eof:eof ~on_read:chunk
    | R2 b -> H2.Body.Reader.schedule_read b ~on_eof:eof ~on_read:chunk
    | No_reader -> eof ())

let trailers r =
  match r.reader with
  | R1 b when r.body_ended -> H.Headers.to_list (H.Body.Reader.trailers b)
  | R1 _ | R2 _ | No_reader -> []

(* The headers that HTTP/2 does not allow, which a response for HTTP/1.1
   may have (RFC 9113 §8.2.2). *)
let connection_specific name =
  match String.lowercase_ascii name with
  | "connection" | "keep-alive" | "proxy-connection" | "transfer-encoding"
  | "upgrade" ->
      true
  | _ -> false

let h2_headers headers =
  H2.Headers.of_list
    (List.filter_map
       (fun (n, v) ->
         if connection_specific n then None
         else Some (String.lowercase_ascii n, v))
       headers)

let check_respond r =
  if r.responded then invalid_arg "Httpd.Connection: a second response";
  r.responded <- true

(* A response whose body is [body], all of it. *)
let respond_string r ~status ~headers body =
  check_respond r;
  if r.ended = None then (
    (match r.q with
    | Q1 q ->
        H.Reqd.respond_with_string q
          (H.Response.create
             ~headers:(H.Headers.of_list headers)
             (H.Status.of_code status))
          body
    | Q2 q -> (
        try
          H2.Reqd.respond_with_string q
            (H2.Response.create ~headers:(h2_headers headers)
               (H2.Status.of_code status))
            body
        with Failure _ -> ()));
    response_done r)

let respond r ~status ~headers =
  check_respond r;
  if r.ended <> None then r.writer <- Dropped
  else
    r.writer <-
      (match r.q with
      | Q1 q ->
          W1
            (H.Reqd.respond_with_streaming ~flush_headers_immediately:true q
               (H.Response.create
                  ~headers:(H.Headers.of_list headers)
                  (H.Status.of_code status)))
      | Q2 q -> (
          try
            W2
              (H2.Reqd.respond_with_streaming q ~flush_headers_immediately:true
                 (H2.Response.create ~headers:(h2_headers headers)
                    (H2.Status.of_code status)))
          with Failure _ -> Dropped))

let write r s =
  match r.writer with
  | W1 w -> H.Body.Writer.write_string w s
  | W2 w -> H2.Body.Writer.write_string w s
  | No_writer -> invalid_arg "Httpd.Connection.write: no response"
  | Dropped -> ()

(* [k] is called once: by the codec, or by [end_early], whichever comes
   first. *)
let flush r k =
  let once () =
    if List.memq k r.flushes then (
      r.flushes <- List.filter (fun k' -> k' != k) r.flushes;
      k ())
  in
  match r.writer with
  | W1 w when r.ended = None ->
      r.flushes <- k :: r.flushes;
      H.Body.Writer.flush w (fun _ -> once ())
  | W2 w when r.ended = None ->
      r.flushes <- k :: r.flushes;
      H2.Body.Writer.flush w (fun _ -> once ())
  | _ -> k ()

let close_body ?(trailers = []) r =
  (match r.writer with
  | W1 w -> H.Body.Writer.close w
  | W2 w ->
      (match r.q with
      | Q2 q when trailers <> [] -> (
          try H2.Reqd.schedule_trailers q (h2_headers trailers)
          with Failure _ -> ())
      | _ -> ());
      H2.Body.Writer.close w
  | No_writer -> invalid_arg "Httpd.Connection.close_body: no response"
  | Dropped -> ());
  if r.ended = None then response_done r

let abort r =
  if r.ended = None then (
    let exn = Failure "the response was aborted" in
    (match r.q with
    | Q1 q -> after_codec r.conn (fun () -> H.Reqd.report_exn q exn)
    | Q2 q -> after_codec r.conn (fun () -> H2.Reqd.report_exn q exn));
    end_early r "the response was aborted")

(* {1 The codecs} *)

let strings_of_iovecs buffer_of iovecs =
  List.map
    (fun iov ->
      let buffer, off, len = buffer_of iov in
      Bigstringaf.substring buffer ~off ~len)
    iovecs

(* The requests not ended end early: the connection is over. *)
let end_requests t =
  let why =
    match t.failure with Some m -> m | None -> "the connection closed"
  in
  let l = t.active in
  t.active <- [];
  List.iter (fun r -> end_early r why) l

(* No more reading. Responses in progress go on: a client may end its side
   once its requests are sent. *)
let end_reading t =
  if not t.reading_ended then (
    t.reading_ended <- true;
    wake_reader t;
    wake_writer t)

(* No more writing: the connection is over. *)
let end_writing t =
  if not t.writing_ended then (
    t.writing_ended <- true;
    end_requests t;
    end_reading t)

let shutdown t =
  (match t.codec with
  | Some c -> after_codec t (fun () -> c.shutdown ())
  | None -> ());
  end_reading t;
  wake_writer t

let fail t msg =
  if t.failure = None && not (is_closed t) then (
    t.failure <- Some msg;
    end_requests t;
    shutdown t)

let request_of_h1 t q =
  let req = H.Reqd.request q in
  {
    conn = t;
    q = Q1 q;
    meth = H.Method.to_string req.meth;
    target = req.target;
    headers = H.Headers.to_list req.headers;
    reader = R1 (H.Reqd.request_body q);
    body_ended = false;
    pending_eof = None;
    writer = No_writer;
    responded = false;
    finished = false;
    ended = None;
    flushes = [];
  }

(* An HTTP/2 request's headers, with [Host] from [:authority] when it has
   none, as HTTP/1.1's would have it first. *)
let h2_request_headers (req : H2.Request.t) =
  let l = H2.Headers.to_list req.headers in
  let authority = List.assoc_opt ":authority" l in
  let l = List.filter (fun (n, _) -> n = "" || n.[0] <> ':') l in
  match authority with
  | Some a when not (List.mem_assoc "host" l) -> ("host", a) :: l
  | _ -> l

let request_of_h2 t q =
  let req = H2.Reqd.request q in
  {
    conn = t;
    q = Q2 q;
    meth = H2.Method.to_string req.meth;
    target = req.target;
    headers = h2_request_headers req;
    reader = R2 (H2.Reqd.request_body q);
    body_ended = false;
    pending_eof = None;
    writer = No_writer;
    responded = false;
    finished = false;
    ended = None;
    flushes = [];
  }

let h1_codec t =
  let error_handler ?request:_ error start =
    let status, body =
      match error with
      | `Bad_request -> (400, "bad request\n")
      | `Bad_gateway -> (502, "bad gateway\n")
      | `Internal_server_error | `Exn _ -> (500, "internal server error\n")
    in
    ignore status;
    let w =
      start
        (H.Headers.of_list
           [ ("content-length", string_of_int (String.length body)) ])
    in
    H.Body.Writer.write_string w body;
    H.Body.Writer.close w
  in
  let c =
    H.Server_connection.create ~error_handler (fun q ->
        let r = request_of_h1 t q in
        t.active <- r :: t.active;
        after_codec t (fun () -> t.on_request r))
  in
  {
    next_read_operation = (fun () -> H.Server_connection.next_read_operation c);
    read = (fun bs ~off ~len -> H.Server_connection.read c bs ~off ~len);
    read_eof = (fun bs ~off ~len -> H.Server_connection.read_eof c bs ~off ~len);
    yield_reader = H.Server_connection.yield_reader c;
    next_write_operation =
      (fun () ->
        match H.Server_connection.next_write_operation c with
        | `Write iovecs ->
            `Write
              (strings_of_iovecs
                 (fun { H.IOVec.buffer; off; len } -> (buffer, off, len))
                 iovecs)
        | `Yield -> `Yield
        | `Close _ -> `Close);
    report_write_result = H.Server_connection.report_write_result c;
    yield_writer = H.Server_connection.yield_writer c;
    shutdown = (fun () -> H.Server_connection.shutdown c);
  }

let h2_codec t =
  let error_handler ?request:_ error start =
    let body =
      match error with
      | `Bad_request -> "bad request\n"
      | `Internal_server_error | `Exn _ -> "internal server error\n"
    in
    let w = start H2.Headers.empty in
    H2.Body.Writer.write_string w body;
    H2.Body.Writer.close w
  in
  let c =
    H2.Server_connection.create ~config:t.h2_config ~error_handler (fun q ->
        let r = request_of_h2 t q in
        t.active <- r :: t.active;
        after_codec t (fun () -> t.on_request r))
  in
  {
    next_read_operation =
      (fun () ->
        match H2.Server_connection.next_read_operation c with
        | `Read -> `Read
        | `Close -> `Close);
    read = (fun bs ~off ~len -> H2.Server_connection.read c bs ~off ~len);
    read_eof =
      (fun bs ~off ~len -> H2.Server_connection.read_eof c bs ~off ~len);
    yield_reader = H2.Server_connection.yield_reader c;
    next_write_operation =
      (fun () ->
        match H2.Server_connection.next_write_operation c with
        | `Write iovecs ->
            `Write
              (strings_of_iovecs
                 (fun { H2.IOVec.buffer; off; len } -> (buffer, off, len))
                 iovecs)
        | `Yield -> `Yield
        | `Close _ -> `Close);
    report_write_result = H2.Server_connection.report_write_result c;
    yield_writer = H2.Server_connection.yield_writer c;
    shutdown = (fun () -> H2.Server_connection.shutdown c);
  }

let start t protocol =
  if t.codec = None then (
    t.protocol <- Some protocol;
    (match protocol with
    | `Http1 -> t.codec <- Some (h1_codec t)
    | `Http2 ->
        (* The tap sees the bytes from the first: the preface, then the
           frames. *)
        let tap = H2_tap.create ~preface:true ~max_block:max_plain () in
        ignore
          (H2_tap.feed_bigstring tap
             (Bigstringaf.sub t.plain ~off:t.poff ~len:t.plen)
             ~len:t.plen
            : H2_tap.event list);
        t.tap <- Some tap;
        t.codec <- Some (h2_codec t));
    wake_writer t)

(* In clear, with both protocols: HTTP/2 if the client starts with its
   preface, by prior knowledge (RFC 9113 §3.3). *)
let detect t =
  if t.codec = None && t.tls = No_tls then
    match t.protocols with
    | [ p ] -> start t p
    | _ ->
        let n = min t.plen (String.length preface) in
        let same =
          Bigstringaf.substring t.plain ~off:t.poff ~len:n
          = String.sub preface 0 n
        in
        if not same then start t `Http1
        else if n = String.length preface then start t `Http2
        else if t.eof then start t `Http1

(* Requests whose stream a RST_STREAM ended: h2 closes the stream without
   telling the request's reader. A closed stream has no body to give. *)
let look_at_resets t =
  if t.rsts then (
    t.rsts <- false;
    List.iter
      (fun r ->
        match r.q with
        | Q2 q -> (
            match H2.Reqd.request_body q with
            | _ -> ()
            | exception Failure _ ->
                end_early r "the client reset the request's stream")
        | Q1 _ -> ())
      t.active)

let rec pump t =
  match t.codec with
  | None -> ()
  | Some c ->
      if t.plen > 0 && c.next_read_operation () = `Read then (
        let used =
          in_codec t (fun () -> c.read t.plain ~off:t.poff ~len:t.plen)
        in
        t.poff <- t.poff + used;
        t.plen <- t.plen - used;
        if t.plen = 0 then t.poff <- 0;
        if used > 0 then pump t)

(* Room for [n] more bytes in clear after those that the codec has not
   taken. *)
let make_room t n =
  if t.poff + t.plen + n > Bigstringaf.length t.plain then (
    let size = max (Bigstringaf.length t.plain) (t.plen + n) in
    let b =
      if size > Bigstringaf.length t.plain then Bigstringaf.create (2 * size)
      else t.plain
    in
    Bigstringaf.blit t.plain ~src_off:t.poff b ~dst_off:0 ~len:t.plen;
    t.plain <- b;
    t.poff <- 0)

let tap_bytes t ~off ~len =
  match t.tap with
  | None -> ()
  | Some tap ->
      let events =
        H2_tap.feed_bigstring tap (Bigstringaf.sub t.plain ~off ~len) ~len
      in
      if
        List.exists (function H2_tap.Rst_stream _ -> true | _ -> false) events
      then t.rsts <- true

let add_plain t s =
  let n = String.length s in
  make_room t n;
  let at = t.poff + t.plen in
  Bigstringaf.blit_from_string s ~src_off:0 t.plain ~dst_off:at ~len:n;
  t.plen <- t.plen + n;
  tap_bytes t ~off:at ~len:n

let take_input t =
  detect t;
  pump t;
  look_at_resets t;
  if t.plen > max_plain then fail t "the client sent too large a head or frame";
  if t.eof then
    match t.codec with
    | Some c ->
        ignore
          (in_codec t (fun () -> c.read_eof t.plain ~off:t.poff ~len:t.plen)
            : int);
        t.plen <- 0;
        look_at_resets t;
        (* httpun does not end the read of a body that the end of the
           input cuts short. *)
        List.iter
          (fun r ->
            match r.q with
            | Q1 _ when not r.body_ended ->
                end_early r
                  "the client closed the connection during the request's body"
            | _ -> ())
          t.active
    | None -> end_writing t

let read_done t n =
  if not t.reading_ended then (
    (if n = 0 then t.eof <- true
     else
       match t.tls with
       | No_tls ->
           let at = t.poff + t.plen in
           t.plen <- t.plen + n;
           tap_bytes t ~off:at ~len:n
       | Tls_closed -> ()
       | Tls tls -> (
           match
             Tls.Engine.handle_tls tls.st
               (Bigstringaf.substring t.raw ~off:0 ~len:n)
           with
           | Error (failure, `Response alert) ->
               t.tls_out <- t.tls_out @ [ alert ];
               t.tls <- Tls_closed;
               fail t ("TLS: " ^ Tls.Engine.string_of_failure failure)
           | Ok (st, eof, `Response resp, `Data data) ->
               tls.st <- st;
               Option.iter (fun s -> t.tls_out <- t.tls_out @ [ s ]) resp;
               if resp <> None then wake_writer t;
               if (not tls.shaken) && not (Tls.Engine.handshake_in_progress st)
               then (
                 tls.shaken <- true;
                 start t
                   (match Tls.Engine.epoch st with
                   | Ok { alpn_protocol = Some "h2"; _ }
                     when List.mem `Http2 t.protocols ->
                       `Http2
                   | _ -> `Http1));
               Option.iter (add_plain t) data;
               if eof <> None then t.eof <- true));
    if not t.reading_ended then take_input t)

let read_failed t msg = fail t msg

let handed_over t =
  let h = t.handed_over in
  t.handed_over <- false;
  h

let next_read t =
  if t.reading_ended then `Close
  else if t.eof then (
    end_reading t;
    `Close)
  else
    match t.codec with
    | Some c when c.next_read_operation () = `Close ->
        end_reading t;
        `Close
    | Some c when c.next_read_operation () = `Yield -> `Yield
    | _ -> (
        match t.tls with
        | No_tls ->
            make_room t read_size;
            `Read (t.plain, t.poff + t.plen, read_size)
        | Tls _ -> `Read (t.raw, 0, Bigstringaf.length t.raw)
        | Tls_closed ->
            end_reading t;
            `Close)

(* The codec takes one callback at a time. *)
let on_readable t k =
  t.read_waiter <- Some k;
  match t.codec with
  | Some c when (not t.reader_yielded) && c.next_read_operation () = `Yield ->
      t.reader_yielded <- true;
      c.yield_reader (fun () ->
          t.reader_yielded <- false;
          pump t;
          wake_reader t)
  | _ -> ()

(* {1 Writing} *)

let encrypt t strings =
  match t.tls with
  | Tls tls -> (
      match Tls.Engine.send_application_data tls.st strings with
      | Some (st, record) ->
          tls.st <- st;
          [ record ]
      | None -> [])
  | No_tls -> strings
  | Tls_closed -> []

let rec next_write t =
  if t.writing_ended then `Close
  else if t.tls_out <> [] then (
    let l = t.tls_out in
    t.tls_out <- [];
    t.codec_bytes <- 0;
    `Write l)
  else
    match t.codec with
    | None ->
        if t.reading_ended then (
          end_writing t;
          `Close)
        else `Yield
    | Some c -> (
        match c.next_write_operation () with
        | `Write strings ->
            t.codec_bytes <-
              List.fold_left (fun n s -> n + String.length s) 0 strings;
            `Write (encrypt t strings)
        | `Yield
          when t.eof && (not t.eof_shut) && t.codec_bytes = 0
               && List.for_all (fun r -> r.finished || r.ended <> None) t.active
          ->
            (* The client has ended its side, and has every response: the
               connection is over, even if httpun waits for the rest of a
               body that nobody reads. *)
            t.eof_shut <- true;
            c.shutdown ();
            next_write t
        | `Yield -> `Yield
        | `Close -> (
            match t.tls with
            | Tls tls ->
                let _, alert = Tls.Engine.send_close_notify tls.st in
                t.tls <- Tls_closed;
                t.codec_bytes <- 0;
                `Write [ alert ]
            | No_tls | Tls_closed ->
                end_writing t;
                `Close))

let write_done t =
  match t.codec with
  | Some c when t.codec_bytes > 0 ->
      let n = t.codec_bytes in
      t.codec_bytes <- 0;
      in_codec t (fun () -> c.report_write_result (`Ok n))
  | _ -> ()

let write_failed t msg =
  (match t.codec with
  | Some c -> in_codec t (fun () -> c.report_write_result `Closed)
  | None -> ());
  t.codec_bytes <- 0;
  end_writing t;
  fail t msg

let on_writable t k =
  t.write_waiter <- Some k;
  if t.tls_out <> [] || (t.reading_ended && t.codec = None) then wake_writer t
  else
    match t.codec with
    | Some c when not t.writer_yielded ->
        t.writer_yielded <- true;
        c.yield_writer (fun () ->
            t.writer_yielded <- false;
            wake_writer t)
    | _ -> ()

let create ?tls ?(protocols = [ `Http1; `Http2 ]) ?(max_concurrent = 100)
    ?(window = 1024 * 1024) ~on_request () =
  if protocols = [] then invalid_arg "Httpd.Connection.create: no protocol";
  {
    tls =
      (match tls with
      | None -> No_tls
      | Some c -> Tls { st = Tls.Engine.server c; shaken = false });
    protocols;
    h2_config =
      {
        H2.Config.default with
        max_concurrent_streams = Int32.of_int max_concurrent;
        initial_window_size = Int32.of_int window;
        enable_server_push = false;
      };
    on_request;
    protocol = None;
    codec = None;
    tap = None;
    rsts = false;
    active = [];
    plain = Bigstringaf.create read_size;
    poff = 0;
    plen = 0;
    raw = Bigstringaf.create read_size;
    tls_out = [];
    codec_bytes = 0;
    eof = false;
    reading_ended = false;
    writing_ended = false;
    failure = None;
    read_waiter = None;
    write_waiter = None;
    in_codec = false;
    after_codec = [];
    handed_over = false;
    reader_yielded = false;
    writer_yielded = false;
    eof_shut = false;
  }
