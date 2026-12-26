(* One connection from a client, without I/O: TLS (Tls.Engine) under
   HTTP/1.1 (Httpun.Server_connection) or HTTP/2 (H2.Server_connection), or
   either in clear. *)

module H = Httpun

type protocol = [ `Http1 | `Http2 ]

type tls =
  | No_tls
  | External_tls
  | Tls of { mutable st : Tls.Engine.state; mutable shaken : bool }
  | Tls_closed

(* The step functions of httpun's and h2's server connections. *)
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
  goaway : ?error:H2.Error_code.t -> ?reason:string -> unit -> unit;
  client_errors : unit -> int; (* HTTP/2: stream errors due to the client *)
  pending_output : unit -> int; (* bytes to write *)
  shutdown : unit -> unit;
}

type bucket = {
  burst : float;
  rate : float;
  mutable tokens : float;
  mutable last : float;
}

let make_bucket ~now ~burst ~rate =
  { burst; rate; tokens = burst; last = now () }

let take_token b ~now =
  let t = now () in
  let dt = max 0. (t -. b.last) in
  if t > b.last then b.last <- t;
  b.tokens <- min b.burst (b.tokens +. (dt *. b.rate));
  if b.tokens >= 1. then (
    b.tokens <- b.tokens -. 1.;
    true)
  else false

type reqd = Q1 of H.Reqd.t | Q2 of H2.Reqd.t
type reader = R1 of H.Body.Reader.t | R2 of H2.Body.Reader.t | R_pass

type writer =
  | No_writer
  | W1 of H.Body.Writer.t
  | W2 of H2.Body.Writer.t
  | W_pass
  | Dropped (* the response goes nowhere: the request ended *)

type expect = [ `None | `Continue | `Unsupported ]

(* After [101 Switching Protocols]: a codec that passes raw bytes both ways. *)
type pass = {
  mutable on_read :
    ((Bigstringaf.t -> off:int -> len:int -> unit) * (unit -> unit)) option;
  mutable reader_waiting : (unit -> unit) option;
  mutable held : string;
  mutable input_ended : bool;
  queue : string Queue.t;
  mutable queued : int;
  mutable done_ : int;
  mutable marks : (int * (unit -> unit)) list;
  mutable writer_waiting : (unit -> unit) option;
  mutable closed : bool;
}

(* The least speed of a client, over the time that the server waits for it: an
   allowance of [allowance] seconds, which goes down as the server waits, and up
   with the bytes that go through, [rate] of them for a second. It never goes
   over [allowance], so that a client cannot earn hours with a fast start. *)
module Pace = struct
  type t = { rate : float; allowance : float; mutable left : float }

  (* [None] without a limit: with no timeout, there is no allowance either. *)
  let create ~rate ~allowance =
    if rate > 0 && Float.is_finite allowance then
      Some { rate = float_of_int rate; allowance; left = allowance }
    else None

  (* Whether the client keeps up. *)
  let account p ~waited ~bytes =
    p.left <-
      Float.min p.allowance (p.left -. waited +. (float_of_int bytes /. p.rate));
    p.left >= 0.
end

(* Why a request or a connection ended early. *)
type why = [ `Timeout | `Closed of string ]

(* What the server turned away without calling the handler. *)
type refusal =
  | Refused_request of {
      status : int;
      meth : string option;
      target : string option;
    }
  | Refused_connection of string
  | Slow_client of {
      during : [ `Handshake | `Headers | `Body | `Response ];
      meth : string option;
      target : string option;
    }

(* The headers and the body of a response. *)
type page = (string * string) list * string
type watcher = { notify : unit -> unit }

type request = {
  conn : t;
  q : reqd;
  meth : string;
  target : string;
  headers : (string * string) list;
  expect : expect;
  version : int * int;
  h1_0 : bool;
  must_close : bool; (* HTTP/1.1: the connection closes after the response *)
  has_body : bool;
  mutable reader : reader;
  mutable continued : bool;
  mutable no_drain : bool;
  mutable body_ended : bool; (* the request's body was read to its end *)
  mutable h2_trailers : (string * string) list;
  mutable pending_eof : (unit -> unit) option; (* of the read in progress *)
  mutable writer : writer;
  mutable responded : bool;
  mutable upgrading : bool;
  mutable finished : bool; (* the response was sent in full *)
  mutable ended : why option; (* why the request ended early *)
  mutable flushes : (unit -> unit) list;
  mutable watchers : watcher list;
  (* told when the request ends, or the client's side *)
  mutable last_read : float;
  (* when the handler last asked for a piece of the body, or got one *)
  (* HTTP/2: in [unsent]; the monotonic bytes of the response that have already
     cleared the client's window as of the last time the writer was idle, or
     [-1]; whether the time they may wait has passed; and what stops that
     time. *)
  mutable tracked : bool;
  mutable last_gone : int;
  mutable overdue : bool;
  mutable stop_deadline : unit -> unit;
  (* HTTP/2, with a least speed: the bytes of the response's body so far, those
     that had gone when the writer was last idle, and since when the client's
     window holds some back. *)
  pace : Pace.t option;
  mutable written : int;
  mutable gone : int;
  mutable held_since : float option;
  mutable status : int; (* of the response, or 0 *)
  mutable sent : int; (* bytes of the response's body known to have gone *)
  mutable on_sent : (status:int -> bytes:int -> complete:bool -> unit) option;
  (* told once, when the response has gone, or is cut *)
  mutable in_active : bool;
  mutable prev_active : request option;
  mutable next_active : request option;
}

and error_unsent = {
  mutable err_done : bool;
  mutable err_overdue : bool;
  mutable err_armed : bool;
  mutable err_stop_deadline : unit -> unit;
}

and t = {
  mutable tls : tls;
  mutable peer_cert : X509.Certificate.t option;
  protocols : protocol list; (* in clear: those the client may speak *)
  h2_config : H2.Config.t;
  stream_window : int;
  connection_window : int;
  now : unit -> float;
  rst_bucket : bucket;
  ctrl_bucket : bucket;
  on_request : request -> unit;
  tls_tracing : bool; (* whether ocaml-tls may log what it decrypts *)
  on_refused : refusal -> unit;
  refusal_page :
    (status:int ->
    meth:string option ->
    target:string option ->
    (page option -> unit) ->
    unit)
    option;
      (* The program's own response to a request that the server refuses, given
         at once or later. *)
  mutable pages : int; (* those that the program is making *)
  new_pace : unit -> Pace.t option; (* for each response, over HTTP/2 *)
  mutable protocol : protocol option;
  mutable codec : codec option;
  mutable pass : pass option;
  mutable tap : H2_tap.t option;
  mutable rsts : bool; (* the tap saw a RST_STREAM, not looked at yet *)
  mutable errors_seen : int; (* of [client_errors], charged already *)
  max_target : int;
  max_headers : int;
  mutable refused_head : (int * string option * string option) option;
      (* HTTP/1.1: the status, the method and the target of a request whose
         head is too large, while httpun has another in its place *)
  mutable h1_latest : (string * string) option;
      (* HTTP/1.1: the method and the target of the latest request *)
  mutable watching : bool;
      (* HTTP/1.1: reads during a response, to see the client's end *)
  mutable unsettled : request list; (* with [on_sent] *)
  mutable settled : bool; (* the connection is over: nothing more will go *)
  mutable unsent : request list;
      (* HTTP/2: the responses with bytes that may not have gone yet *)
  mutable error_unsent : error_unsent list;
      (* HTTP/2: error_handler refusal bodies waiting on flow control *)
  mutable active_head : request option;
  mutable active_tail : request option;
  mutable active_count : int; (* active requests not ended *)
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
  mutable failure : why option;
  mutable read_waiter : (unit -> unit) option;
  mutable write_waiter : (unit -> unit) option;
  mutable in_codec : bool;
  mutable after_codec : (unit -> unit) list;
  mutable reader_yielded : bool; (* the codec will call back to read *)
  mutable writer_yielded : bool; (* the codec will call back to write *)
  mutable writer_at_yield : bool; (* [next_write] last returned [`Yield] *)
  mutable write_busy : bool; (* what [next_write] gave is being written *)
  mutable read_paused : bool; (* until that write ends: see [max_queued] *)
  mutable eof_shut : bool; (* shut down after the client's end *)
  mutable close_when_done : bool; (* shut down after the responses *)
  mutable linger : bool;
      (* HTTP/1.1: the client may still be sending what nobody reads *)
  mutable draining : bool; (* [drain] was called *)
  mutable shut : bool; (* [shutdown] was called *)
  mutable tls_close_sent : bool; (* a TLS close_notify was already queued *)
  mutable h1_head : int option;
      (* HTTP/1.1: bytes of the next request's head scanned so far *)
  mutable crlf_skipped : bool; (* HTTP/1.1: an empty line before that head *)
  mutable h1_wbuf : Bigstringaf.t option;
  mutable h1_wbuf_busy : bool;
  mutable h1_body : H.Body.Reader.t option;
      (* HTTP/1.1: request body of the latest request, if not yet closed *)
}

(* The most bytes in clear that the codec may leave untaken: a request's
   head, or an HTTP/2 frame, that has not arrived in full. *)
let max_plain = 1024 * 1024

(* The largest head of a request: over HTTP/1.1, its bytes, and over HTTP/2,
   the list of its headers, uncompressed, as SETTINGS_MAX_HEADER_LIST_SIZE
   counts it. Compressed, [max_plain] bytes could give gigabytes. As httpc's
   limit for a response's head. *)
let default_max_headers = 256 * 1024
let default_max_target = 32 * 1024

(* The bytes of frames, and the TLS records, that may wait behind a write
   that the client holds up: past them, nothing more is read, since what the
   client sends would ask for more. *)
let max_queued = 256 * 1024
let max_tls_queued = 64
let read_size = 16 * 1024
let preface = "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"
let protocol t = t.protocol
let failure t = t.failure

(* Before each call to ocaml-tls that may write logs: see [Tls_logs]. The
   sources are those of ocaml-tls, which has started before this module. *)
let silence_tls : unit -> unit = Navette_wire.Tls_logs.silence ()

let engine t f =
  if not t.tls_tracing then silence_tls ();
  f

let is_closed t = t.reading_ended && t.writing_ended
let is_closing t = t.shut || t.failure <> None || t.tls = Tls_closed
let is_upgraded t = t.pass <> None
let writer_idle t = t.writer_at_yield && t.tls_out = []

let add_active r =
  if not r.in_active then (
    let t = r.conn in
    r.in_active <- true;
    r.prev_active <- None;
    r.next_active <- t.active_head;
    (match t.active_head with
    | None -> t.active_tail <- Some r
    | Some h -> h.prev_active <- Some r);
    t.active_head <- Some r;
    t.active_count <- t.active_count + 1)

let forget r =
  if r.in_active then (
    let t = r.conn in
    r.in_active <- false;
    (match r.prev_active with
    | None -> t.active_head <- r.next_active
    | Some p -> p.next_active <- r.next_active);
    (match r.next_active with
    | None -> t.active_tail <- r.prev_active
    | Some n -> n.prev_active <- r.prev_active);
    r.prev_active <- None;
    r.next_active <- None;
    t.active_count <- t.active_count - 1)

let iter_active f t =
  let rec go = function
    | None -> ()
    | Some r ->
        let next = r.next_active in
        f r;
        go next
  in
  go t.active_head

(* The active requests that satisfy [f], to go through while what is called may
   end others. *)
let filter_active f t =
  let l = ref [] in
  iter_active (fun r -> if f r then l := r :: !l) t;
  List.rev !l

let exists_active f t =
  let rec go = function None -> false | Some r -> f r || go r.next_active in
  go t.active_head

let for_all_active f t =
  let rec go = function None -> true | Some r -> f r && go r.next_active in
  go t.active_head

let defer_h1_close t =
  t.pass = None && t.protocol = Some `Http1
  && exists_active
       (fun r -> ((not r.responded) || r.upgrading) && r.ended = None)
       t

let wake_reader t =
  match t.read_waiter with
  | None -> ()
  | Some k ->
      t.read_waiter <- None;
      k ()

let cancel_readable t = t.read_waiter <- None
let cancel_writable t = t.write_waiter <- None

let wake_writer t =
  t.writer_at_yield <- false;
  match t.write_waiter with
  | None -> ()
  | Some k ->
      t.write_waiter <- None;
      k ()

(* What must wait until the codec has returned, such as calls back into it:
   the handler's own run from within [on_request], or a reset. *)
let after_codec t f =
  if t.in_codec then t.after_codec <- f :: t.after_codec else f ()

let drain_after_codec t =
  let ran = ref false in
  let rec drain () =
    match List.rev t.after_codec with
    | [] -> !ran
    | l ->
        ran := true;
        t.after_codec <- [];
        List.iter (fun f -> f ()) l;
        drain ()
  in
  drain ()

let in_codec_changed t f =
  let outer = t.in_codec in
  t.in_codec <- true;
  let v =
    try f ()
    with exn ->
      t.in_codec <- outer;
      raise exn
  in
  t.in_codec <- outer;
  let changed = if not outer then drain_after_codec t else false in
  (v, changed)

let in_codec t f = fst (in_codec_changed t f)

(* {1 Requests} *)

exception Aborted

let call_flushes r =
  let l = List.rev r.flushes in
  r.flushes <- [];
  List.iter (fun k -> k ()) l

let h1_body_open t =
  match t.h1_body with
  | Some b -> not (H.Body.Reader.is_closed b)
  | None -> false

(* HTTP/1.1: what comes next from the client is a request's head, as httpun
   stops reading between requests. *)
let at_h1_head t =
  t.pass = None && t.protocol = Some `Http1 && not (h1_body_open t)

let maybe_expect_h1_head t =
  if at_h1_head t && t.active_count = 0 && t.h1_head = None then
    t.h1_head <- Some 0

(* A watcher may remove itself, or others. *)
let call_watchers r =
  List.iter (fun w -> if List.memq w r.watchers then w.notify ()) r.watchers

let tell_sent r ~complete =
  match r.on_sent with
  | None -> ()
  | Some k ->
      r.on_sent <- None;
      after_codec r.conn (fun () -> k ~status:r.status ~bytes:r.sent ~complete)

(* The request ends early: the client reset its stream, or the connection
   ended. A read in progress ends, as do the flushes; what is written next
   is dropped. *)
let end_early r why =
  if r.ended = None && ((not (r.finished && r.body_ended)) || r.flushes <> [])
  then (
    r.ended <- Some why;
    r.writer <- Dropped;
    if r.tracked then (
      r.stop_deadline ();
      r.stop_deadline <- ignore;
      r.last_gone <- -1;
      r.overdue <- false;
      r.tracked <- false;
      r.conn.unsent <- List.filter (fun r' -> r' != r) r.conn.unsent);
    forget r;
    if r.conn.protocol = Some `Http1 && r.conn.active_count = 0 then
      r.conn.h1_latest <- None;
    (match r.pending_eof with
    | Some k ->
        r.pending_eof <- None;
        k ()
    | None -> ());
    if not r.finished then tell_sent r ~complete:false;
    call_flushes r;
    if r.watchers <> [] then after_codec r.conn (fun () -> call_watchers r))

(* The requests not ended end early: the connection is over. *)
let end_requests t =
  let why =
    match t.failure with
    | Some why -> why
    | None -> `Closed "the connection closed"
  in
  let rec go () =
    match t.active_head with
    | None -> ()
    | Some r ->
        forget r;
        end_early r why;
        go ()
  in
  go ();
  List.iter
    (fun e ->
      e.err_done <- true;
      e.err_stop_deadline ();
      e.err_stop_deadline <- ignore)
    t.error_unsent;
  t.error_unsent <- []

(* No more reading. Responses in progress go on: a client may end its side
   once its requests are sent. The server stops one whose stream is quiet,
   as the client may also have left ([watch]). *)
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

(* Whether the connection is over, for a request that has just come: it then
   ends at once, and no handler gets it. When httpun shuts down, it wakes its
   reader, which finds the next request of a pipeline among the bytes already
   read. *)
let too_late t =
  let over = t.shut || t.failure <> None || t.writing_ended in
  if over then end_requests t;
  over

let shutdown t =
  t.shut <- true;
  end_requests t;
  (match t.codec with
  | Some c -> after_codec t (fun () -> c.shutdown ())
  | None -> ());
  end_reading t;
  wake_writer t

let drain t =
  if not t.draining then (
    t.draining <- true;
    if t.protocol = Some `Http2 && t.failure = None && not t.shut then
      match t.codec with
      | Some c ->
          after_codec t (fun () -> c.goaway ~error:H2.Error_code.NoError ());
          wake_writer t
      | None -> ())

let refused t refusal = after_codec t (fun () -> t.on_refused refusal)

let enhance_your_calm t msg =
  if t.failure = None && not (is_closed t) then (
    refused t (Refused_connection msg);
    t.failure <- Some (`Closed msg);
    end_requests t;
    (match t.codec with
    | Some c ->
        after_codec t (fun () ->
            c.goaway ~error:H2.Error_code.EnhanceYourCalm ~reason:msg ())
    | None -> shutdown t);
    end_reading t;
    wake_writer t)

let fail_because t why =
  if t.failure = None && not (is_closed t) then (
    t.failure <- Some why;
    end_requests t;
    shutdown t)

let fail t msg = fail_because t (`Closed msg)
let timeout t = fail_because t `Timeout

(* [fail], because of what the client sent. *)
let refuse t msg =
  if t.failure = None && not (is_closed t) then (
    refused t (Refused_connection msg);
    fail t msg)

let slow t ?request during =
  let meth, target =
    match request with
    | Some (meth, target) -> (Some meth, Some target)
    | None -> (None, None)
  in
  refused t (Slow_client { during; meth; target })

(* HTTP/1.1: the response is over, and the rest of the request's body is
   being thrown away. *)
let discarding t =
  t.protocol = Some `Http1 && t.active_count = 0 && h1_body_open t

(* Whether to go on reading for a while once the output has ended: closing the
   socket with bytes not read, or before those on their way, resets the
   connection, and the client may lose the response (RFC 9112 §9.6). Over
   HTTP/2, a client always has something to send, such as WINDOW_UPDATE
   frames: this is for the end of a graceful shutdown, or for the GOAWAY frame
   that tells the client its error. *)
let should_linger t =
  (t.linger || (t.protocol = Some `Http2 && not t.shut))
  && (not t.eof) && t.failure = None

(* What the server waits for from a client that has not sent a whole request,
   if it has started: a client may also open a connection and not use it. *)
let waits_for t =
  match (t.codec, t.tls) with
  | None, Tls _ -> Some `Handshake
  | None, _ -> if t.plen > 0 then Some `Headers else None
  | Some _, _ -> (
      match (t.protocol, t.tap) with
      | Some `Http1, _ -> if t.plen > 0 then Some `Headers else None
      | _, Some tap when H2_tap.in_progress tap -> Some `Headers
      | _ -> None)

let has_partial_head t =
  match t.codec with
  | None -> true
  | Some _ -> (
      match t.protocol with
      | Some `Http1 -> t.plen > 0 && at_h1_head t
      | Some `Http2 -> (
          match t.tap with Some tap -> H2_tap.in_progress tap | None -> false)
      | None -> true)

(* Discard an unread HTTP/1.1 request body in O(1) memory instead of letting
   httpun buffer it indefinitely, closing the connection if it exceeds
   [max_plain]. *)
let drain_h1_body t b =
  let discarded = ref 0 in
  let rec step () =
    if not (t.shut || t.failure <> None) then
      if H.Body.Reader.is_closed b then maybe_expect_h1_head t
      else
        H.Body.Reader.schedule_read b
          ~on_eof:(fun () -> maybe_expect_h1_head t)
          ~on_read:(fun _ ~off:_ ~len ->
            discarded := !discarded + len;
            if !discarded > max_plain then shutdown t else step ())
  in
  step ()

let response_done ?(drain = true) r =
  r.finished <- true;
  if r.body_ended || r.pending_eof = None then forget r;
  if r.conn.protocol = Some `Http1 && r.conn.active_count = 0 then
    r.conn.h1_latest <- None;
  (if drain then
     match r.reader with
     | R1 b
       when (not r.body_ended) && r.pending_eof = None
            && not (H.Body.Reader.is_closed b) ->
         r.body_ended <- true;
         drain_h1_body r.conn b
     | R1 _ | R2 _ | R_pass -> ());
  maybe_expect_h1_head r.conn

let ended r = r.ended
let connection r = r.conn

(* HTTP/1.1: from now on, reads while the request in progress lasts, to see the
   client's end ([watches_end]). Such a read finds nothing most of the time, and
   costs two system calls: a short request is over before it is of use. *)
let watch_end t =
  if (not t.watching) && t.protocol = Some `Http1 && t.active_count > 0 then (
    t.watching <- true;
    wake_reader t)

(* [k] is called when the request ends early, and when the client ends its
   side of the connection, until the result is called. *)
let watch r k =
  let w = { notify = k } in
  r.watchers <- r.watchers @ [ w ];
  fun () -> r.watchers <- List.filter (fun w' -> w' != w) r.watchers

let finished r = r.finished
let responded r = r.responded
let has_body r = r.has_body
let version r = r.version
let client_ended r = r.conn.eof
let meth r = r.meth
let target r = r.target
let headers r = r.headers
let expect r = r.expect
let request_protocol r = match r.q with Q1 _ -> `Http1 | Q2 _ -> `Http2
let supports_trailers r = match r.q with Q2 _ -> true | Q1 _ -> not r.h1_0

(* With ocaml-tls: the certificate that the client gave, which the
   configuration's authenticator accepted. *)
let client_certificate r = r.conn.peer_cert

let https r =
  match r.conn.tls with
  | No_tls -> false
  | External_tls | Tls _ | Tls_closed -> true

(* RFC 9110 §10.1.1: send [100 Continue] once, when the handler starts reading
   an open request body over HTTP/1.1 or HTTP/2 (never HTTP/1.0). *)
let maybe_send_continue r =
  if
    r.expect = `Continue && (not r.continued) && (not r.responded)
    && (not r.h1_0) && (not r.body_ended) && r.ended = None
  then
    let body_open =
      match r.reader with
      | R1 b -> not (H.Body.Reader.is_closed b)
      | R2 b -> not (H2.Body.Reader.is_closed b)
      | R_pass -> false
    in
    if body_open then (
      r.continued <- true;
      r.conn.writer_at_yield <- false;
      match r.q with
      | Q1 q -> (
          try H.Reqd.respond_with_string q (H.Response.create `Continue) ""
          with Failure _ -> ())
      | Q2 q -> (
          try H2.Reqd.respond_with_string q (H2.Response.create `Continue) ""
          with Failure _ -> ()))

let wake = function Some k -> k () | None -> ()

let pass_flushed p =
  let ready, waiting = List.partition (fun (n, _) -> n <= p.done_) p.marks in
  p.marks <- waiting;
  List.iter (fun (_, k) -> k ()) (List.rev ready)

let pass_codec t p =
  let deliver bs ~off ~len =
    match p.on_read with
    | Some (on_read, _) when len > 0 ->
        p.on_read <- None;
        let chunk = Bigstringaf.copy bs ~off ~len in
        after_codec t (fun () -> on_read chunk ~off:0 ~len);
        len
    | _ -> 0
  in
  {
    next_read_operation =
      (fun () ->
        if p.closed || p.input_ended then `Close
        else if p.on_read <> None then `Read
        else `Yield);
    read = deliver;
    read_eof =
      (fun bs ~off ~len ->
        let used = deliver bs ~off ~len in
        if len > used then
          p.held <-
            p.held ^ Bigstringaf.substring bs ~off:(off + used) ~len:(len - used);
        p.input_ended <- true;
        (match p.on_read with
        | Some (_, on_eof) ->
            p.on_read <- None;
            after_codec t on_eof
        | None -> ());
        len);
    yield_reader = (fun k -> p.reader_waiting <- Some k);
    next_write_operation =
      (fun () ->
        if not (Queue.is_empty p.queue) then (
          let data = List.of_seq (Queue.to_seq p.queue) in
          Queue.clear p.queue;
          `Write data)
        else if p.closed then `Close
        else `Yield);
    report_write_result =
      (function
      | `Ok n ->
          p.done_ <- p.done_ + n;
          pass_flushed p
      | `Closed ->
          p.closed <- true;
          Queue.clear p.queue;
          p.done_ <- p.queued;
          pass_flushed p);
    yield_writer = (fun k -> p.writer_waiting <- Some k);
    goaway = (fun ?error:_ ?reason:_ () -> ());
    client_errors = (fun () -> 0);
    pending_output = (fun () -> 0);
    shutdown =
      (fun () ->
        p.closed <- true;
        p.on_read <- None;
        Queue.clear p.queue;
        p.done_ <- p.queued;
        pass_flushed p;
        let r = p.reader_waiting and w = p.writer_waiting in
        p.reader_waiting <- None;
        p.writer_waiting <- None;
        wake r;
        wake w);
  }

let pump_ref = ref (fun (_ : t) -> ())

let read_body r ~on_chunk ~on_eof =
  let once = ref false in
  let eof () =
    if not !once then (
      once := true;
      r.pending_eof <- None;
      (if r.ended = None then
         match r.q with
         | Q2 q when H2.Reqd.is_reset q ->
             (* Such as after an early response: not the end of the body. *)
             end_early r (`Closed "the request's stream was reset")
         | Q2 q -> (
             r.body_ended <- true;
             match H2.Reqd.request_trailers q with
             | Some ts -> r.h2_trailers <- H2.Headers.to_list ts
             | None -> ())
         | Q1 _ -> r.body_ended <- true);
      if r.finished then forget r;
      maybe_expect_h1_head r.conn;
      on_eof ())
  in
  let chunk buf ~off ~len =
    if not !once then (
      once := true;
      r.pending_eof <- None;
      r.last_read <- r.conn.now ();
      if r.finished then forget r;
      on_chunk buf ~off ~len)
  in
  if r.ended <> None || r.body_ended then on_eof ()
  else (
    r.last_read <- r.conn.now ();
    maybe_send_continue r;
    if r.finished then add_active r;
    r.pending_eof <- Some eof;
    match r.reader with
    | R1 b -> H.Body.Reader.schedule_read b ~on_eof:eof ~on_read:chunk
    | R2 b ->
        (* Defer [on_eof] until after the codec returns so [look_at_resets]
           can mark a reset stream ended before the reader sees EOF. *)
        H2.Body.Reader.schedule_read b
          ~on_eof:(fun () -> after_codec r.conn eof)
          ~on_read:chunk
    | R_pass -> (
        match r.conn.pass with
        | None -> eof ()
        | Some p ->
            if p.held <> "" then (
              let s = p.held in
              p.held <- "";
              let n = String.length s in
              chunk (Bigstringaf.of_string s ~off:0 ~len:n) ~off:0 ~len:n)
            else if p.input_ended || p.closed then eof ()
            else (
              p.on_read <- Some (chunk, eof);
              !pump_ref r.conn;
              let k = p.reader_waiting in
              p.reader_waiting <- None;
              wake k;
              wake_reader r.conn)))

let trailers r =
  match r.reader with
  | R1 b when r.body_ended -> H.Headers.to_list (H.Body.Reader.trailers b)
  | R2 _ when r.body_ended -> r.h2_trailers
  | R1 _ | R2 _ | R_pass -> []

let validate_headers headers =
  List.iter
    (fun (n, v) ->
      if not (Navette_kit.Headers.is_name n) then
        invalid_arg (Printf.sprintf "Httpd: invalid header name %S" n);
      if not (Navette_kit.Headers.is_value v) then
        invalid_arg (Printf.sprintf "Httpd: invalid header value for %s" n))
    headers

let validate_status status =
  if status < 100 || status > 599 then
    invalid_arg (Printf.sprintf "Httpd: invalid status code %d" status)

let equal_lower s lower =
  let n = String.length s in
  n = String.length lower
  &&
  let rec go i =
    if i = n then true
    else
      let c = String.unsafe_get s i in
      let c =
        if c >= 'A' && c <= 'Z' then Char.unsafe_chr (Char.code c + 32) else c
      in
      c = String.unsafe_get lower i && go (i + 1)
  in
  go 0

let lowercase_ascii_if_needed s =
  let n = String.length s in
  let rec has_upper i =
    if i = n then false
    else
      let c = String.unsafe_get s i in
      (c >= 'A' && c <= 'Z') || has_upper (i + 1)
  in
  if has_upper 0 then String.lowercase_ascii s else s

(* The headers that HTTP/2 does not allow, which a response for HTTP/1.1
   may have (RFC 9113 §8.2.2). *)
let connection_specific name =
  match name with
  | "connection" | "keep-alive" | "proxy-connection" | "transfer-encoding"
  | "upgrade" | "te" ->
      true
  | _ -> false

let is_sensitive_response name =
  match name with
  | "set-cookie" | "www-authenticate" | "proxy-authenticate" -> true
  | _ -> false

let h2_headers headers =
  match headers with
  | [] -> H2.Headers.empty
  | _ ->
      let nominated =
        if List.exists (fun (n, _) -> equal_lower n "connection") headers then
          List.concat_map
            (fun (n, v) ->
              if equal_lower n "connection" then
                List.filter_map
                  (fun s ->
                    let s = lowercase_ascii_if_needed (String.trim s) in
                    if s = "" then None else Some s)
                  (String.split_on_char ',' v)
              else [])
            headers
        else []
      in
      List.fold_left
        (fun acc (n, v) ->
          if String.length n > 0 && String.unsafe_get n 0 = ':' then acc
          else
            let n = lowercase_ascii_if_needed n in
            if connection_specific n || (nominated <> [] && List.mem n nominated)
            then acc
            else H2.Headers.add acc ~sensitive:(is_sensitive_response n) n v)
        H2.Headers.empty headers

let check_respond r ~status =
  if r.responded then invalid_arg "Httpd.Connection: a second response";
  r.status <- status;
  r.responded <- true

let has_connection_close headers =
  List.exists
    (fun (n, v) ->
      equal_lower n "connection"
      && List.exists
           (fun s -> equal_lower (String.trim s) "close")
           (String.split_on_char ',' v))
    headers

let unread_body_too_large r =
  match
    List.find_map
      (fun (n, v) ->
        if equal_lower n "content-length" then
          Int64.of_string_opt (String.trim v)
        else None)
      r.headers
  with
  | Some n -> n > Int64.of_int max_plain
  | None -> false

let h1_should_close_without_drain r =
  match r.reader with
  | R1 b
    when (not r.body_ended) && r.pending_eof = None
         && not (H.Body.Reader.is_closed b) ->
      unread_body_too_large r
      || ((r.expect = `Continue || r.expect = `Unsupported) && not r.continued)
  | R1 _ | R2 _ | R_pass -> false

(* HTTP/1.1: to call before the end of the response, when httpun may close the
   request's body, and the connection with it. *)
let note_unread_body r =
  match r.reader with
  | R1 b when not (H.Body.Reader.is_closed b) -> r.conn.linger <- true
  | R1 _ | R2 _ | R_pass -> ()

(* HTTP/1.1: the headers of a response, with [Connection: close] if the
   connection cannot go on after it. *)
let h1_headers r ~close headers =
  if
    (close || r.must_close || r.conn.draining)
    && not (has_connection_close headers)
  then headers @ [ ("connection", "close") ]
  else
    match r.q with
    | Q1 q
      when r.h1_0
           && H.Request.persistent_connection (H.Reqd.request q)
           && not
                (List.exists (fun (n, _) -> equal_lower n "connection") headers)
      ->
        (* An HTTP/1.0 client that asked for it takes the connection as closing
           unless the response says otherwise (RFC 9112 §C.2.2), and may then
           read until it closes. *)
        headers @ [ ("connection", "keep-alive") ]
    | Q1 _ | Q2 _ -> headers

(* httpun does not end a connection after a CONNECT, which could have opened a
   tunnel. *)
let is_connect r = String.equal r.meth "CONNECT"

let close_after_connect t =
  t.close_when_done <- true;
  (* The client may have sent what it meant for the tunnel. *)
  t.linger <- true

(* A response's body whose end the closing of the connection tells, for want
   of a length and of HTTP/1.1's chunks. *)
let close_delimited r = r.h1_0

let has_length headers =
  List.exists
    (fun (n, _) ->
      equal_lower n "content-length" || equal_lower n "transfer-encoding")
    headers

let track r =
  if not r.tracked then (
    r.tracked <- true;
    r.conn.unsent <- r :: r.conn.unsent)

(* A response whose body is [body], all of it. *)
let respond_string r ~status ~headers body =
  validate_status status;
  validate_headers headers;
  check_respond r ~status;
  if r.ended = None then (
    let closing_h1 = ref false in
    (match r.q with
    | Q1 q -> (
        note_unread_body r;
        let close_h1 = h1_should_close_without_drain r in
        if close_h1 then closing_h1 := true;
        let headers = h1_headers r ~close:close_h1 headers in
        if is_connect r then close_after_connect r.conn;
        let resp =
          H.Response.create
            ~headers:(H.Headers.of_list headers)
            (H.Status.of_code status)
        in
        r.written <- String.length body;
        try H.Reqd.respond_with_string q resp body with Failure _ -> ())
    | Q2 q -> (
        let resp =
          H2.Response.create ~headers:(h2_headers headers)
            (H2.Status.of_code status)
        in
        let body_open =
          match r.reader with
          | R2 b -> (not r.body_ended) && not (H2.Body.Reader.is_closed b)
          | R1 _ | R_pass -> false
        in
        try
          if body = "" && body_open then
            (* Use streaming + close so h2's [close_stream] resets the still-
               open stream with NO_ERROR instead of leaving the client uploading
               and holding a concurrent-stream slot. *)
            let w =
              H2.Reqd.respond_with_streaming q ~flush_headers_immediately:true
                resp
            in
            H2.Body.Writer.close w
          else (
            H2.Reqd.respond_with_string q resp body;
            r.written <- String.length body;
            if body <> "" then track r)
        with Failure _ -> ()));
    r.conn.writer_at_yield <- false;
    response_done ~drain:(not !closing_h1) r;
    wake_reader r.conn)

let respond r ~status ~headers =
  validate_status status;
  validate_headers headers;
  check_respond r ~status;
  if r.ended <> None then r.writer <- Dropped
  else
    r.writer <-
      (match r.q with
      | Q1 q -> (
          let close_h1 = h1_should_close_without_drain r in
          if close_h1 then r.no_drain <- true;
          let headers =
            h1_headers r
              ~close:
                (close_h1 || (close_delimited r && not (has_length headers)))
              headers
          in
          if is_connect r then close_after_connect r.conn;
          let resp =
            H.Response.create
              ~headers:(H.Headers.of_list headers)
              (H.Status.of_code status)
          in
          try
            W1
              (H.Reqd.respond_with_streaming ~flush_headers_immediately:true q
                 resp)
          with Failure _ -> Dropped)
      | Q2 q -> (
          let resp =
            H2.Response.create ~headers:(h2_headers headers)
              (H2.Status.of_code status)
          in
          try
            W2
              (H2.Reqd.respond_with_streaming q ~flush_headers_immediately:true
                 resp)
          with Failure _ -> Dropped));
  r.conn.writer_at_yield <- false;
  wake_reader r.conn

let upgrade r ~headers ~on_ready =
  validate_headers headers;
  (match r.q with
  | Q1 _ when not r.h1_0 -> ()
  | Q1 _ | Q2 _ ->
      invalid_arg "Httpd.Connection.upgrade: upgrade requires HTTP/1.1");
  if r.has_body && not r.body_ended then
    invalid_arg "Httpd.Connection.upgrade: request body not completely read";
  check_respond r ~status:101;
  let t = r.conn in
  if r.ended <> None || t.failure <> None || t.shut then (
    r.writer <- Dropped;
    wake_reader t;
    on_ready false)
  else
    match r.q with
    | Q2 _ -> assert false
    | Q1 q -> (
        let fired = ref false in
        r.upgrading <- true;
        let rec done_ ok =
          if not !fired then (
            fired := true;
            r.upgrading <- false;
            r.flushes <- List.filter (fun k -> k != on_abort) r.flushes;
            on_ready ok)
        and on_abort () = done_ false in
        r.flushes <- on_abort :: r.flushes;
        let on_flushed () =
          after_codec t (fun () ->
              if !fired || r.ended <> None || t.failure <> None || t.shut then
                done_ false
              else
                let held =
                  if t.plen > 0 then (
                    let s =
                      Bigstringaf.substring t.plain ~off:t.poff ~len:t.plen
                    in
                    t.poff <- 0;
                    t.plen <- 0;
                    s)
                  else ""
                in
                let p =
                  {
                    on_read = None;
                    reader_waiting = None;
                    held;
                    input_ended = t.eof || t.reading_ended;
                    queue = Queue.create ();
                    queued = 0;
                    done_ = 0;
                    marks = [];
                    writer_waiting = None;
                    closed = false;
                  }
                in
                t.pass <- Some p;
                t.codec <- Some (pass_codec t p);
                t.h1_head <- None;
                t.h1_body <- None;
                t.reader_yielded <- false;
                t.writer_yielded <- false;
                r.reader <- R_pass;
                r.writer <- W_pass;
                r.body_ended <- false;
                wake_reader t;
                wake_writer t;
                done_ true)
        in
        try
          H.Reqd.respond_with_upgrade q (H.Headers.of_list headers) on_flushed;
          wake_writer t
        with Failure _ ->
          r.writer <- Dropped;
          wake_reader t;
          done_ false)

let close_upgraded r =
  match (r.writer, r.conn.pass) with
  | W_pass, Some p ->
      r.finished <- true;
      if r.flushes = [] then forget r;
      if not p.closed then (
        p.closed <- true;
        let rw = p.reader_waiting and ww = p.writer_waiting in
        p.reader_waiting <- None;
        p.writer_waiting <- None;
        wake rw;
        wake ww;
        (match p.on_read with
        | Some (_, on_eof) ->
            p.on_read <- None;
            on_eof ()
        | None -> ());
        wake_reader r.conn;
        wake_writer r.conn)
  | _ -> ()

let h1_stage_size = 0x10000

let write_substring r s ~off ~len =
  match r.writer with
  | W1 w ->
      r.conn.writer_at_yield <- false;
      r.written <- r.written + len;
      if len > 0 && len <= h1_stage_size && not r.conn.h1_wbuf_busy then (
        let buf =
          match r.conn.h1_wbuf with
          | Some b -> b
          | None ->
              let b = Bigstringaf.create h1_stage_size in
              r.conn.h1_wbuf <- Some b;
              b
        in
        Bigstringaf.blit_from_string s ~src_off:off buf ~dst_off:0 ~len;
        r.conn.h1_wbuf_busy <- true;
        H.Body.Writer.schedule_bigstring w buf ~off:0 ~len)
      else H.Body.Writer.write_string w ~off ~len s
  | W2 w ->
      r.conn.writer_at_yield <- false;
      r.written <- r.written + len;
      H2.Body.Writer.write_string w ~off ~len s
  | W_pass -> (
      match r.conn.pass with
      | Some p when (not p.closed) && len > 0 ->
          Queue.push (String.sub s off len) p.queue;
          p.queued <- p.queued + len;
          let w = p.writer_waiting in
          p.writer_waiting <- None;
          wake w;
          wake_writer r.conn
      | _ -> ())
  | No_writer -> invalid_arg "Httpd.Connection.write: no response"
  | Dropped -> ()

let write r s =
  match r.writer with
  | W1 w ->
      r.conn.writer_at_yield <- false;
      r.written <- r.written + String.length s;
      H.Body.Writer.write_string w s
  | W2 w ->
      r.conn.writer_at_yield <- false;
      r.written <- r.written + String.length s;
      H2.Body.Writer.write_string w s
  | W_pass -> (
      match r.conn.pass with
      | Some p when (not p.closed) && s <> "" ->
          Queue.push s p.queue;
          p.queued <- p.queued + String.length s;
          let w = p.writer_waiting in
          p.writer_waiting <- None;
          wake w;
          wake_writer r.conn
      | _ -> ())
  | No_writer -> invalid_arg "Httpd.Connection.write: no response"
  | Dropped -> ()

(* [k] is called once: by the codec, or by [end_early], whichever comes
   first. *)
let flush r k =
  let fired = ref false in
  let rec once () =
    if not !fired then (
      fired := true;
      r.flushes <- List.filter (fun k' -> k' != once) r.flushes;
      if r.finished && r.flushes = [] && (r.body_ended || r.pending_eof = None)
      then forget r;
      k ())
  in
  match r.writer with
  | W1 w when r.ended = None ->
      r.flushes <- once :: r.flushes;
      let written = r.written in
      H.Body.Writer.flush w (fun reason ->
          r.conn.h1_wbuf_busy <- false;
          if reason = `Written then r.sent <- max r.sent written;
          once ())
  | W2 w when r.ended = None ->
      r.flushes <- once :: r.flushes;
      track r;
      H2.Body.Writer.flush w (fun _ -> once ())
  | W_pass when r.ended = None -> (
      match r.conn.pass with
      | Some p when p.done_ < p.queued ->
          r.flushes <- once :: r.flushes;
          p.marks <- (p.queued, once) :: p.marks;
          wake_writer r.conn
      | _ -> k ())
  | _ -> k ()

let close_body ?(trailers = []) r =
  validate_headers trailers;
  r.conn.writer_at_yield <- false;
  (match r.writer with
  | W1 w ->
      note_unread_body r;
      if trailers <> [] then
        H.Body.Writer.schedule_trailers w (H.Headers.of_list trailers);
      H.Body.Writer.close w
  | W2 w ->
      (match r.q with
      | Q2 q when trailers <> [] -> (
          try H2.Reqd.schedule_trailers q (h2_headers trailers)
          with Failure _ -> ())
      | _ -> ());
      H2.Body.Writer.close w
  | W_pass -> close_upgraded r
  | No_writer -> invalid_arg "Httpd.Connection.close_body: no response"
  | Dropped -> ());
  if r.ended = None && r.writer <> W_pass then
    response_done ~drain:(not r.no_drain) r

let abort ?(reason = `Closed "the response was aborted") r =
  if r.ended = None then (
    (* Whether httpun has the response: if it could not take it, it would now
       try to send a 500, and raise. *)
    let started =
      r.responded && match r.writer with Dropped -> false | _ -> true
    in
    end_early r reason;
    if r.conn.pass <> None then shutdown r.conn
    else
      match r.q with
      | Q1 q ->
          if started then
            after_codec r.conn (fun () -> H.Reqd.report_exn q Aborted)
          else shutdown r.conn
      | Q2 q -> after_codec r.conn (fun () -> H2.Reqd.report_exn q Aborted))

(* The client is too slow for this request. *)
let too_slow r during =
  if r.ended = None then (
    slow r.conn ~request:(r.meth, r.target) during;
    abort ~reason:`Timeout r)

(* HTTP/2: a read of a body has waited [idle] seconds. The bytes of bodies
   that their handlers do not read may hold the connection's window, and the
   client cannot send what the read waits for. If they hold most of it, the
   requests whose body has not been read for [idle] end, the one that holds
   the most first, until a stream's window is free, and what h2 waits for
   before it gives the connection's window back: half of it, up to 1 MiB
   (its [update_threshold]). Whether one ended. *)
let free_window r ~idle =
  let t = r.conn in
  match r.q with
  | Q1 _ -> false
  | Q2 _ ->
      let pending r =
        match r.q with
        | Q2 q when r.ended = None -> H2.Reqd.pending_request_body_bytes q
        | Q1 _ | Q2 _ -> 0
      in
      let held = ref 0 in
      iter_active (fun r -> held := !held + pending r) t;
      let half = t.connection_window / 2 in
      let bound =
        t.connection_window
        - max (min t.stream_window half) (min (1024 * 1024) half)
      in
      if !held <= bound then false
      else
        let now = t.now () in
        let unread = ref [] in
        iter_active
          (fun r ->
            let n = pending r in
            if n > 0 && r.pending_eof = None && now -. r.last_read >= idle then
              unread := (n, r) :: !unread)
          t;
        let rec go ended = function
          | (n, r) :: l when !held > bound ->
              held := !held - n;
              abort
                ~reason:
                  (`Closed
                     "the request's body was not read, and held the window") r;
              go true l
          | _ -> ended
        in
        go false (List.sort (fun (a, _) (b, _) -> compare b a) !unread)

(* {1 The codecs} *)

(* Coalesce small iovec lists (<= 64 KiB) into a single string directly from
   the codec's bigstrings, avoiding intermediate per-iovec strings and a second
   concatenation copy in the drivers. *)
let strings_of_iovecs buffer_of iovecs =
  match iovecs with
  | [] -> []
  | [ iov ] ->
      let buffer, off, len = buffer_of iov in
      [ Bigstringaf.substring buffer ~off ~len ]
  | _ ->
      let total =
        List.fold_left
          (fun acc iov ->
            let _, _, len = buffer_of iov in
            acc + len)
          0 iovecs
      in
      if total <= 65536 then (
        let dst = Bytes.create total in
        let pos = ref 0 in
        List.iter
          (fun iov ->
            let buffer, off, len = buffer_of iov in
            Bigstringaf.blit_to_bytes buffer ~src_off:off dst ~dst_off:!pos ~len;
            pos := !pos + len)
          iovecs;
        [ Bytes.unsafe_to_string dst ])
      else
        List.map
          (fun iov ->
            let buffer, off, len = buffer_of iov in
            Bigstringaf.substring buffer ~off ~len)
          iovecs

let parse_expect headers =
  if not (List.exists (fun (n, _) -> equal_lower n "expect") headers) then `None
  else
    let tokens =
      List.concat_map
        (fun (n, v) ->
          if equal_lower n "expect" then
            List.filter_map
              (fun s ->
                let s = String.trim s in
                if s = "" then None else Some (lowercase_ascii_if_needed s))
              (String.split_on_char ',' v)
          else [])
        headers
    in
    match tokens with
    | [] -> `None
    | _ when List.for_all (fun s -> s = "100-continue") tokens -> `Continue
    | _ -> `Unsupported

(* RFC 9112 §6.1: a request with both headers may be an attempt at smuggling
   one past a proxy that read the other. Transfer-Encoding wins, and the
   connection MUST close after the response: what follows is not a request. *)
let has_both_lengths headers =
  let has name = List.exists (fun (n, _) -> equal_lower n name) headers in
  has "transfer-encoding" && has "content-length"

(* {2 What a request's line may hold}

   httpun and h2 refuse what would break the framing (CR, LF, NUL), and leave
   the rest to the server: RFC 9112 §3 and RFC 9113 §8.3.1 are stricter. *)

(* Visible ASCII, but [#]: a fragment is not sent. *)
let is_target_char c = c > ' ' && c < '\127' && c <> '#'

let all p s =
  let rec go i = i = String.length s || (p s.[i] && go (i + 1)) in
  go 0

(* RFC 3986 §3.2.2: eight groups of up to four hexadecimal digits, where one
   "::" stands for some that are zero, and an IPv4 address may stand for the last
   two. *)
let is_ipv6 s =
  let digits p max g =
    g <> "" && String.length g <= max && String.for_all p g
  in
  let dec c = c >= '0' && c <= '9' in
  let hex c = dec c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F') in
  let is_ipv4 g =
    match String.split_on_char '.' g with
    | [ _; _; _; _ ] as l ->
        List.for_all (fun n -> digits dec 3 n && int_of_string n <= 255) l
    | _ -> false
  in
  (* How many groups [s] has; more than eight if it is not valid. *)
  let count ~last s =
    if s = "" then 0
    else
      let rec go n = function
        | [] -> n
        | [ g ] when last && is_ipv4 g -> n + 2
        | g :: l -> if digits hex 4 g then go (n + 1) l else 9
      in
      go 0 (String.split_on_char ':' s)
  in
  let len = String.length s in
  let rec gap i =
    if i + 1 >= len then None
    else if s.[i] = ':' && s.[i + 1] = ':' then Some i
    else gap (i + 1)
  in
  match gap 0 with
  | None -> count ~last:true s = 8
  | Some i ->
      count ~last:false (String.sub s 0 i)
      + count ~last:true (String.sub s (i + 2) (len - i - 2))
      < 8

(* A [Host] or an [:authority]: no user, path or query. Empty, as RFC 9112
   §3.2 allows when the target has no host. *)
let is_host s =
  let len = String.length s in
  let digit c = c >= '0' && c <= '9' in
  let hex c = digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F') in
  (* From [i], where the host ends: nothing, or a port, which may be empty. *)
  let rec port i n = i = len || (digit s.[i] && port_digit i n)
  and port_digit i n =
    let n = (10 * n) + Char.code s.[i] - Char.code '0' in
    n <= 65535 && port (i + 1) n
  in
  let port i = i = len || (s.[i] = ':' && port (i + 1) 0) in
  (* RFC 3986 §3.2.2: a name, or an IPv4 address, which looks like one. *)
  let rec name i =
    if i = len then true
    else
      match s.[i] with
      | 'a' .. 'z'
      | 'A' .. 'Z'
      | '0' .. '9'
      | '-' | '.' | '_' | '~' | '!' | '$' | '&' | '\'' | '(' | ')' | '*' | '+'
      | ',' | ';' | '=' ->
          name (i + 1)
      | '%' -> i + 2 < len && hex s.[i + 1] && hex s.[i + 2] && name (i + 3)
      | ':' -> i > 0 && port i
      | _ -> false
  in
  if len > 0 && s.[0] = '[' then
    match String.index_opt s ']' with
    | Some i -> is_ipv6 (String.sub s 1 (i - 1)) && port (i + 1)
    | None -> false
  else name 0

(* RFC 9112 §3.2.3: host ":" port, for CONNECT. *)
let is_authority s =
  s <> "" && is_host s
  &&
  match String.rindex_opt s ':' with
  | Some i when i > 0 && i < String.length s - 1 ->
      all
        (fun c -> c >= '0' && c <= '9')
        (String.sub s (i + 1) (String.length s - i - 1))
  | _ -> false

let is_origin_form s = s <> "" && s.[0] = '/' && all is_target_char s

(* The target that the handler gets, given as [meth target] in a request's
   line (HTTP/1.1) or in [:path] (HTTP/2), and the host that it names, for
   the absolute form, or [None] if the server refuses it. *)
type target =
  | Origin of string
  | Absolute of { target : string; host : string }

let check_target ~absolute ~meth target =
  match target with
  | "*" when meth = "OPTIONS" -> Some (Origin target)
  | _ when meth = "CONNECT" ->
      if is_authority target then Some (Origin target) else None
  | _ when is_origin_form target -> Some (Origin target)
  | _ when absolute && all is_target_char target -> (
      (* RFC 9112 §3.2.2: the absolute form, as to a proxy. *)
      match String.index_opt target ':' with
      | Some i
        when (match String.lowercase_ascii (String.sub target 0 i) with
               | "http" | "https" -> true
               | _ -> false)
             && String.length target >= i + 3
             && String.sub target (i + 1) 2 = "//" -> (
          let rest = String.sub target (i + 3) (String.length target - i - 3) in
          let n = String.length rest in
          let j =
            match (String.index_opt rest '/', String.index_opt rest '?') with
            | Some a, Some b -> min a b
            | Some a, None | None, Some a -> a
            | None, None -> n
          in
          let host = String.sub rest 0 j and path = String.sub rest j (n - j) in
          if host = "" || not (is_host host) then None
          else
            match path with
            (* RFC 9112 §3.2.4: a proxy's last hop sends "*". *)
            | "" when meth = "OPTIONS" -> Some (Absolute { target = "*"; host })
            | "" -> Some (Absolute { target = "/"; host })
            | _ when path.[0] = '?' ->
                Some (Absolute { target = "/" ^ path; host })
            | _ -> Some (Absolute { target = path; host }))
      | _ -> None)
  | _ -> None

(* RFC 9110 §5.5: no control character in a value. The codecs only refuse
   those that would end it. *)
let headers_ok headers =
  List.for_all
    (fun (n, v) ->
      Navette_kit.Headers.is_value v
      && ((not (equal_lower n "host")) || is_host v))
    headers

(* The headers, with [Host] as the target's: RFC 9112 §3.2.2 says that it
   wins. In the place of the first [Host], if any. *)
let with_host host headers =
  let seen = ref false in
  let l =
    List.filter_map
      (fun ((n, _) as h) ->
        if not (equal_lower n "host") then Some h
        else if !seen then None
        else (
          seen := true;
          Some (n, host)))
      headers
  in
  if !seen then l else ("Host", host) :: l

let request_of_h1 t q =
  let req = H.Reqd.request q in
  let b = H.Reqd.request_body q in
  let headers = H.Headers.to_list req.headers in
  let meth = H.Method.to_string req.meth in
  let checked =
    if req.version.major <> 1 then Error 505
    else if String.length req.target > t.max_target then Error 414
    else if not (Navette_kit.Headers.is_name meth && headers_ok headers) then
      Error 400
    else
      match check_target ~absolute:true ~meth req.target with
      | None -> Error 400
      | Some (Origin target) -> Ok (target, headers)
      | Some (Absolute { target; host }) -> Ok (target, with_host host headers)
  in
  let target, headers =
    match checked with Ok th -> th | Error _ -> (req.target, headers)
  in
  t.h1_body <- Some b;
  t.watching <- false;
  t.h1_latest <- Some (meth, req.target);
  let h1_0 =
    req.version.major < 1 || (req.version.major = 1 && req.version.minor < 1)
  in
  (* HTTP/1.0 has no upgrade: a server MUST ignore the field (RFC 9110 §7.8),
     so the handler does not see it. *)
  let headers =
    if h1_0 then Navette_kit.Headers.remove headers "upgrade" else headers
  in
  ( Result.map ignore checked,
    {
      conn = t;
      q = Q1 q;
      meth;
      target;
      headers;
      expect = parse_expect headers;
      version = (req.version.major, req.version.minor);
      pace = None;
      written = 0;
      gone = 0;
      held_since = None;
      status = 0;
      sent = 0;
      on_sent = None;
      h1_0;
      must_close = String.equal meth "CONNECT" || has_both_lengths headers;
      has_body = not (H.Body.Reader.is_closed b);
      reader = R1 b;
      continued = false;
      no_drain = false;
      body_ended = false;
      h2_trailers = [];
      pending_eof = None;
      writer = No_writer;
      responded = false;
      upgrading = false;
      finished = false;
      ended = None;
      flushes = [];
      watchers = [];
      last_read = t.now ();
      tracked = false;
      last_gone = -1;
      overdue = false;
      stop_deadline = ignore;
      in_active = false;
      prev_active = None;
      next_active = None;
    } )

(* The [cookie] fields as one, in the first's place: HTTP/2 clients may split
   the header, and whoever is not HTTP/2 must see it whole (RFC 9113
   §8.2.3). *)
let join_cookies l =
  match List.filter (fun (n, _) -> String.equal n "cookie") l with
  | [] | [ _ ] -> l
  | cookies ->
      let joined = String.concat "; " (List.map snd cookies) in
      let first = ref true in
      List.filter_map
        (fun ((n, _) as header) ->
          if not (String.equal n "cookie") then Some header
          else if !first then (
            first := false;
            Some (n, joined))
          else None)
        l

(* An HTTP/2 request's headers, with [Host] from [:authority] when it has
   none, as HTTP/1.1's would have it first. *)
let h2_request_headers (req : H2.Request.t) =
  let l = H2.Headers.to_list req.headers in
  let authority = List.assoc_opt ":authority" l in
  let l = join_cookies (List.filter (fun (n, _) -> n = "" || n.[0] <> ':') l) in
  match authority with
  | Some a when not (List.mem_assoc "host" l) -> ("host", a) :: l
  | _ -> l

(* Whether the request's [host] fields, if any, name the host of
   [:authority], or, without it, one host: a server SHOULD refuse a request
   where they differ (RFC 9113 §8.3.1). A proxy may have chosen this server, or
   let the request in, by the one, while the handler reads the other. *)
let one_host (req : H2.Request.t) =
  let default_port = if req.scheme = "https" then ":443" else ":80" in
  let normal s =
    let s = String.lowercase_ascii s in
    if String.ends_with ~suffix:default_port s then
      String.sub s 0 (String.length s - String.length default_port)
    else s
  in
  let hosts =
    List.filter_map
      (fun (n, v) ->
        if n = ":authority" || n = "host" then Some (normal v) else None)
      (H2.Headers.to_list req.headers)
  in
  match hosts with
  | [] -> true
  | host :: others -> List.for_all (String.equal host) others

(* Whether the request's method, target and hosts may reach the handler. *)
let h2_checks (req : H2.Request.t) ~meth ~target =
  Navette_kit.Headers.is_name meth
  && check_target ~absolute:false ~meth target <> None
  && List.for_all
       (fun (n, v) ->
         Navette_kit.Headers.is_value v
         && ((n <> ":authority" && n <> "host") || is_host v))
       (H2.Headers.to_list req.headers)
  && one_host req

let request_of_h2 t q =
  let req = H2.Reqd.request q in
  let headers = h2_request_headers req in
  let meth = H2.Method.to_string req.meth in
  (* CONNECT has no [:path]: its target is the [:authority], as over
     HTTP/1.1. *)
  let target =
    if meth = "CONNECT" then
      Option.value (H2.Headers.get req.headers ":authority") ~default:""
    else req.target
  in
  ( (if String.length target > t.max_target then Error 414
     else if h2_checks req ~meth ~target then Ok ()
     else Error 400),
    {
      conn = t;
      q = Q2 q;
      meth;
      target;
      headers;
      expect = parse_expect headers;
      version = (2, 0);
      pace = t.new_pace ();
      written = 0;
      gone = 0;
      held_since = None;
      status = 0;
      sent = 0;
      on_sent = None;
      h1_0 = false;
      must_close = false;
      has_body = not (H2.Body.Reader.is_closed (H2.Reqd.request_body q));
      reader = R2 (H2.Reqd.request_body q);
      continued = false;
      no_drain = false;
      body_ended = false;
      h2_trailers = [];
      pending_eof = None;
      writer = No_writer;
      responded = false;
      upgrading = false;
      finished = false;
      ended = None;
      flushes = [];
      watchers = [];
      last_read = t.now ();
      tracked = false;
      last_gone = -1;
      overdue = false;
      stop_deadline = ignore;
      in_active = false;
      prev_active = None;
      next_active = None;
    } )

let refusal_text = function
  | 414 -> "request target too long\n"
  | 431 -> "request header fields too large\n"
  | 505 -> "HTTP version not supported\n"
  | 417 -> ""
  | _ -> "bad request\n"

(* The headers and the body of the response to a request that the server
   refuses, from the program's page if there is one. Its headers do not say how
   the body is sent, nor whether the connection goes on. *)
let finish_page ~status ~meth page =
  let is_head = meth = Some "HEAD" in
  match page with
  | None ->
      let body = refusal_text status in
      let headers =
        [ ("content-length", string_of_int (String.length body)) ]
      in
      (headers, if is_head then "" else body)
  | Some (headers, body) ->
      let headers =
        List.filter
          (fun (n, _) ->
            let n = lowercase_ascii_if_needed n in
            not (n = "content-length" || connection_specific n))
          headers
      in
      let headers =
        headers @ [ ("content-length", string_of_int (String.length body)) ]
      in
      (headers, if is_head then "" else body)

(* Calls [k] with the response to a request that the server refuses: at once,
   unless the program makes it. It may then come once the client has left, or
   once the connection is over. *)
let refusal_page t ~status ~meth ~target k =
  match t.refusal_page with
  | None -> k (finish_page ~status ~meth None)
  | Some page ->
      t.pages <- t.pages + 1;
      after_codec t (fun () ->
          page ~status ~meth ~target (fun page ->
              t.pages <- t.pages - 1;
              if not (is_closing t || t.writing_ended) then (
                k (finish_page ~status ~meth page);
                t.writer_at_yield <- false;
                wake_writer t)))

(* For [on_refused]: not a target that is too long. *)
let target_of status r = if status = 414 then None else Some r.target

let h1_codec t =
  let error_handler ?request error start =
    let meth, target =
      match request with
      | Some (req : H.Request.t) ->
          (Some (H.Method.to_string req.meth), Some req.target)
      | None -> (None, None)
    in
    (* A handler that has the request learns it from the request's body. *)
    let mid_request = exists_active (fun r -> not r.responded) t in
    if error = `Bad_request && not mid_request then
      refused t (Refused_request { status = 400; meth; target });
    t.linger <- true;
    iter_active
      (fun r ->
        match r.q with
        | Q1 _ when not r.responded ->
            end_early r (`Closed "malformed HTTP/1.1 request")
        | _ -> ())
      t;
    let respond (headers, body) =
      let headers =
        if has_length headers then headers
        else
          headers @ [ ("content-length", string_of_int (String.length body)) ]
      in
      let headers =
        if List.exists (fun (n, _) -> equal_lower n "connection") headers then
          headers
        else headers @ [ ("connection", "close") ]
      in
      let w = start (H.Headers.of_list headers) in
      H.Body.Writer.write_string w body;
      H.Body.Writer.close w
    in
    match error with
    | `Bad_request -> refusal_page t ~status:400 ~meth ~target respond
    | `Bad_gateway ->
        let body = "bad gateway\n" in
        respond
          ( [ ("content-length", string_of_int (String.length body)) ],
            if meth = Some "HEAD" then "" else body )
    | `Internal_server_error | `Exn _ ->
        let body = "internal server error\n" in
        respond
          ( [ ("content-length", string_of_int (String.length body)) ],
            if meth = Some "HEAD" then "" else body )
  in
  let h1_config =
    {
      H.Config.default with
      (* Each connection has these from its start. They are outside the heap,
         and large ones make the major GC run more often when many connections
         open. Faraday allocates a buffer for a write that has no room: the
         body's starts empty, since many connections never stream one. *)
      response_buffer_size = 0x1000;
      response_body_buffer_size = 0;
      stop_between_requests = true;
    }
  in
  let c =
    H.Server_connection.create ~config:h1_config ~error_handler (fun q ->
        let checked, r = request_of_h1 t q in
        add_active r;
        let checked, meth, target =
          match (t.refused_head, checked) with
          | Some (status, meth, target), _ ->
              t.refused_head <- None;
              (Error status, meth, target)
          | None, Error status -> (checked, Some r.meth, target_of status r)
          | None, Ok () -> (checked, None, None)
        in
        match checked with
        | _ when too_late t -> ()
        | Ok () -> after_codec t (fun () -> t.on_request r)
        | Error status ->
            (* What follows may not be a request either. *)
            t.close_when_done <- true;
            refused t (Refused_request { status; meth; target });
            after_codec t (fun () ->
                refusal_page t ~status ~meth ~target (fun (headers, body) ->
                    respond_string r ~status
                      ~headers:(headers @ [ ("connection", "close") ])
                      body)))
  in
  {
    next_read_operation = (fun () -> H.Server_connection.next_read_operation c);
    read = (fun bs ~off ~len -> H.Server_connection.read c bs ~off ~len);
    read_eof = (fun bs ~off ~len -> H.Server_connection.read_eof c bs ~off ~len);
    yield_reader = H.Server_connection.yield_reader c;
    next_write_operation =
      (fun () ->
        match H.Server_connection.next_write_operation c with
        | `Write iovecs -> `Write_iovecs iovecs
        | `Yield -> `Yield
        | `Close _ -> `Close);
    report_write_result = H.Server_connection.report_write_result c;
    yield_writer = H.Server_connection.yield_writer c;
    goaway = (fun ?error:_ ?reason:_ () -> ());
    client_errors = (fun () -> 0);
    pending_output = (fun () -> H.Server_connection.pending_output_bytes c);
    shutdown = (fun () -> H.Server_connection.shutdown c);
  }

let h2_codec t =
  let error_handler ?request error start =
    let meth, target =
      match request with
      | Some (req : H2.Request.t) ->
          (Some (H2.Method.to_string req.meth), Some req.target)
      | None -> (None, None)
    in
    let handled r =
      match r.q with Q2 q -> H2.Reqd.error_code q <> None | Q1 _ -> false
    in
    let mid_request = exists_active handled t in
    (let refuse status =
       if not mid_request then
         refused t (Refused_request { status; meth; target })
     in
     match error with
     | `Bad_request -> refuse 400
     | `Request_header_fields_too_large -> refuse 431
     | `Internal_server_error | `Exn _ -> ());
    iter_active
      (fun r ->
        match r.q with
        | Q2 q when H2.Reqd.error_code q <> None ->
            end_early r (`Closed "malformed HTTP/2 request")
        | _ -> ())
      t;
    match error with
    | `Exn Aborted ->
        (* h2 requires [start] to be called on Waiting streams before
           [close_stream] will emit RST_STREAM(INTERNAL_ERROR). *)
        let w = start H2.Headers.empty in
        H2.Body.Writer.close w
    | _ -> (
        let respond (headers, body) =
          let w = start (h2_headers headers) in
          if body <> "" then (
            let entry =
              {
                err_done = false;
                err_overdue = false;
                err_armed = false;
                err_stop_deadline = ignore;
              }
            in
            t.error_unsent <- entry :: t.error_unsent;
            (* By pieces: the time starts anew each time that one has gone. *)
            let len = String.length body in
            let rec write off =
              let n = min 16384 (len - off) in
              H2.Body.Writer.write_string w ~off ~len:n body;
              H2.Body.Writer.flush w (fun _ ->
                  entry.err_done <- off + n = len;
                  entry.err_armed <- false;
                  entry.err_overdue <- false;
                  entry.err_stop_deadline ();
                  entry.err_stop_deadline <- ignore);
              if off + n < len then write (off + n)
            in
            write 0);
          H2.Body.Writer.close w
        in
        match error with
        | `Bad_request -> refusal_page t ~status:400 ~meth ~target respond
        | `Request_header_fields_too_large ->
            refusal_page t ~status:431 ~meth ~target respond
        | `Internal_server_error | `Exn _ ->
            let body = "internal server error\n" in
            respond
              ( [ ("content-length", string_of_int (String.length body)) ],
                if meth = Some "HEAD" then "" else body ))
  in
  (* When the server closes the connection, h2 fails the requests in progress,
     as bad ones if the client went over a limit. They have ended already, and
     may be good ones: the client gets no 400. *)
  let error_handler ?request error start =
    if t.failure = None then error_handler ?request error start
  in
  let c =
    H2.Server_connection.create ~config:t.h2_config ~error_handler (fun q ->
        let checked, r = request_of_h2 t q in
        add_active r;
        match checked with
        | _ when too_late t -> ()
        | Ok () -> after_codec t (fun () -> t.on_request r)
        | Error status ->
            let meth = Some r.meth and target = target_of status r in
            refused t (Refused_request { status; meth; target });
            after_codec t (fun () ->
                refusal_page t ~status ~meth ~target (fun (headers, body) ->
                    respond_string r ~status ~headers body)))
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
        | `Write iovecs -> `Write_iovecs iovecs
        | `Yield -> `Yield
        | `Close _ -> `Close);
    report_write_result = H2.Server_connection.report_write_result c;
    yield_writer = H2.Server_connection.yield_writer c;
    goaway =
      (fun ?error ?reason () -> H2.Server_connection.goaway ?error ?reason c);
    client_errors = (fun () -> H2.Server_connection.client_errors c);
    pending_output = (fun () -> H2.Server_connection.pending_output_bytes c);
    shutdown = (fun () -> H2.Server_connection.shutdown c);
  }

let handle_tap_events t events =
  List.iter
    (fun ev ->
      if t.failure = None then
        match ev with
        | H2_tap.Header_block_too_large ->
            refuse t "the client sent too large a head or frame"
        | H2_tap.Rst_stream _ ->
            t.rsts <- true;
            if not (take_token t.rst_bucket ~now:t.now) then
              enhance_your_calm t "too many HTTP/2 stream resets"
        | H2_tap.Ping | H2_tap.Ping_ack | H2_tap.Settings | H2_tap.Control_frame
          ->
            if not (take_token t.ctrl_bucket ~now:t.now) then
              enhance_your_calm t "too many HTTP/2 control frames"
        | H2_tap.Goaway _ | H2_tap.Max_concurrent_streams _
        | H2_tap.End_stream _ ->
            ())
    events

let tap_bytes t ~off ~len =
  match t.tap with
  | None -> ()
  | Some tap when t.failure = None && len > 0 ->
      let events = H2_tap.feed_bigstring ~off tap t.plain ~len in
      handle_tap_events t events
  | Some _ -> ()

let start t protocol =
  if t.codec = None && t.failure = None then (
    t.protocol <- Some protocol;
    (match protocol with
    | `Http1 ->
        t.h1_head <- Some 0;
        t.codec <- Some (h1_codec t)
    | `Http2 ->
        (* The tap sees the bytes from the first: the preface, then the
           frames. Create the codec first so rate-limit violations in the
           initial read can emit GOAWAY(ENHANCE_YOUR_CALM). *)
        let tap = H2_tap.create ~preface:true ~max_block:max_plain () in
        t.tap <- Some tap;
        let c = h2_codec t in
        t.codec <- Some c;
        tap_bytes t ~off:t.poff ~len:t.plen;
        if t.draining && t.failure = None && not t.shut then
          after_codec t (fun () -> c.goaway ~error:H2.Error_code.NoError ()));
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

(* Requests whose stream a RST_STREAM ended, the client's, or h2's after an
   error of the client's, about which h2 says nothing: the client can cause one
   with a WINDOW_UPDATE of 0, for instance. Run before [drain_after_codec] so
   a scheduled read sees the reset instead of a normal EOF.

   The resets that h2 sends cost as those of the client: they too free the
   stream's slot while the handler goes on. *)
let look_at_resets t =
  match (t.protocol, t.codec) with
  | Some `Http2, Some c ->
      let why =
        if t.rsts then "the client reset the request's stream"
        else "the request's stream was reset after an error of the client's"
      in
      t.rsts <- false;
      List.iter
        (fun r -> end_early r (`Closed why))
        (filter_active
           (fun r ->
             match r.q with Q2 q -> H2.Reqd.is_reset q | Q1 _ -> false)
           t);
      let errors = c.client_errors () in
      while t.errors_seen < errors do
        t.errors_seen <- t.errors_seen + 1;
        if not (take_token t.rst_bucket ~now:t.now) then
          enhance_your_calm t "too many HTTP/2 stream errors"
      done
  | _ -> ()

let h1_head_end t from =
  let b = t.plain and o = t.poff and n = t.plen in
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

let consume t n =
  t.poff <- t.poff + n;
  t.plen <- t.plen - n;
  if t.plen = 0 then t.poff <- 0

let codec_read_into t c len =
  let outer = t.in_codec in
  t.in_codec <- true;
  let used =
    try c.read t.plain ~off:t.poff ~len
    with exn ->
      t.in_codec <- outer;
      raise exn
  in
  t.in_codec <- outer;
  consume t used;
  if not outer then (
    look_at_resets t;
    ignore (drain_after_codec t : bool));
  used

(* The head of a request is too large: httpun gets a small one in its place, so
   that it writes the response in its turn, and closes the connection. *)
let refuse_head t =
  let b = t.plain in
  let index c ~from ~until =
    let rec go i =
      if i >= until then until
      else if Bigstringaf.get b (t.poff + i) = c then i
      else go (i + 1)
    in
    go from
  in
  let line = index '\n' ~from:0 ~until:t.plen in
  let meth = index ' ' ~from:0 ~until:line in
  let start = min line (meth + 1) in
  let target = index ' ' ~from:start ~until:line in
  let sub off len = Bigstringaf.substring b ~off:(t.poff + off) ~len in
  let too_long = target - start > t.max_target in
  let whole = target < line in
  let known_meth =
    if meth < line && meth <= 32 then
      let m = sub 0 meth in
      if Navette_kit.Headers.is_name m then Some m else None
    else None
  in
  t.refused_head <-
    Some
      ( (if too_long then 414 else 431),
        known_meth,
        if whole && not too_long then Some (sub start (target - start))
        else None );
  let head = "GET / HTTP/1.1\r\nHost: a\r\nConnection: close\r\n\r\n" in
  let len = String.length head in
  (* [max_headers] is larger than that. *)
  Bigstringaf.blit_from_string head ~src_off:0 b ~dst_off:t.poff ~len;
  t.plen <- len;
  t.linger <- true;
  len

let rec pump t =
  if t.failure <> None then ()
  else
    match t.codec with
    | None -> ()
    | Some c -> (
        if t.plen > 0 then
          match in_codec t c.next_read_operation with
          | `Close ->
              if not (defer_h1_close t) then (
                t.linger <- true;
                t.plen <- 0;
                end_reading t)
          | `Yield -> ()
          | `Read -> (
              if t.h1_head = None && at_h1_head t then t.h1_head <- Some 0;
              match t.h1_head with
              | Some 0
                when (not t.crlf_skipped)
                     && Bigstringaf.get t.plain t.poff = '\r'
                     && (t.plen = 1
                        || Bigstringaf.get t.plain (t.poff + 1) = '\n') ->
                  (* An empty line before a request, as some clients send after
                     a body, is ignored (RFC 9112 §2.2): one, so that a client
                     cannot keep the connection busy with them. *)
                  if t.plen > 1 then (
                    t.crlf_skipped <- true;
                    consume t 2;
                    pump t)
              | Some scanned -> (
                  let head =
                    match h1_head_end t (max 0 (scanned - 3)) with
                    | Some i when i > t.max_headers -> Some (refuse_head t)
                    | None when t.plen > t.max_headers -> Some (refuse_head t)
                    | head -> head
                  in
                  match head with
                  | None -> t.h1_head <- Some t.plen
                  | Some i ->
                      t.h1_head <- None;
                      t.crlf_skipped <- false;
                      let used = codec_read_into t c i in
                      if used > 0 then pump t)
              | None ->
                  let used = codec_read_into t c t.plen in
                  maybe_expect_h1_head t;
                  if used > 0 then pump t))

let () = pump_ref := pump

(* Room for [n] more bytes in clear after those that the codec has not
   taken. *)
let make_room t n =
  if t.plen = 0 && n <= read_size && Bigstringaf.length t.plain > read_size then (
    t.plain <- Bigstringaf.create read_size;
    t.poff <- 0)
  else if t.poff + t.plen + n > Bigstringaf.length t.plain then (
    let size = max (Bigstringaf.length t.plain) (t.plen + n) in
    let b =
      if size > Bigstringaf.length t.plain then Bigstringaf.create (2 * size)
      else t.plain
    in
    Bigstringaf.blit t.plain ~src_off:t.poff b ~dst_off:0 ~len:t.plen;
    t.plain <- b;
    t.poff <- 0)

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
  if t.plen > max_plain then
    refuse t "the client sent too large a head or frame";
  if t.eof && (not t.reading_ended) && t.failure = None then
    match t.codec with
    | Some c ->
        let defer_eof =
          t.pass = None && t.protocol = Some `Http1 && t.plen > 0
          &&
          match in_codec t c.next_read_operation with
          | `Yield -> true
          | `Close -> defer_h1_close t
          | `Read -> false
        in
        if not defer_eof then (
          t.h1_head <- None;
          let outer = t.in_codec in
          t.in_codec <- true;
          (try ignore (c.read_eof t.plain ~off:t.poff ~len:t.plen : int)
           with exn ->
             t.in_codec <- outer;
             raise exn);
          t.in_codec <- outer;
          t.plen <- 0;
          if not outer then (
            look_at_resets t;
            ignore (drain_after_codec t : bool));
          (* httpun does not end the read of a body that the end of the
             input cuts short, and h2 does not close open streams on TCP EOF. *)
          List.iter
            (fun r ->
              match r.reader with
              | R1 b when (not r.body_ended) && not (H.Body.Reader.is_closed b)
                ->
                  end_early r
                    (`Closed
                       "the client closed the connection during the request's \
                        body")
              | R2 b when (not r.body_ended) && not (H2.Body.Reader.is_closed b)
                ->
                  end_early r
                    (`Closed
                       "the client closed the connection during the request's \
                        body")
              | R1 _ | R2 _ | R_pass -> ())
            (filter_active (fun _ -> true) t))
    | None -> if t.tls_out = [] then end_writing t

let read_done t n =
  let had_ended = t.eof in
  if not t.reading_ended then (
    (if n = 0 then t.eof <- true
     else
       match t.tls with
       | No_tls | External_tls ->
           let at = t.poff + t.plen in
           t.plen <- t.plen + n;
           tap_bytes t ~off:at ~len:n
       | Tls_closed -> ()
       | Tls tls -> (
           match
             engine t Tls.Engine.handle_tls tls.st
               (Bigstringaf.substring t.raw ~off:0 ~len:n)
           with
           | Error (failure, `Response alert) ->
               t.tls_out <- t.tls_out @ [ alert ];
               t.tls <- Tls_closed;
               refuse t ("TLS: " ^ Tls.Engine.string_of_failure failure)
           | Ok (st, eof, `Response resp, `Data data) ->
               tls.st <- st;
               Option.iter (fun s -> t.tls_out <- t.tls_out @ [ s ]) resp;
               if resp <> None then wake_writer t;
               if (not tls.shaken) && not (Tls.Engine.handshake_in_progress st)
               then (
                 tls.shaken <- true;
                 (match Tls.Engine.epoch st with
                 | Ok { peer_certificate; _ } -> t.peer_cert <- peer_certificate
                 | Error () -> ());
                 match Tls.Engine.epoch st with
                 | Ok { alpn_protocol = Some "h2"; _ }
                   when List.mem `Http2 t.protocols ->
                     start t `Http2
                 | Ok { alpn_protocol = Some "h2"; _ } ->
                     refuse t
                       "the client negotiated HTTP/2, which this server does \
                        not speak"
                 | _ when List.mem `Http1 t.protocols -> start t `Http1
                 | _ -> refuse t "the client did not negotiate HTTP/2 (ALPN)");
               if t.failure = None then Option.iter (add_plain t) data;
               if eof <> None then t.eof <- true));
    if not t.reading_ended then take_input t);
  if t.eof && not had_ended then
    List.iter call_watchers (filter_active (fun r -> r.watchers <> []) t)

let read_failed t msg = fail t msg

(* A client that sends without reading makes output pile up behind the write
   in progress: frames in answer to its own, or TLS's answers. *)
let output_piles_up t =
  t.write_busy
  && (List.compare_length_with t.tls_out max_tls_queued > 0
     ||
     match t.codec with
     | Some c -> c.pending_output () > max_queued
     | None -> false)

(* HTTP/1.1: whether there may be more than the part of a head, already looked
   at. *)
let http1_waits t =
  t.protocol = Some `Http1 && t.pass = None
  && match t.h1_head with None -> true | Some n -> n = 0

(* HTTP/1.1: httpun waits for a response before it reads on, but the server
   reads, to see the client's end: a response that waits for its stream's next
   piece then stops. What comes is the next request, which stays in the
   buffer, and the server stops there. Not after a request whose connection
   closes with its response, such as a CONNECT, where what follows may not be
   a request. *)
let watches_end t =
  t.protocol = Some `Http1 && t.plen = 0 && at_h1_head t && t.active_count > 0
  && for_all_active (fun r -> not r.must_close) t

let rec next_read t =
  if t.reading_ended then `Close
  else if t.failure <> None then (
    end_reading t;
    `Close)
  else if t.eof then (
    match t.codec with
    | Some c when t.pass = None && t.protocol = Some `Http1 && t.plen > 0 -> (
        match in_codec t c.next_read_operation with
        | `Yield -> `Yield
        | `Read ->
            take_input t;
            if t.eof && t.plen = 0 then (
              end_reading t;
              `Close)
            else `Yield
        | `Close ->
            if defer_h1_close t then `Yield
            else (
              end_reading t;
              `Close))
    | _ ->
        end_reading t;
        `Close)
  else if output_piles_up t then (
    t.read_paused <- true;
    `Yield)
  else
    let read_from_socket () =
      match t.tls with
      | No_tls | External_tls ->
          make_room t read_size;
          `Read (t.plain, t.poff + t.plen, read_size)
      | Tls _ -> `Read (t.raw, 0, Bigstringaf.length t.raw)
      | Tls_closed ->
          end_reading t;
          `Close
    in
    match t.codec with
    | None -> read_from_socket ()
    | Some c -> (
        match in_codec t c.next_read_operation with
        | `Close ->
            if defer_h1_close t then `Yield
            else (
              end_reading t;
              `Close)
        | `Yield when t.watching && watches_end t -> read_from_socket ()
        | `Yield -> `Yield
        | `Read when t.plen > 0 && http1_waits t ->
            (* Bytes that httpun did not take before, as it waited for the
               handler: the request's body, which is read now, or the next
               request, after a body that nobody read. *)
            let left = t.plen in
            pump t;
            if t.plen < left || t.reading_ended || t.failure <> None then
              next_read t
            else read_from_socket ()
        | `Read ->
            (* The client has sent all of the request, and the connection goes
               on. *)
            if at_h1_head t then t.linger <- false;
            read_from_socket ())

(* The codec takes one callback at a time. *)
let on_readable t k =
  t.read_waiter <- Some k;
  if t.reading_ended || t.failure <> None then wake_reader t
  else if t.eof && not (t.pass = None && t.protocol = Some `Http1 && t.plen > 0)
  then wake_reader t
  else if t.read_paused then ()
  else
    match t.codec with
    | None -> wake_reader t
    | Some c when not t.reader_yielded -> (
        match in_codec t c.next_read_operation with
        | `Yield ->
            t.reader_yielded <- true;
            c.yield_reader (fun () ->
                t.reader_yielded <- false;
                if t.eof then take_input t else pump t;
                wake_reader t)
        | `Close when defer_h1_close t -> ()
        | `Read | `Close -> wake_reader t)
    | Some _ -> ()

(* {1 Writing} *)

let encrypt t strings =
  match t.tls with
  | Tls tls -> (
      match engine t Tls.Engine.send_application_data tls.st strings with
      | Some (st, record) ->
          tls.st <- st;
          [ record ]
      | None -> [])
  | No_tls | External_tls -> strings
  | Tls_closed -> []

(* The codec has written all it had: with TLS, the closing message is left. *)
let close_writing t =
  match t.tls with
  | Tls tls when not t.tls_close_sent ->
      let _, alert = engine t Tls.Engine.send_close_notify tls.st in
      t.tls <- Tls_closed;
      t.tls_close_sent <- true;
      t.codec_bytes <- 0;
      t.writer_at_yield <- false;
      `Write [ alert ]
  | Tls _ | No_tls | External_tls | Tls_closed ->
      t.tls <-
        (match t.tls with
        | (No_tls | External_tls) as tls -> tls
        | _ -> Tls_closed);
      end_writing t;
      `Close

let rec next_write_ t =
  if t.writing_ended then `Close
  else if t.tls_out <> [] then (
    let l = t.tls_out in
    t.tls_out <- [];
    t.codec_bytes <- 0;
    t.writer_at_yield <- false;
    `Write l)
  else if t.tls = Tls_closed then (
    end_writing t;
    `Close)
  else
    match t.codec with
    | None ->
        if t.reading_ended then (
          end_writing t;
          `Close)
        else (
          t.writer_at_yield <- true;
          `Yield)
    | Some c -> (
        let op, changed = in_codec_changed t c.next_write_operation in
        match op with
        | `Write_iovecs iovecs -> (
            let n =
              List.fold_left (fun acc { H.IOVec.len; _ } -> acc + len) 0 iovecs
            in
            match t.tls with
            | No_tls | External_tls ->
                t.codec_bytes <- n;
                t.writer_at_yield <- false;
                `Write_iovecs iovecs
            | Tls _ | Tls_closed ->
                let strings =
                  strings_of_iovecs
                    (fun { H.IOVec.buffer; off; len } -> (buffer, off, len))
                    iovecs
                in
                let out = encrypt t strings in
                if n > 0 && out = [] then (
                  fail t "TLS: cannot send";
                  end_writing t;
                  `Close)
                else (
                  t.codec_bytes <- n;
                  t.writer_at_yield <- false;
                  `Write out))
        | `Write strings ->
            let n = List.fold_left (fun n s -> n + String.length s) 0 strings in
            let out = encrypt t strings in
            if n > 0 && out = [] then (
              fail t "TLS: cannot send";
              end_writing t;
              `Close)
            else (
              t.codec_bytes <- n;
              t.writer_at_yield <- false;
              `Write out)
        | `Yield
          when changed || t.writing_ended || t.tls = Tls_closed
               || t.tls_out <> [] ->
            next_write_ t
        | `Yield when t.shut ->
            (* The codec was shut down, and has nothing more to write: waiting
               for it, or asking it again, would never end. *)
            close_writing t
        | `Yield
          when t.pass = None
               && (t.close_when_done || (t.eof && t.plen = 0))
               && (not t.eof_shut) && t.codec_bytes = 0 && t.pages = 0
               && for_all_active (fun r -> r.finished || r.ended <> None) t ->
            (* The client has ended its side, and has every response: the
               connection is over, even if httpun waits for the rest of a
               body that nobody reads. Or [close_when_done] says that it ends
               with the response. *)
            t.eof_shut <- true;
            in_codec t c.shutdown;
            next_write_ t
        | `Yield ->
            t.writer_at_yield <- true;
            `Yield
        | `Close -> close_writing t)

let next_write t =
  let op = next_write_ t in
  t.write_busy <-
    (match op with `Write _ | `Write_iovecs _ -> true | _ -> false);
  op

let resume_reading t =
  t.write_busy <- false;
  if t.read_paused then (
    t.read_paused <- false;
    wake_reader t)

let write_done t =
  (match t.codec with
  | Some c when t.codec_bytes > 0 ->
      let n = t.codec_bytes in
      t.codec_bytes <- 0;
      in_codec t (fun () -> c.report_write_result (`Ok n))
  | _ -> ());
  resume_reading t

(* HTTP/2: to call once the writer is idle, when everything that the client's
   windows let through has gone. What is left of a response waits for the
   client, and no write waits for the socket: [start] starts the time that it
   may take, anew each time some of it has gone, and gives the function that
   stops it. A response whose time has passed is aborted the next time that
   the writer is idle, as its bytes may only wait for their turn. Whether it
   aborted one: the writer then has more to write. *)
let keeps_up t r n =
  match r.pace with
  | None -> true
  | Some pace ->
      let now = t.now () in
      let waited =
        match r.held_since with Some since -> now -. since | None -> 0.
      in
      let gone = r.written - n in
      let bytes = gone - r.gone in
      r.gone <- gone;
      r.held_since <- (if n > 0 then Some now else None);
      (* A client that has taken everything is left alone. *)
      Pace.account pace ~waited ~bytes || n = 0

let check_unsent t ~start =
  let gave_up = ref false in
  let check r =
    let n =
      match r.q with
      | Q2 q when r.ended = None -> H2.Reqd.pending_response_bytes q
      | Q1 _ | Q2 _ -> 0
    in
    let gone = r.written - n in
    let late =
      (n > 0 && gone <= r.last_gone && r.overdue) || not (keeps_up t r n)
    in
    if late then (
      gave_up := true;
      too_slow r `Response)
    else if n > 0 && gone > r.last_gone then (
      r.stop_deadline ();
      r.last_gone <- gone;
      r.overdue <- false;
      r.stop_deadline <-
        start (fun () ->
            r.stop_deadline <- ignore;
            r.overdue <- true;
            wake_writer t));
    (n > 0 && (not late) && r.ended = None)
    ||
    (r.stop_deadline ();
     r.stop_deadline <- ignore;
     r.last_gone <- -1;
     r.overdue <- false;
     r.tracked <- false;
     false)
  in
  if t.unsent <> [] then (
    let l = t.unsent in
    t.unsent <- [];
    let l = List.filter check l in
    t.unsent <- List.rev_append t.unsent l);
  if t.error_unsent <> [] then (
    let check_err e =
      if e.err_done then (
        e.err_stop_deadline ();
        e.err_stop_deadline <- ignore;
        false)
      else if e.err_overdue then (
        e.err_done <- true;
        e.err_stop_deadline ();
        e.err_stop_deadline <- ignore;
        gave_up := true;
        refused t
          (Slow_client { during = `Response; meth = None; target = None });
        if t.failure = None then t.failure <- Some `Timeout;
        shutdown t;
        false)
      else (
        if not e.err_armed then (
          e.err_armed <- true;
          e.err_stop_deadline <-
            start (fun () ->
                e.err_stop_deadline <- ignore;
                e.err_overdue <- true;
                wake_writer t));
        true)
    in
    let l = t.error_unsent in
    t.error_unsent <- [];
    let l = List.filter check_err l in
    t.error_unsent <- List.rev_append t.error_unsent l);
  !gave_up

let has_unsent t = t.unsent <> [] || t.error_unsent <> []

(* Nothing of a request has come, or of what follows the last one, and nothing
   waits to be written. *)
let is_quiet t =
  t.plen = 0 && writer_idle t
  && (not (has_unsent t))
  && (match t.tap with
    | Some tap -> not (H2_tap.in_progress tap)
    | None -> true)
  && not (is_closing t)

let pending_response r =
  match r.q with
  | Q2 q when r.ended = None -> H2.Reqd.pending_response_bytes q
  | Q1 _ | Q2 _ -> 0

(* To call when the writer has written all that the codec gave it. *)
let settle t =
  match t.unsettled with
  | [] -> ()
  | l ->
      t.unsettled <- [];
      let waits r =
        let left = pending_response r in
        let cut =
          match r.q with Q2 q -> H2.Reqd.is_cut_short q | Q1 _ -> false
        in
        (match r.q with
        | Q2 _ when (not cut) && r.ended = None -> r.sent <- r.written - left
        | Q1 _ | Q2 _ -> ());
        if r.on_sent = None then false
        else if cut then (
          tell_sent r ~complete:false;
          false)
        else if r.finished && left = 0 then (
          r.sent <- r.written;
          tell_sent r ~complete:true;
          false)
        else true
      in
      let l = List.filter waits l in
      t.unsettled <- List.rev_append t.unsettled l

(* The connection is over: what is left has not gone. *)
let settle_all t =
  t.settled <- true;
  let l = t.unsettled in
  t.unsettled <- [];
  List.iter (tell_sent ~complete:false) l

(* [k] is called once, when the response has gone, or when it is cut: with its
   status, [status] if none has started, and the bytes of its body that have
   gone. To call before the response. *)
let on_sent r ~status k =
  r.status <- status;
  r.on_sent <- Some k;
  if r.ended <> None || r.conn.settled then tell_sent r ~complete:false
  else r.conn.unsettled <- r :: r.conn.unsettled

let write_failed t why =
  if why = `Timeout && t.failure = None && not (is_closed t || t.shut) then
    if t.codec = None then slow t `Handshake
    else slow t ?request:t.h1_latest `Response;
  if t.failure = None && not (is_closed t) then t.failure <- Some why;
  end_requests t;
  (match t.codec with
  | Some c -> in_codec t (fun () -> c.report_write_result `Closed)
  | None -> ());
  t.codec_bytes <- 0;
  resume_reading t;
  shutdown t;
  end_writing t

let on_writable t k =
  t.write_waiter <- Some k;
  if
    (not t.writer_at_yield) || t.writing_ended || t.shut || t.tls = Tls_closed
    || t.tls_out <> []
    || (t.reading_ended && t.codec = None)
  then wake_writer t
  else
    match t.codec with
    | Some c when not t.writer_yielded ->
        t.writer_yielded <- true;
        c.yield_writer (fun () ->
            t.writer_yielded <- false;
            wake_writer t)
    | _ -> ()

let create ?tls ?external_tls ?(protocols = [ `Http1; `Http2 ])
    ?(max_concurrent = 100) ?(max_resets = 1000) ?(window = 1024 * 1024)
    ?(connection_window = 4 * 1024 * 1024) ?(now = fun () -> 0.)
    ?(tls_tracing = false) ?(on_refused = ignore) ?refusal_page
    ?(new_pace = fun () -> None) ?(max_target = default_max_target)
    ?(max_headers = default_max_headers) ~on_request () =
  if tls <> None && external_tls <> None then
    invalid_arg "Httpd.Connection.create: both tls and external_tls";
  if protocols = [] then invalid_arg "Httpd.Connection.create: no protocol";
  (match external_tls with
  | Some p when not (List.mem p protocols) ->
      invalid_arg "Httpd.Connection.create: external_tls protocol not allowed"
  | _ -> ());
  let max_i32 =
    if Sys.int_size > 32 then Int32.to_int Int32.max_int else max_int
  in
  if max_concurrent < 0 || max_concurrent > max_i32 then
    invalid_arg "Httpd.Connection.create: invalid max_concurrent_streams";
  if window < 65535 || window > max_i32 then
    invalid_arg "Httpd.Connection.create: stream_window must be >= 65535";
  if connection_window < 65535 || connection_window > max_i32 then
    invalid_arg "Httpd.Connection.create: connection_window must be >= 65535";
  if tls <> None && not tls_tracing then silence_tls ();
  let t =
    {
      tls_tracing;
      tls =
        (match (tls, external_tls) with
        | Some c, None -> Tls { st = Tls.Engine.server c; shaken = false }
        | None, Some _ -> External_tls
        | None, None -> No_tls
        | Some _, Some _ -> assert false);
      peer_cert = None;
      protocols =
        (match external_tls with Some p -> [ p ] | None -> protocols);
      h2_config =
        {
          H2.Config.default with
          max_concurrent_streams = Int32.of_int max_concurrent;
          initial_window_size = Int32.of_int window;
          (* What the client may send of all the bodies together: the bound
             on what a connection makes the server hold. h2 opens it as the
             handlers read. *)
          initial_connection_window_size = Some (Int32.of_int connection_window);
          enable_server_push = false;
          max_header_list_size = Some max_headers;
        };
      stream_window = window;
      connection_window;
      now;
      rst_bucket =
        (let burst = float max_resets in
         make_bucket ~now ~burst ~rate:(burst /. 5.));
      ctrl_bucket = make_bucket ~now ~burst:100. ~rate:20.;
      on_request;
      on_refused;
      refusal_page;
      pages = 0;
      new_pace;
      protocol = None;
      codec = None;
      pass = None;
      tap = None;
      rsts = false;
      errors_seen = 0;
      max_target;
      max_headers;
      refused_head = None;
      h1_latest = None;
      watching = false;
      unsettled = [];
      settled = false;
      unsent = [];
      error_unsent = [];
      active_head = None;
      active_tail = None;
      active_count = 0;
      plain = Bigstringaf.create read_size;
      poff = 0;
      plen = 0;
      raw =
        (if tls = None then Bigstringaf.empty else Bigstringaf.create read_size);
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
      reader_yielded = false;
      writer_yielded = false;
      writer_at_yield = true;
      write_busy = false;
      read_paused = false;
      eof_shut = false;
      close_when_done = false;
      linger = false;
      draining = false;
      shut = false;
      tls_close_sent = false;
      h1_head = None;
      crlf_skipped = false;
      h1_wbuf = None;
      h1_wbuf_busy = false;
      h1_body = None;
    }
  in
  Option.iter (start t) external_tls;
  t
