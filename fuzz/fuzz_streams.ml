(* The file being replayed, if any. *)
let current = Fuzz_main.current

(* AFL counts a crash when the process dies of a signal. *)
let abort () =
  if !current <> "" then prerr_endline ("in " ^ !current);
  flush stderr;
  Unix.kill (Unix.getpid ()) Sys.sigabrt;
  exit 3

(* Httpc.Client over HTTP/2, with many streams at once, against a server
   that the input scripts frame by frame. The input's first byte sets the
   scene; then each 3 bytes are a step: an operation, a target and an
   argument, any value meaning something. Server steps send well-formed
   frames (HEADERS, CONTINUATION, DATA, trailers, RST_STREAM, GOAWAY,
   SETTINGS, WINDOW_UPDATE, PING) or one of a list of malformed ones, on
   the streams that the client opened, or cut the next frame in two.
   Client steps start up to 8 requests (GET, HEAD, DELETE, a POST with a
   string, uploads with and without a length, through [send] or
   [with_response]), read, abort or cancel them, feed their uploads, and
   let time pass. Then every upload ends, every body is read, and what is
   still pending after 40 seconds is cancelled.

   Whatever the steps:
   - no exception escapes, the run does not hang, every request ends, and
     once idle no connection or timer is left;
   - the client respects the server's flow control and its
     MAX_CONCURRENT_STREAMS, opens streams in order, and sends HPACK that
     decodes and the bytes of its uploads in order;
   - a response is the one the server sent to that request (its [x-r]
     header), with a status that the server sent it;
   - a body that ends is exactly what the server sent on one of the
     request's streams, which the server ended properly, with its
     trailers; a body cut short is a prefix of it;
   - [sent = false] only if the server refused every stream of the
     request (REFUSED_STREAM or GOAWAY, before answering);
   - a request goes on at most two streams, an upload on one, and a POST
     is never processed twice: on one stream at most that was not
     refused. *)

open Httpc_test_support
module C = Httpc.Client
module Client = C.Make (Vrun)

let ( let* ) = Vrun.bind

(* What [with_response]'s function returned, whatever it is. *)
let ok p =
  let* v = p in
  Vrun.return (Ok v)

(* With SHOW set, what happens; with FRAMES too, each frame the client
   sends. *)
let show = Sys.getenv_opt "SHOW" <> None
let say fmt = Printf.ksprintf (fun m -> if show then prerr_endline m) fmt

let failure fmt =
  Printf.ksprintf
    (fun m ->
      prerr_endline m;
      abort ())
    fmt

let u32 n =
  let b = Bytes.create 4 in
  Bytes.set_int32_be b 0 (Int32.of_int n);
  Bytes.to_string b

let u16 n =
  let b = Bytes.create 2 in
  Bytes.set_uint16_be b 0 n;
  Bytes.to_string b

let frame = Server.frame

(* The bytes of request [i]'s upload, and of the server's body on a
   stream of request [i], by position: a body out of order, or another's,
   shows. *)
let upload_byte i j = Char.chr (32 + (((i * 13) + j) mod 90))
let data_byte i j = Char.chr (32 + (((i * 7) + (j * 3)) mod 90))

(* What the caller may get as a header (RFC 9110 §5), or HTTP/2's
   [:status]. *)
let well_formed (n, v) =
  let tchar c =
    (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || String.contains "!#$%&'*+-.^_`|~" c
  in
  (n = ":status" || (n <> "" && String.for_all tchar n))
  && String.for_all
       (fun c -> c = '\t' || (Char.code c >= 0x20 && Char.code c <> 0x7f))
       v

(* {1 The server's side} *)

type conn = {
  cid : int;
  mutable server : Server.t option;
  mutable input : string;
  mutable skip : int;  (** of the client's preface *)
  mutable greeted : bool;
  dec : Hpack.Decoder.t;
  enc : Hpack.Encoder.t;
  mutable block : (int * int * Buffer.t) option;
      (** a header block in CONTINUATION frames: stream, flags *)
  mutable streams : st list;  (** the last first *)
  mutable last_id : int;
  (* The client's view of our SETTINGS: those it acknowledged, and those
     it may have seen. *)
  mutable acked_max : int option;
  mutable acked_window : int;
  pending : (int option * int option) Queue.t;
  mutable conn_updates : int;
  mutable conn_received : int;
  mutable pong : bool;
  mutable goaway_last : int;  (** the last stream that a GOAWAY accepts *)
  mutable closed : bool;
}

and st = {
  conn : conn;
  id : int;
  req : int;
  head : bool;
  mutable status : int option;  (** the final status sent *)
  data : Buffer.t;  (** the body sent, after the final status *)
  mutable offset : int;  (** DATA bytes sent, valid or not *)
  mutable broken : bool;  (** a response that may not end well *)
  mutable s_ended : bool;  (** END_STREAM sent *)
  mutable c_ended : bool;  (** END_STREAM received *)
  mutable reset : bool;
  mutable client_reset : bool;  (** RST_STREAM from the client *)
  mutable read_whole : bool;  (** the caller read the body to its end *)
  mutable refused : bool;
  mutable trailers : (string * string) list option;
  mutable cl : int option;
  mutable updates : int;
  mutable received : int;  (** DATA bytes, for flow control *)
  mutable offset_up : int;  (** upload bytes *)
}

let conns : conn list ref = ref []
let streams : st list ref = ref [] (* all, the last first *)
let cut : int option ref = ref None
let initial_max : int option ref = ref None
let initial_window : int option ref = ref None
let closed_st s = s.reset || (s.c_ended && s.s_ended)
let open_st s = (not s.s_ended) && not s.reset

let eff_window c =
  Queue.fold
    (fun acc (_, w) -> match w with Some w -> max acc w | None -> acc)
    c.acked_window c.pending

let eff_max c =
  Queue.fold
    (fun acc (m, _) ->
      match (acc, m) with
      | None, _ -> None
      | Some a, Some m -> Some (max a m)
      | Some _, None -> acc)
    c.acked_max c.pending

let send_now c s =
  if not c.closed then Option.iter (fun srv -> Server.send srv s) c.server

let pause d = Vrun.wait (fun k -> Vrun.timer () d (fun () -> k ()))

(* Sends, in two pieces if a step said so. *)
let send c s =
  match !cut with
  | Some n when String.length s > 1 ->
      cut := None;
      let k = 1 + (n mod (String.length s - 1)) in
      send_now c (String.sub s 0 k);
      let* () = pause 0.001 in
      send_now c (String.sub s k (String.length s - k));
      Vrun.return ()
  | _ ->
      send_now c s;
      Vrun.return ()

let settings_frame params =
  frame ~typ:4 ~flags:0 ~stream:0
    (String.concat "" (List.map (fun (id, v) -> u16 id ^ u32 v) params))

let send_settings c ~max ~window =
  Queue.push (max, window) c.pending;
  settings_frame
    ((match max with Some m -> [ (3, m) ] | None -> [])
    @ match window with Some w -> [ (4, w) ] | None -> [])

let encode c headers =
  let f = Faraday.create 256 in
  Hpack.Encoder.start_block c.enc f;
  List.iter
    (fun (name, value) ->
      Hpack.Encoder.encode_header c.enc f
        { Hpack.name; value; sensitive = false })
    headers;
  Faraday.serialize_to_string f

let path_request path =
  match Scanf.sscanf path "/r%d%!" (fun i -> i) with
  | i -> i
  | exception (Scanf.Scan_failure _ | Failure _ | End_of_file) ->
      failure "the client sent the path %S" path

(* A header block from the client: a new stream. *)
let client_headers c stream flags block =
  let hs =
    match
      Angstrom.parse_string ~consume:All
        (Hpack.Decoder.decode_headers c.dec)
        block
    with
    | Ok (Ok hs) -> List.map (fun { Hpack.name; value; _ } -> (name, value)) hs
    | _ -> failure "the client's header block does not decode"
  in
  if List.exists (fun s -> s.id = stream) c.streams then ()
  else (
    if stream land 1 = 0 || stream <= c.last_id then
      failure "the client opened stream %d after %d" stream c.last_id;
    c.last_id <- stream;
    let opened =
      List.length (List.filter (fun s -> not (closed_st s)) c.streams)
    in
    (match eff_max c with
    | Some m when opened >= m ->
        failure "the client opened stream %d with %d open, at most %d" stream
          opened m
    | _ -> ());
    let path =
      match List.assoc_opt ":path" hs with
      | Some p -> p
      | None -> failure "the client sent no :path"
    in
    let req = path_request path in
    let s =
      {
        conn = c;
        id = stream;
        req;
        head = List.assoc_opt ":method" hs = Some "HEAD";
        status = None;
        data = Buffer.create 16;
        offset = 0;
        broken = false;
        s_ended = false;
        c_ended = flags land 1 <> 0;
        reset = false;
        client_reset = false;
        read_whole = false;
        (* Opened before the client had the whole of a GOAWAY. *)
        refused = stream > c.goaway_last;
        trailers = None;
        cl = None;
        updates = 0;
        received = 0;
        offset_up = 0;
      }
    in
    say "server: conn %d stream %d is r%d" c.cid stream req;
    c.streams <- s :: c.streams;
    streams := s :: !streams)

let client_frame c typ flags stream payload =
  let len = String.length payload in
  if Sys.getenv_opt "FRAMES" <> None then
    say "client: conn %d frame %d flags %d stream %d, %d bytes" c.cid typ flags
      stream len;
  match typ with
  | 0 -> (
      c.conn_received <- c.conn_received + len;
      (* An empty frame is not held back by the windows: a smaller
         SETTINGS_INITIAL_WINDOW_SIZE may leave a stream's below zero. *)
      if len > 0 && c.conn_received > 65535 + c.conn_updates then
        failure "the client sent %d bytes, the connection's window is %d"
          c.conn_received (65535 + c.conn_updates);
      match List.find_opt (fun s -> s.id = stream) c.streams with
      | Some s when not s.reset ->
          s.received <- s.received + len;
          if len > 0 && s.received > eff_window c + s.updates then
            failure "the client sent %d bytes on stream %d, its window is %d"
              s.received stream
              (eff_window c + s.updates);
          let data =
            if flags land 8 <> 0 && len > 0 then
              let pad = Char.code payload.[0] in
              String.sub payload 1 (max 0 (len - 1 - pad))
            else payload
          in
          String.iteri
            (fun j ch ->
              if ch <> upload_byte s.req (s.offset_up + j) then
                failure "upload of r%d: a wrong byte at %d" s.req
                  (s.offset_up + j))
            data;
          s.offset_up <- s.offset_up + String.length data;
          if flags land 1 <> 0 then s.c_ended <- true
      | _ -> ())
  | 1 ->
      let pos = if flags land 8 <> 0 then 1 else 0 in
      let pad = if flags land 8 <> 0 then Char.code payload.[0] else 0 in
      let pos = if flags land 0x20 <> 0 then pos + 5 else pos in
      let fragment = String.sub payload pos (len - pos - pad) in
      if flags land 4 <> 0 then client_headers c stream flags fragment
      else
        let b = Buffer.create 64 in
        Buffer.add_string b fragment;
        c.block <- Some (stream, flags, b)
  | 9 -> (
      match c.block with
      | Some (s, f, b) ->
          Buffer.add_string b payload;
          if flags land 4 <> 0 then (
            c.block <- None;
            client_headers c s f (Buffer.contents b))
      | None -> failure "the client sent CONTINUATION alone")
  | 3 ->
      List.iter
        (fun s ->
          if s.id = stream then (
            s.reset <- true;
            s.client_reset <- true))
        c.streams
  | 4 ->
      if flags land 1 <> 0 then
        match Queue.take_opt c.pending with
        | Some (m, w) ->
            (match m with Some _ -> c.acked_max <- m | None -> ());
            Option.iter (fun w -> c.acked_window <- w) w
        | None -> failure "the client acknowledged SETTINGS not sent"
      else send_now c (frame ~typ:4 ~flags:1 ~stream:0 "")
  | 6 ->
      if flags land 1 = 0 && c.pong then
        send_now c (frame ~typ:6 ~flags:1 ~stream:0 payload)
  | _ -> ()

let rec client_frames c =
  let n = String.length c.input in
  if n >= 9 then
    let len =
      (Char.code c.input.[0] lsl 16)
      lor (Char.code c.input.[1] lsl 8)
      lor Char.code c.input.[2]
    in
    if n >= 9 + len then (
      let typ = Char.code c.input.[3] and flags = Char.code c.input.[4] in
      let stream =
        Int32.to_int (String.get_int32_be c.input 5) land 0x7FFFFFFF
      in
      let payload = String.sub c.input 9 len in
      c.input <- String.sub c.input (9 + len) (n - 9 - len);
      client_frame c typ flags stream payload;
      client_frames c)

let serve () =
  Vrun.hosts :=
    fun _ ->
      Vrun.Serve
        (fun () ->
          let c =
            {
              cid = List.length !conns + 1;
              server = None;
              input = "";
              skip = 24;
              greeted = false;
              dec = Hpack.Decoder.create 4096;
              enc = Hpack.Encoder.create 4096;
              block = None;
              streams = [];
              last_id = 0;
              acked_max = None;
              acked_window = 65535;
              pending = Queue.create ();
              conn_updates = 0;
              conn_received = 0;
              pong = true;
              goaway_last = max_int;
              closed = false;
            }
          in
          conns := c :: !conns;
          let srv =
            Server.raw ~h2:true (fun s ->
                let k = min c.skip (String.length s) in
                c.skip <- c.skip - k;
                let s = String.sub s k (String.length s - k) in
                if not c.greeted then (
                  c.greeted <- true;
                  send_now c
                    (send_settings c ~max:!initial_max ~window:!initial_window));
                c.input <- c.input ^ s;
                client_frames c)
          in
          c.server <- Some srv;
          srv)

(* The end of a response sent on [s]. *)
let end_server s =
  (match s.cl with
  | Some n
    when (not s.head) && s.status <> Some 204 && n <> Buffer.length s.data ->
      (* A 204 has no body, whatever its content-length says. *)
      s.broken <- true
  | _ -> ());
  s.s_ended <- true

let statuses = [| 200; 204; 404; 500; 100; 103; 200; 302 |]

(* HEADERS, in CONTINUATION frames too, padded, with a priority. *)
let headers_frames ~stream ~end_stream ~split ~padded ~prio block =
  let es = if end_stream then 1 else 0 in
  let pre =
    (if padded then "\003" else "")
    ^ if prio then "\000\000\000\000\015" else ""
  in
  let post = if padded then "\000\000\000" else "" in
  let flags = es lor (if padded then 8 else 0) lor if prio then 0x20 else 0 in
  if split && String.length block > 1 then
    let k = String.length block / 2 in
    frame ~typ:1 ~flags ~stream (pre ^ String.sub block 0 k ^ post)
    ^ frame ~typ:9 ~flags:4 ~stream
        (String.sub block k (String.length block - k))
  else frame ~typ:1 ~flags:(flags lor 4) ~stream (pre ^ block ^ post)

let op_headers s ~target ~arg =
  let status = statuses.(arg land 7) in
  let end_stream = arg land 8 <> 0 in
  let cl = if arg land 16 <> 0 then Some ((target lsr 4) * 4) else None in
  let hs =
    [ (":status", string_of_int status); ("x-r", string_of_int s.req) ]
    @
    match cl with
    | Some n -> [ ("content-length", string_of_int n) ]
    | None -> []
  in
  let block = encode s.conn hs in
  if open_st s then (
    (match s.status with
    | None ->
        if status < 200 then (if end_stream then s.broken <- true)
        else (
          s.status <- Some status;
          s.cl <- cl)
    | Some _ -> s.broken <- true);
    if end_stream then end_server s);
  send s.conn
    (headers_frames ~stream:s.id ~end_stream
       ~split:(arg land 32 <> 0)
       ~padded:(arg land 64 <> 0)
       ~prio:(arg land 128 <> 0)
       block)

let op_data s ~arg =
  let n = arg land 63 in
  let end_stream = arg land 64 <> 0 in
  let padded = arg land 128 <> 0 in
  let d = String.init n (fun j -> data_byte s.req (s.offset + j)) in
  s.offset <- s.offset + n;
  if open_st s then (
    if s.status = None then s.broken <- true else Buffer.add_string s.data d;
    if end_stream then end_server s);
  let payload = if padded then "\002" ^ d ^ "\000\000" else d in
  send s.conn
    (frame ~typ:0
       ~flags:((if end_stream then 1 else 0) lor if padded then 8 else 0)
       ~stream:s.id payload)

let op_trailers s ~arg =
  let fields =
    [
      ("grpc-status", string_of_int ((arg lsr 3) land 7));
      ("x-t", string_of_int s.req);
      ("x-r", string_of_int s.req);
    ]
  in
  let valid = arg land 1 = 0 in
  let fields =
    if valid then fields
    else if arg land 2 = 0 then (":status", "200") :: fields
    else ("X-Upper", "1") :: fields
  in
  let block = encode s.conn fields in
  if open_st s then (
    (match s.status with
    | None ->
        (* With [:status], a response without a body, as gRPC sends for
           an error: its fields are headers, not trailers. *)
        if (not valid) && arg land 2 = 0 then s.status <- Some 200
        else s.broken <- true
    | Some _ -> if valid then s.trailers <- Some fields else s.broken <- true);
    end_server s);
  send s.conn
    (headers_frames ~stream:s.id ~end_stream:true
       ~split:(arg land 4 <> 0)
       ~padded:false ~prio:false block)

let rst_codes = [| 0; 1; 7; 8; 2; 3 |]

let op_rst s ~arg =
  let code = rst_codes.(arg mod Array.length rst_codes) in
  if open_st s then (
    if code = 7 && s.status = None && s.offset = 0 then s.refused <- true;
    s.reset <- true)
  else if not s.reset then s.reset <- true;
  send s.conn (Server.rst_stream ~stream:s.id ~code)

let op_goaway c ~target ~arg =
  let ids = List.map (fun s -> s.id) c.streams in
  let last =
    match arg land 3 with
    | 0 -> 0
    | 1 -> List.fold_left max 0 ids
    | 2 -> (
        match ids with [] -> 0 | _ -> List.nth ids (target mod List.length ids))
    | _ -> 0x7FFFFFFF
  in
  List.iter
    (fun s ->
      if s.id > last && open_st s && s.status = None && s.offset = 0 then
        s.refused <- true)
    c.streams;
  c.goaway_last <- min c.goaway_last last;
  send c (Server.goaway ~last ~code:(if arg land 4 <> 0 then 1 else 0))

let windows = [| 0; 1; 100; 65535; 1_000_000 |]

let op_settings c ~arg =
  if arg land 1 = 0 then
    send c (send_settings c ~max:(Some ((arg lsr 1) land 7)) ~window:None)
  else
    send c
      (send_settings c ~max:None
         ~window:(Some windows.((arg lsr 1) mod Array.length windows)))

let op_window ~stream_target ~conn ~arg =
  if arg land 1 = 0 then (
    match stream_target with
    | None -> Vrun.return ()
    | Some s ->
        let inc = (arg lsr 1) * 512 in
        if inc > 0 then s.updates <- s.updates + inc;
        send s.conn (frame ~typ:8 ~flags:0 ~stream:s.id (u32 inc)))
  else
    let inc = (arg lsr 1) * 4096 in
    if inc > 0 then conn.conn_updates <- conn.conn_updates + inc;
    send conn (frame ~typ:8 ~flags:0 ~stream:0 (u32 inc))

(* Frames that a server should not send, or that the client must ignore. *)
let op_malformed c ~stream ~arg =
  let f =
    match arg mod 16 with
    | 0 -> frame ~typ:0 ~flags:0 ~stream:0 "x"
    | 1 -> frame ~typ:1 ~flags:4 ~stream:2 (encode c [ (":status", "200") ])
    | 2 -> frame ~typ:0 ~flags:0 ~stream (String.make 16385 'x')
    | 3 ->
        c.conn_updates <- c.conn_updates + 0x7FFFFFFF;
        frame ~typ:8 ~flags:0 ~stream:0 (u32 0x7FFFFFFF)
    | 4 -> frame ~typ:4 ~flags:0 ~stream:0 "\000\003\000\000\000"
    | 5 -> frame ~typ:6 ~flags:0 ~stream:0 "1234567"
    | 6 -> Server.rst_stream ~stream:(c.last_id + 100) ~code:8
    | 7 -> frame ~typ:9 ~flags:4 ~stream "\x88"
    | 8 -> frame ~typ:5 ~flags:4 ~stream (u32 2 ^ "\x82\x87\x84")
    | 9 -> frame ~typ:0xbe ~flags:0xff ~stream "unknown"
    | 10 -> frame ~typ:2 ~flags:0 ~stream "\000\000\000\000\015"
    | 11 -> settings_frame [ (4, 0x80000000) ]
    | 12 -> frame ~typ:7 ~flags:0 ~stream:0 "\000\000"
    | 13 -> frame ~typ:0 ~flags:8 ~stream "\200ab"
    | 14 -> frame ~typ:1 ~flags:4 ~stream "\xff\xff\xff\xff"
    | _ -> settings_frame [ (2, 1) ]
  in
  send c f

(* {1 The client's side} *)

type kind =
  | Get
  | Head
  | Delete
  | Post_string of int
  | Post_stream of int
  | Put_stream

type mode = Send | Read_all | Read_one | Read_none | Iter_all | Iter_raise

exception Stop_iter

type req = {
  i : int;
  kind : kind;
  mode : mode;
  got : Buffer.t;
  mutable status : int option;
  mutable body : Client.Body.t option;
  mutable body_done : bool;
  mutable reading : bool;
  mutable cancels : (int * (unit -> unit)) list;
  chunks : string option Queue.t;
  mutable waiter : (string option -> unit) option;
  mutable given : int;
  mutable upload_ended : bool;
}

let reqs : req list ref = ref [] (* the last first *)
let live = ref 0
let fiber_id = ref 0
let sightings r = List.filter (fun (s : st) -> s.req = r.i) !streams

let check_prefix r =
  let b = Buffer.contents r.got in
  let n = String.length b in
  if
    not
      (List.exists
         (fun s -> Buffer.length s.data >= n && Buffer.sub s.data 0 n = b)
         (sightings r))
  then failure "r%d got %S, which the server did not send it" r.i b

let sort = List.sort compare

let on_end r body =
  r.body_done <- true;
  let b = Buffer.contents r.got in
  let t = sort (Client.Body.trailers body) in
  say "r%d: end, %d bytes, %d trailers" r.i (String.length b) (List.length t);
  let matching =
    List.filter
      (fun (s : st) ->
        s.s_ended && (not s.broken) && s.status = r.status
        && Buffer.contents s.data = b
        && sort (Option.value s.trailers ~default:[]) = t)
      (sightings r)
  in
  List.iter (fun (s : st) -> s.read_whole <- true) matching;
  if matching = [] then (
    List.iter
      (fun (s : st) ->
        say
          "  conn %d stream %d: ended %b broken %b reset %b status %s, %d bytes"
          s.conn.cid s.id s.s_ended s.broken s.reset
          (match s.status with Some n -> string_of_int n | None -> "none")
          (Buffer.length s.data);
        let show l =
          String.concat ", " (List.map (fun (n, v) -> n ^ "=" ^ v) l)
        in
        say "  trailers sent: %s; got: %s"
          (show (Option.value s.trailers ~default:[]))
          (show t))
      (sightings r);
    failure "r%d ended with %d bytes and %d trailers, as no stream ended" r.i
      (String.length b) (List.length t))

let on_response r (resp : Client.response) =
  List.iter
    (fun h ->
      if not (well_formed h) then
        failure "r%d: a header delivered: %S: %S" r.i (fst h) (snd h))
    resp.headers;
  (match List.assoc_opt "x-r" resp.headers with
  | Some v when v = string_of_int r.i -> ()
  | v ->
      failure "r%d got the response of %s" r.i
        (Option.value v ~default:"no request"));
  if
    not
      (List.exists (fun (s : st) -> s.status = Some resp.status) (sightings r))
  then failure "r%d got the status %d, not sent" r.i resp.status;
  r.status <- Some resp.status;
  say "r%d: %d" r.i resp.status

let on_error r (e : C.error) =
  say "r%d: %s" r.i (C.error_to_string e);
  if (not e.sent) && List.exists (fun s -> not s.refused) (sightings r) then
    failure "r%d: not sent, but the server saw it: %s" r.i (C.error_to_string e)

let body_error r (e : C.error) =
  r.body_done <- true;
  say "r%d: body: %s" r.i (C.error_to_string e)

(* A task of [r]'s, which a cancellation stops. *)
let fiber r f =
  incr live;
  incr fiber_id;
  let id = !fiber_id in
  Vrun.spawn () (fun () ->
      let p = f () in
      r.cancels <- (id, fun () -> Vrun.cancel p) :: r.cancels;
      let* () =
        Vrun.catch
          (fun () -> p)
          (function
            | Vrun.Cancelled ->
                say "r%d: cancelled" r.i;
                Vrun.return ()
            | e -> failure "r%d: %s escaped" r.i (Printexc.to_string e))
      in
      r.cancels <- List.filter (fun (i, _) -> i <> id) r.cancels;
      decr live;
      Vrun.return ())

let read_next r body =
  let* c = Client.Body.next body in
  (match c with
  | Ok (Some s) ->
      Buffer.add_string r.got s;
      check_prefix r
  | Ok None -> on_end r body
  | Error e -> body_error r e);
  Vrun.return ()

let rec read_rest r body =
  let* () = read_next r body in
  if r.body_done then Vrun.return () else read_rest r body

let read_string ?max r body =
  let* c = Client.Body.to_string ?max body in
  (match c with
  | Ok s ->
      Buffer.add_string r.got s;
      check_prefix r;
      on_end r body
  | Error e -> body_error r e);
  Vrun.return ()

let read_iter r body =
  let* c =
    Client.Body.iter_slices body (fun { buf; off; len } ->
        Buffer.add_string r.got (Bigstringaf.substring buf ~off ~len);
        check_prefix r)
  in
  (match c with Ok () -> on_end r body | Error e -> body_error r e);
  Vrun.return ()

let read_iter_raise r body =
  let* () =
    Vrun.catch
      (fun () ->
        let* c =
          Client.Body.iter_slices body (fun { buf; off; len } ->
              Buffer.add_string r.got (Bigstringaf.substring buf ~off ~len);
              check_prefix r;
              if len > 0 then raise Stop_iter)
        in
        (match c with Ok () -> on_end r body | Error e -> body_error r e);
        Vrun.return ())
      (function
        | Stop_iter ->
            r.body_done <- true;
            say "r%d: iter raised" r.i;
            Vrun.return ()
        | e -> Vrun.fail e)
  in
  Vrun.return ()

let give r chunk =
  match r.waiter with
  | Some k ->
      r.waiter <- None;
      k chunk
  | None -> Queue.push chunk r.chunks

let next r () =
  match Queue.take_opt r.chunks with
  | Some c -> Vrun.return c
  | None ->
      Vrun.wait (fun k ->
          r.waiter <- Some k;
          fun () -> r.waiter <- None)

let start client ~https r =
  let meth, body =
    match r.kind with
    | Get -> (`GET, Client.Empty)
    | Head -> (`HEAD, Client.Empty)
    | Delete -> (`DELETE, Client.Empty)
    | Post_string n -> (`POST, Client.String (String.init n (upload_byte r.i)))
    | Post_stream n ->
        ( `POST,
          Client.Stream
            { length = Some (Int64.of_int n); next = next r; release = ignore }
        )
    | Put_stream ->
        (`PUT, Client.Stream { length = None; next = next r; release = ignore })
  in
  let url =
    Printf.sprintf "%s://example.test/r%d"
      (if https then "https" else "http")
      r.i
  in
  let headers = [ ("te", "trailers") ] in
  fiber r (fun () ->
      match r.mode with
      | Send -> (
          let* res = Client.send client ~headers ~body meth url in
          match res with
          | Ok resp ->
              on_response r resp;
              r.body <- Some resp.body;
              Vrun.return ()
          | Error e ->
              r.body_done <- true;
              on_error r e;
              Vrun.return ())
      | Read_all | Read_one | Read_none | Iter_all | Iter_raise -> (
          let* res =
            Client.with_response client ~headers ~body meth url (fun resp ->
                ok
                  (on_response r resp;
                   match r.mode with
                   | Read_all -> read_rest r resp.body
                   | Read_one -> read_next r resp.body
                   | Iter_all -> read_iter r resp.body
                   | Iter_raise -> read_iter_raise r resp.body
                   | _ -> Vrun.return ()))
          in
          r.body_done <- true;
          match res with
          | Ok () -> Vrun.return ()
          | Error e ->
              on_error r e;
              Vrun.return ()))

let read_op ?(iter = false) ?max r ~all =
  match r.body with
  | Some body when (not r.body_done) && not r.reading ->
      r.reading <- true;
      fiber r (fun () ->
          let* () =
            if iter then read_iter r body
            else if all then read_string ?max r body
            else read_next r body
          in
          r.reading <- false;
          Vrun.return ())
  | _ -> ()

let upload_op r ~arg =
  match r.kind with
  | (Post_stream _ | Put_stream) when not r.upload_ended ->
      let n = 1 + (arg land 63) in
      give r (Some (String.init n (fun j -> upload_byte r.i (r.given + j))));
      r.given <- r.given + n
  | _ -> ()

let end_upload r =
  match r.kind with
  | (Post_stream _ | Put_stream) when not r.upload_ended ->
      r.upload_ended <- true;
      give r None
  | _ -> ()

let cancel r =
  say "cancel r%d: %d tasks" r.i (List.length r.cancels);
  List.iter (fun (_, f) -> f ()) r.cancels

(* {1 The script} *)

let nth_mod l k =
  match l with [] -> None | _ -> Some (List.nth l (k mod List.length l))

let check input =
  if input <> "" then begin
    let flags = Char.code input.[0] in
    let https = flags land 1 = 0 in
    let short = flags land 2 <> 0 in
    initial_max := [| None; Some 1; Some 2; Some 100 |].((flags lsr 2) land 3);
    initial_window :=
      [| None; Some 0; Some 10; Some 1000 |].((flags lsr 4) land 3);
    conns := [];
    streams := [];
    reqs := [];
    live := 0;
    cut := None;
    Vrun.reset ();
    serve ();
    let config =
      let c =
        {
          C.default_config with
          proxy = No_proxy;
          cleartext = Cleartext_anywhere;
          protocols = (if https then [ `Http2 ] else [ `Http2_cleartext ]);
          max_connections = (if flags land 64 <> 0 then 2 else 1);
          http2_busy_ping = (if flags land 128 <> 0 then 10. else infinity);
        }
      in
      if short then
        {
          c with
          response_timeout = 2.;
          read_timeout = 2.;
          ping_timeout = 1.;
          queue_timeout = 5.;
          connect_timeout = 1.;
        }
      else c
    in
    let client =
      Client.create ~tls:(if https then Runner_tls else No_tls) ~config ()
    in
    let steps = (String.length input - 1) / 3 in
    let steps = min steps 300 in
    let step k =
      let b j = Char.code input.[1 + (3 * k) + j] in
      let op = b 0 mod 24 and target = b 1 and arg = b 2 in
      say "step %d: op %d, target %d, arg %d, at %g" k op target arg
        (Vrun.now ());
      let st = nth_mod (List.rev !streams) target in
      let conn = nth_mod (List.rev !conns) target in
      let r = nth_mod (List.rev !reqs) target in
      match op with
      | 0 -> (
          match st with
          | Some s -> op_headers s ~target ~arg
          | None -> Vrun.return ())
      | 1 | 23 -> (
          match st with Some s -> op_data s ~arg | None -> Vrun.return ())
      | 2 -> (
          match st with Some s -> op_trailers s ~arg | None -> Vrun.return ())
      | 3 -> ( match st with Some s -> op_rst s ~arg | None -> Vrun.return ())
      | 4 -> (
          match conn with
          | Some c -> op_goaway c ~target ~arg
          | None -> Vrun.return ())
      | 5 -> (
          match conn with
          | Some c -> op_settings c ~arg
          | None -> Vrun.return ())
      | 6 -> (
          match conn with
          | Some c -> op_window ~stream_target:st ~conn:c ~arg
          | None -> Vrun.return ())
      | 7 -> (
          match conn with
          | Some c ->
              if arg land 1 = 0 then (
                c.pong <- not c.pong;
                Vrun.return ())
              else send c (frame ~typ:6 ~flags:0 ~stream:0 "pingpong")
          | None -> Vrun.return ())
      | 8 -> (
          match conn with
          | Some c ->
              Option.iter Server.close c.server;
              c.closed <- true;
              Vrun.return ()
          | None -> Vrun.return ())
      | 9 | 10 -> (
          match conn with
          | Some c ->
              let stream =
                match
                  List.filter (fun s -> s.conn == c) (List.rev !streams)
                with
                | [] -> 1
                | l -> (List.nth l (arg mod List.length l)).id
              in
              op_malformed c ~stream ~arg:target
          | None -> Vrun.return ())
      | 11 | 12 ->
          cut := Some arg;
          Vrun.return ()
      | 13 | 14 | 15 ->
          let n = List.length !reqs in
          if n < 8 then (
            let kind =
              match arg mod 6 with
              | 0 -> Get
              | 1 -> Head
              | 2 -> Delete
              | 3 ->
                  let len =
                    match target land 3 with
                    | 0 -> 0
                    | 1 -> 3
                    | 2 -> 128
                    | _ -> 20_000
                  in
                  Post_string len
              | 4 -> Post_stream (target land 63)
              | _ -> Put_stream
            in
            let mode =
              match arg / 6 mod 6 with
              | 0 -> Send
              | 1 -> Read_all
              | 2 -> Read_one
              | 3 -> Read_none
              | 4 -> Iter_all
              | _ -> Iter_raise
            in
            let r =
              {
                i = n + 1;
                kind;
                mode;
                got = Buffer.create 16;
                status = None;
                body = None;
                body_done = false;
                reading = false;
                cancels = [];
                chunks = Queue.create ();
                waiter = None;
                given = 0;
                upload_ended = false;
              }
            in
            reqs := r :: !reqs;
            start client ~https r);
          Vrun.return ()
      | 16 ->
          Option.iter (fun r -> read_op r ~all:false) r;
          Vrun.return ()
      | 17 ->
          let iter = arg land 1 <> 0 in
          let max = if arg land 2 <> 0 then Some (arg lsr 2) else None in
          Option.iter (fun r -> read_op ~iter ?max r ~all:true) r;
          Vrun.return ()
      | 18 ->
          Option.iter
            (fun r ->
              match r.body with
              | Some b when (not r.body_done) && not r.reading ->
                  Client.Body.abort b;
                  r.body_done <- true
              | _ -> ())
            r;
          Vrun.return ()
      | 19 ->
          Option.iter cancel r;
          Vrun.return ()
      | 20 ->
          Option.iter (fun r -> upload_op r ~arg) r;
          Vrun.return ()
      | 21 ->
          Option.iter end_upload r;
          Vrun.return ()
      | _ -> pause (float_of_int arg /. 8.)
    in
    let main () =
      let rec go k =
        if k >= steps then Vrun.return ()
        else
          let* () = step k in
          let* () = pause 0.001 in
          go (k + 1)
      in
      let* () = go 0 in
      (* The end: uploads end, bodies are read, and what is left after 40
         seconds is cancelled. *)
      List.iter end_upload !reqs;
      let* () = pause 0.001 in
      List.iter (fun r -> if r.mode = Send then read_op r ~all:true) !reqs;
      let deadline = Vrun.now () +. 40. in
      let rec wait () =
        if !live = 0 then Vrun.return ()
        else if Vrun.now () < deadline then
          let* () = pause 0.5 in
          wait ()
        else
          (* One at a time: a cancellation may give a place to another
             request, which then needs to run before its own. *)
          let rec cancel_all = function
            | [] -> Vrun.return ()
            | r :: rest ->
                cancel r;
                let* () = pause 0.001 in
                cancel_all rest
          in
          let* () = cancel_all (List.rev !reqs) in
          let* () = pause 1. in
          if !live > 0 then failure "%d tasks do not end once cancelled" !live;
          Vrun.return ()
      in
      wait ()
    in
    (match Vrun.run ~max_time:100_000. main with
    | () -> ()
    | exception e ->
        failure "the run failed at %gs: %s" (Vrun.now ()) (Printexc.to_string e));
    (match Vrun.settle ~d:300. () with
    | () -> ()
    | exception e -> failure "settling failed: %s" (Printexc.to_string e));
    if List.exists (fun s -> not s.Vrun.closed) !Vrun.sockets then
      failure "a connection left open once idle";
    if !Vrun.timers <> [] then failure "a timer left once idle";
    (* A stream that both sides ended, whose body the caller read to its
       end: a reset from the client is a frame on a closed stream. *)
    List.iter
      (fun (s : st) ->
        if s.read_whole && s.c_ended && s.client_reset && not s.broken then
          failure "the client reset stream %d of conn %d, which had ended" s.id
            s.conn.cid)
      !streams;
    List.iter
      (fun r ->
        let seen = sightings r in
        let n = List.length seen in
        if n > 2 then failure "r%d went on %d streams" r.i n;
        (match r.kind with
        | Post_stream _ | Put_stream ->
            if n > 1 then failure "r%d, an upload, went on %d streams" r.i n
        | _ -> ());
        match r.kind with
        | Post_string _ | Post_stream _ ->
            let k = List.length (List.filter (fun s -> not s.refused) seen) in
            if k > 1 then failure "r%d, a POST, was processed %d times" r.i k
        | _ -> ())
      !reqs
  end

(* Without arguments, as AFL runs it: the input on stdin. With
   arguments, files or directories of files, each checked in turn, which
   replays a corpus. *)
let () = Fuzz_main.run check
