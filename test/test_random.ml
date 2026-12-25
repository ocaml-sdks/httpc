open Httpc_test_support
(* Httpc.Client on the virtual runner, with schedules drawn at random: for
   each seed, a configuration, requests at random times, and servers that
   answer late or before the request's body has come, close, go silent,
   send GOAWAY or refuse to connect. The writes of a socket may also wait
   for a while, or fail while its reads go on. Requests have short or long
   bodies, or streams, some of which fail; long responses come in pieces,
   and are read in several ways, by slices kept for a while among others.
   A few requests switch protocols. Each run checks what must always hold:

   - every request ends, by its deadline if it has one;
   - a response is the one to its own request, whole or cut short with an
     error;
   - a slice does not change while the caller holds it;
   - a request said not sent is never processed, even once the writes that
     waited have gone;
   - a POST is processed at most once;
   - a request's stream is not pulled after its end, and at most once more
     after the request has ended or the socket's writes fail;
   - a request is given a connection that waits for a PING's answer only
     less than a second after a request that was timed out or cancelled;
   - a host never has more connections than the cap;
   - a request opens at most two connections, and the queue a few more;
   - an HTTP/1.1 connection closes a second before the server's own timeout
     ([Keep-Alive: timeout=N]);
   - a connection that switched protocols gives all that the server sent;
   - once everything is idle, every connection is closed, and no timer is
     left.

   [test_random.exe SEED] runs one seed and prints what happens;
   [test_random.exe FIRST LAST] runs those seeds. *)

module C = Httpc.Client
module Client = C.Make (Vrun)
module H = Httpun

let ( let* ) = Vrun.bind

(* What [with_response]'s function returned, whatever it is. *)
let ok p =
  let* v = p in
  Vrun.return (Ok v)

let verbose = ref false

let trace fmt =
  Printf.ksprintf
    (fun s -> if !verbose then Printf.printf "%7.2f %s\n%!" (Vrun.now ()) s)
    fmt

(* What went wrong in a run. *)
let violations : string list ref = ref []

let violation fmt =
  Printf.ksprintf
    (fun s ->
      trace "VIOLATION: %s" s;
      violations := s :: !violations)
    fmt

(* The server's side: how many times it processed each request, by
   number. *)
let seen : (int, int) Hashtbl.t = Hashtbl.create 16
let times id = Option.value (Hashtbl.find_opt seen id) ~default:0
let processed id = Hashtbl.replace seen id (times id + 1)
let not_processed id = Hashtbl.replace seen id (times id - 1)

(* The POSTs, by number. *)
let posts : (int, unit) Hashtbl.t = Hashtbl.create 16

(* Runs [f] later, ignoring what fails: the connection may be gone. *)
let later d f = Vrun.after d (fun () -> try f () with _ -> ())
let eps = 1e-6
let pick rng l = List.nth l (Random.State.int rng (List.length l))
let chance rng n = Random.State.int rng n = 0

type server_conn = {
  n : int;
  opened_at : float;
  mutable gone_away : bool; (* HTTP/2: GOAWAY sent, with last = 0 *)
  mutable pending : int list; (* HTTP/2: requests not answered yet *)
  mutable faulty : bool; (* its writes waited or failed *)
  mutable requests : int; (* come so far *)
  mutable keep_alive : int option; (* HTTP/1.1: the last timeout=N sent *)
}

(* The connection that a request came on last, by the request's number, and
   its place among those of the connection. *)
let conn_of : (int, Server.t * server_conn * int) Hashtbl.t = Hashtbl.create 16

let socket_of server =
  List.find_opt (fun s -> s.Vrun.server == server) !Vrun.sockets

let broken server =
  match socket_of server with
  | Some s -> List.assq_opt s !Vrun.faults = Some Vrun.Fail
  | None -> false

let is_prefix p s =
  String.length p <= String.length s && String.sub s 0 (String.length p) = p

(* What a seed is about: anything, or one of two situations that take several
   events in a row, which seldom come by chance alone. [`Shared]: one HTTP/2
   connection, whose servers answer, with long bodies whose slices are held
   while timers end them. [`Behind]: one connection, whose requests are
   answered before their body has gone, and whose writes wait, so that the
   next requests wait behind them. *)
let focus : [ `Any | `Shared | `Behind ] ref = ref `Any

(* Whether the HTTP/2 servers take one request at a time. *)
let one_stream = ref false

(* When each request started, by its number; and when the PINGs went,
   whether after a request's end, and when bytes last came on their
   connection. *)
let started : (int, float) Hashtbl.t = Hashtbl.create 16
let pings : (float * bool * (unit -> float)) list ref = ref []
let ping_timeout = ref 0.

(* A connection that takes one request gets a PING once that request ends, or
   when idle: no request fails for want of its answer, but those that came
   less than a second after the one that ended went, and those that came once
   the server had sent bytes after the PING, which show that it is there. *)
let check_ping id (e : C.error) =
  let allowed () =
    let start = Option.value (Hashtbl.find_opt started id) ~default:0. in
    List.exists
      (fun (at, check, last_read) ->
        check
        && Float.abs (at +. !ping_timeout -. Vrun.now ()) < 0.001
        && (start < at +. 1.001 || last_read () > at))
      !pings
  in
  match e.reason with
  | `Failed m
    when !one_stream && is_prefix "no answer to a PING" m && not (allowed ()) ->
      violation "request %d: given a connection that waits for a PING" id
  | _ -> ()

(* The requests said not sent. *)
let unsent : (int, string) Hashtbl.t = Hashtbl.create 16

(* The bodies: long enough for several reads, or short, and different for
   each request. *)
let bytes ~id n =
  String.init n (fun i -> Char.chr (33 + (((id * 7) + (i / 3)) mod 90)))

let response_size : (int, int) Hashtbl.t = Hashtbl.create 16

let body_of id =
  match Hashtbl.find_opt response_size id with
  | Some n -> bytes ~id n
  | None -> Printf.sprintf "id %d" id

(* The bodies of the requests, by number. *)
let request_body : (int, string) Hashtbl.t = Hashtbl.create 16

(* The server reads the request's body, and calls [k] at its end. *)
let read_request id schedule_read k =
  let got = Buffer.create 100 in
  let rec read () =
    schedule_read
      ~on_eof:(fun () ->
        let got = Buffer.contents got in
        if
          not
            (is_prefix got
               (Option.value (Hashtbl.find_opt request_body id) ~default:""))
        then violation "request %d: the server got another body" id;
        k ())
      ~on_read:(fun bs ~off ~len ->
        Buffer.add_string got (Bigstringaf.substring bs ~off ~len);
        read ())
  in
  read ()

(* A response's body: at once, or in pieces with pauses in between. *)
let write_pieces rng id ~write ~close =
  let body = body_of id in
  let n = String.length body in
  let rec go off =
    let len = min (n - off) (1 + Random.State.int rng 30_000) in
    write (String.sub body off len);
    if off + len = n then close ()
    else if chance rng 3 then go (off + len)
    else later (Random.State.float rng 0.5) (fun () -> go (off + len))
  in
  go 0

let arrived id conn server =
  processed id;
  conn.requests <- conn.requests + 1;
  Hashtbl.replace conn_of id (server, conn, conn.requests)

let h1_handler rng conn server reqd =
  let id =
    int_of_string
      (Option.get (H.Headers.get (H.Reqd.request reqd).headers "x-id"))
  in
  arrived id conn (Lazy.force server);
  let respond ?(headers = []) () =
    let headers =
      if chance rng 3 then (
        let n = 1 + Random.State.int rng 6 in
        conn.keep_alive <- Some n;
        ("Keep-Alive", Printf.sprintf "timeout=%d" n) :: headers)
      else headers
    in
    let body = body_of id in
    let response length =
      H.Response.create ~headers:(H.Headers.of_list (length :: headers)) `OK
    in
    let length = ("Content-Length", string_of_int (String.length body)) in
    if String.length body < 100 then
      H.Reqd.respond_with_string reqd (response length) body
    else
      let w =
        H.Reqd.respond_with_streaming reqd
          (response
             (if Random.State.bool rng then length
              else ("Transfer-Encoding", "chunked")))
      in
      write_pieces rng id ~write:(H.Body.Writer.write_string w)
        ~close:(fun () -> H.Body.Writer.close w)
  in
  let d = Random.State.float rng 2. in
  let act =
    match
      if !focus <> `Any then `Answer
      else pick rng [ `Answer; `Answer; `Answer; `Close_after; `Close; `Silent ]
    with
    | `Answer ->
        trace "conn %d: request %d answered in %.2fs" conn.n id d;
        fun () -> later d respond
    | `Close_after ->
        trace "conn %d: request %d answered in %.2fs, then the server closes"
          conn.n id d;
        fun () -> later d (respond ~headers:[ ("Connection", "close") ])
    | `Close ->
        trace "conn %d: request %d, the server closes in %.2fs" conn.n id d;
        fun () -> later d (fun () -> Server.close (Lazy.force server))
    | `Silent ->
        trace "conn %d: request %d, the server goes silent" conn.n id;
        fun () -> (Lazy.force server).Server.silent <- true
  in
  (* Sometimes without waiting for the request's body. *)
  let early = !focus = `Behind || chance rng 3 in
  if early then act ();
  read_request id
    (H.Body.Reader.schedule_read (H.Reqd.request_body reqd))
    (fun () -> if not early then act ())

let h2_handler rng conn server reqd =
  let id =
    int_of_string
      (Option.get (H2.Headers.get (H2.Reqd.request reqd).headers "x-id"))
  in
  if conn.gone_away then trace "conn %d: request %d after GOAWAY" conn.n id
  else (
    arrived id conn (Lazy.force server);
    conn.pending <- id :: conn.pending;
    let respond () =
      if not conn.gone_away then (
        conn.pending <- List.filter (( <> ) id) conn.pending;
        let body = body_of id in
        let response headers =
          H2.Response.create ~headers:(H2.Headers.of_list headers) `OK
        in
        let length = ("content-length", string_of_int (String.length body)) in
        if String.length body < 100 then
          H2.Reqd.respond_with_string reqd (response [ length ]) body
        else
          let w =
            H2.Reqd.respond_with_streaming reqd
              (response (if Random.State.bool rng then [ length ] else []))
          in
          write_pieces rng id ~write:(H2.Body.Writer.write_string w)
            ~close:(fun () -> H2.Body.Writer.close w))
    in
    let d = Random.State.float rng 2. in
    let act =
      match
        if !focus <> `Any then `Answer
        else
          pick rng
            [ `Answer; `Answer; `Answer; `Answer; `Goaway; `Close; `Silent ]
      with
      | `Answer ->
          trace "conn %d: request %d answered in %.2fs" conn.n id d;
          fun () -> later d respond
      | `Goaway ->
          (* The requests not answered yet were not processed. *)
          trace "conn %d: request %d, GOAWAY in %.2fs" conn.n id d;
          fun () ->
            later d (fun () ->
                if not conn.gone_away then (
                  conn.gone_away <- true;
                  List.iter not_processed conn.pending;
                  trace "conn %d: GOAWAY, not processed: %s" conn.n
                    (String.concat " " (List.map string_of_int conn.pending));
                  Server.inject (Lazy.force server)
                    (Server.goaway ~last:0 ~code:0)))
      | `Close ->
          trace "conn %d: request %d, the server closes in %.2fs" conn.n id d;
          fun () -> later d (fun () -> Server.close (Lazy.force server))
      | `Silent ->
          trace "conn %d: request %d, the server goes silent" conn.n id;
          fun () -> (Lazy.force server).Server.silent <- true
    in
    let early = chance rng 3 in
    if early then act ();
    read_request id
      (H2.Body.Reader.schedule_read (H2.Reqd.request_body reqd))
      (fun () -> if not early then act ()))

(* The writes of a connection wait from some time on, for a while or for
   ever, or fail. *)
let faults rng conn server =
  if !focus = `Behind || (!focus = `Any && chance rng 2) then
    later (Random.State.float rng 3.) (fun () ->
        match socket_of server with
        | Some s when not s.closed -> (
            conn.faulty <- true;
            match
              if !focus = `Behind then `Stall
              else pick rng [ `Stall; `Stall; `Stall; `Stuck; `Break ]
            with
            | `Stall ->
                let d = Random.State.float rng 4. in
                trace "conn %d: its writes wait for %.2fs" conn.n d;
                Vrun.stall
                  ~all_but_a_byte:(!focus = `Behind || Random.State.bool rng)
                  s;
                later d (fun () ->
                    trace "conn %d: its writes go on" conn.n;
                    Vrun.resume s)
            | `Stuck ->
                trace "conn %d: its writes wait" conn.n;
                Vrun.stall s
            | `Break ->
                trace "conn %d: its writes fail" conn.n;
                Vrun.break s)
        | _ -> ())

let live () =
  List.length (List.filter (fun s -> not s.Vrun.closed) !Vrun.sockets)

(* The servers' connections, by their server. *)
let conns : (Server.t * server_conn) list ref = ref []

(* The HTTP/2 frames of one way of a connection: gives [frame] the type and
   the flags of each. The bytes of HTTP/1.1 look like one frame that never
   ends. *)
let frames frame =
  let header = Buffer.create 9 and skip = ref 0 in
  fun data ->
    let len = String.length data in
    let rec go i =
      if i < len then
        if !skip > 0 then (
          let n = min !skip (len - i) in
          skip := !skip - n;
          go (i + n))
        else (
          Buffer.add_char header data.[i];
          if Buffer.length header = 9 then (
            let byte i = Char.code (Buffer.nth header i) in
            skip := (byte 0 lsl 16) lor (byte 1 lsl 8) lor byte 2;
            frame (byte 3) (byte 4);
            Buffer.clear header)
          else if Buffer.contents header = "PRI * HT" then (
            (* The rest of the 24 bytes that a client starts with. *)
            skip := 16;
            Buffer.clear header);
          go (i + 1))
    in
    go 0

(* What the test sees of a connection's PINGs. *)
type wire = {
  mutable pings : int;
      (* those sent since the server's last HEADERS or DATA frame *)
  mutable last_read : float;
  mutable silent : bool; (* see [gone_silent] *)
  read : string -> unit;
  written : string -> unit;
}

let wires : (Vrun.socket * wire) list ref = ref []

(* The one whose bytes came last. *)
let last_wire : wire option ref = ref None

let wire s =
  match List.assq_opt s !wires with
  | Some w -> w
  | None ->
      let rec w =
        lazy
          {
            pings = 0;
            last_read = Vrun.now ();
            silent = false;
            read =
              frames (fun kind _ ->
                  if kind = 0 || kind = 1 then (Lazy.force w).pings <- 0);
            written =
              frames (fun kind flags ->
                  let w = Lazy.force w in
                  if kind = 6 && flags land 1 = 0 then w.pings <- w.pings + 1);
          }
      in
      let w = Lazy.force w in
      wires := (s, w) :: !wires;
      w

(* The client may send three PINGs without a HEADERS or DATA frame from the
   server in between. After them, it cannot tell whether a server silent for
   a second is still there: when a request times out or is cancelled, the
   connection leaves the pool, and does not come back. *)
let gone_silent s =
  let w = wire s in
  if w.pings >= 3 && Vrun.now () -. w.last_read >= 0.98 then w.silent <- true;
  w.silent

let see_bytes s way data =
  let w = wire s in
  match way with
  | `Written -> w.written data
  | `Read ->
      ignore (gone_silent s : bool);
      w.last_read <- Vrun.now ();
      last_wire := Some w;
      w.read data

(* The connections open that are still in the pool: not past their
   lifetime (less 10%), nor sent GOAWAY, nor silent. Those that left the pool close
   once their requests end, and do not count. *)
let in_pool config =
  List.length
    (List.filter
       (fun s ->
         (not s.Vrun.closed)
         (* A connection that ends waits a second at most for its write, out
            of the pool. *)
         && (not s.Vrun.server.out_closed)
         && (not (List.exists (fun (s', _, _) -> s' == s) !Vrun.stalled))
         &&
         match List.assq_opt s.Vrun.server !conns with
         | Some c ->
             (not c.gone_away)
             (* One whose writes fail takes no request more. *)
             && (not (broken s.Vrun.server))
             && (not (gone_silent s))
             && Vrun.now () -. c.opened_at < 0.9 *. config.C.max_lifetime
         (* One that switches protocols: see [upgrade]. *)
         | None -> false)
       !Vrun.sockets)

(* The server of [upgrade]: it switches protocols, then sends numbered
   messages at random times, and closes. *)
let switched_messages = 5

let switching_server rng () =
  let rec server =
    lazy
      (Server.raw (fun data ->
           let s = Lazy.force server in
           if is_prefix "GET " data then (
             Server.send s
               "HTTP/1.1 101 Switching Protocols\r\n\
                Upgrade: x\r\n\
                Connection: Upgrade\r\n\
                \r\n";
             let rec send i =
               if i > switched_messages then Server.close s
               else (
                 Server.send s (Printf.sprintf "message %d;" i);
                 later (Random.State.float rng 1.) (fun () -> send (i + 1)))
             in
             later (Random.State.float rng 1.) (fun () -> send 1);
             if Random.State.bool rng then
               later (Random.State.float rng 4.) (fun () ->
                   Option.iter
                     (fun s ->
                       trace "switched: the writes fail";
                       Vrun.break s)
                     (socket_of s)))))
  in
  Lazy.force server

let hosts rng config ~https ~max_concurrent =
  let n = ref 0 in
  Vrun.hosts :=
    function
    | "ws.test", _ -> Vrun.Serve (switching_server rng)
    | _ -> (
        (* The connection's number (a refused one has one too). *)
        incr n;
        (* Once what happens at this instant is done: a connection that
         failed may close its socket just after the next one opens. *)
        let this = !n in
        Vrun.after 0. (fun () ->
            if in_pool config > config.C.max_connections then
              violation "connection %d: %d connections open (cap %d)" this
                (in_pool config) config.C.max_connections);
        match
          pick rng [ `Serve; `Serve; `Serve; `Serve; `Serve; `Refuse; `Hang ]
        with
        | `Refuse ->
            trace "conn %d: refused" !n;
            Vrun.Refuse
        | `Hang ->
            trace "conn %d: hangs" !n;
            Vrun.Hang
        | `Serve ->
            trace "conn %d: opened" !n;
            let conn =
              {
                n = !n;
                opened_at = Vrun.now ();
                gone_away = false;
                pending = [];
                faulty = false;
                requests = 0;
                keep_alive = None;
              }
            in
            Vrun.Serve
              (fun () ->
                let rec server =
                  lazy
                    (Server.create ?max_concurrent
                       ?h2:
                         (* In clear, a server with HTTP/2 speaks it. *)
                         (if https then
                            Some (fun reqd -> h2_handler rng conn server reqd)
                          else None)
                       (fun reqd -> h1_handler rng conn server reqd))
                in
                let server = Lazy.force server in
                conns := (server, conn) :: !conns;
                faults rng conn server;
                server))

let sleep d =
  Vrun.wait (fun k ->
      Vrun.after d k;
      ignore)

(* How many times each stream was released. *)
let released : (int, int) Hashtbl.t = Hashtbl.create 16

(* The body of a POST. A stream checks how it is pulled; [over] says whether
   the request has ended. *)
let post_body rng ~id ~over =
  match
    if !focus = `Behind && not (chance rng 4) then `Short
    else pick rng [ `Short; `Short; `Long; `Stream; `Stream ]
  with
  | `Short ->
      Hashtbl.replace request_body id "{}";
      Client.String "{}"
  | `Long ->
      let b = bytes ~id (70_000 + Random.State.int rng 200_000) in
      Hashtbl.replace request_body id b;
      String b
  | `Stream ->
      let pieces = Random.State.int rng (pick rng [ 5; 5; 200 ]) in
      let size = 1 + Random.State.int rng 2000 in
      let b = bytes ~id (pieces * size) in
      Hashtbl.replace request_body id b;
      let fails_at =
        if chance rng 4 then Some (Random.State.int rng (pieces + 1)) else None
      in
      let slow = Random.State.bool rng in
      trace "request %d: a stream of %d pieces of %d bytes%s" id pieces size
        (match fails_at with
        | Some n -> Printf.sprintf ", which fails at %d" n
        | None -> "");
      let i = ref 0 and ended = ref false and pulling = ref false in
      let after_end = ref 0 and after_break = ref 0 in
      Hashtbl.replace released id 0;
      let release () =
        Hashtbl.replace released id (Hashtbl.find released id + 1)
      in
      let next () =
        if Hashtbl.find released id > 0 then
          violation "request %d: its stream pulled after its release" id;
        if !ended then
          violation "request %d: its stream pulled after its end" id;
        if !pulling then
          violation "request %d: its stream pulled twice at once" id;
        if !over then (
          incr after_end;
          if !after_end > 1 then
            violation "request %d: its stream still pulled after the request" id);
        (match Hashtbl.find_opt conn_of id with
        | Some (server, _, _) when broken server ->
            (* One piece meets the failure, and the next was asked for
               before it was known. *)
            incr after_break;
            if !after_break > 2 then
              violation "request %d: its stream pulled when writes fail" id
        | _ -> ());
        pulling := true;
        let* () =
          if slow && chance rng 5 then sleep (Random.State.float rng 1.)
          else Vrun.return ()
        in
        pulling := false;
        if fails_at = Some !i then (
          ended := true;
          Vrun.fail (pick rng [ Failure "the stream failed"; Vrun.Cancelled ]))
        else if !i = pieces then (
          ended := true;
          Vrun.return None)
        else (
          incr i;
          Vrun.return (Some (String.sub b ((!i - 1) * size) size)))
      in
      Stream
        {
          length =
            (if Random.State.bool rng then Some (Int64.of_int (pieces * size))
             else None);
          next;
          release;
        }

(* Reads the response's body in one of the ways of the interface, and checks
   it. The result is whether it came whole. *)
let read_response rng ~id (body : Client.Body.t) =
  let got = Buffer.create 100 in
  let finish r =
    let b = Buffer.contents got and all = body_of id in
    match r with
    | Ok () ->
        trace "request %d: a body of %d bytes" id (String.length b);
        if b <> all then
          violation "request %d: got a response of %d bytes, not its %d" id
            (String.length b) (String.length all);
        Vrun.return true
    | Error e ->
        trace "request %d: body: %s" id (C.error_to_string e);
        check_ping id e;
        if not (is_prefix b all) then
          violation "request %d: got another response, cut short" id;
        Vrun.return false
  in
  match
    if !focus = `Shared then `Held
    else pick rng [ `String; `Next; `Slices; `Held; `Held ]
  with
  | `String -> (
      let* r = Client.Body.to_string body in
      match r with
      | Ok b ->
          Buffer.add_string got b;
          finish (Ok ())
      | Error e -> finish (Error e))
  | `Next ->
      let rec go () =
        let* r = Client.Body.next body in
        match r with
        | Ok (Some s) ->
            Buffer.add_string got s;
            go ()
        | Ok None -> finish (Ok ())
        | Error e -> finish (Error e)
      in
      go ()
  | `Slices ->
      let* r =
        Client.Body.iter_slices body (fun { buf; off; len } ->
            Buffer.add_string got (Bigstringaf.substring buf ~off ~len))
      in
      finish r
  | `Held ->
      (* As a caller that writes each slice somewhere, slowly. *)
      let rec go () =
        let* r = Client.Body.next_slice body in
        match r with
        | Ok (Some { buf; off; len }) ->
            let before = Bigstringaf.substring buf ~off ~len in
            let* () =
              if chance rng 2 then Vrun.return ()
              else sleep (Random.State.float rng 2.)
            in
            if Bigstringaf.substring buf ~off ~len <> before then
              violation "request %d: a slice changed while it was held" id;
            Buffer.add_string got before;
            go ()
        | Ok None -> finish (Ok ())
        | Error e -> finish (Error e)
      in
      go ()

(* The body has been read to its end: over HTTP/1.1, if the server said when
   it closes idle connections, the connection closes a second before, if no
   request takes it. *)
let check_keep_alive ~id =
  match Hashtbl.find_opt conn_of id with
  | Some (server, ({ keep_alive = Some n; _ } as conn), nth)
    when Server.protocol server = Some `Http1 ->
      Vrun.after
        (float (n - 1) +. 0.01)
        (fun () ->
          match socket_of server with
          | Some s when (not s.closed) && conn.requests = nth && not conn.faulty
            ->
              violation "conn %d: idle for %d s, though the server closes at %d"
                conn.n (n - 1) n
          | _ -> ())
  | _ -> ()

let request rng client ~id ~https =
  let meth = if !focus = `Behind then `POST else pick rng [ `GET; `POST ] in
  if meth = `POST then Hashtbl.replace posts id ();
  if !focus <> `Behind && (!focus = `Shared || chance rng 2) then
    Hashtbl.replace response_size id (100 + Random.State.int rng 200_000);
  let timeout = 0.5 +. Random.State.float rng 6. in
  let deadline =
    if chance rng 3 then Some (0.5 +. Random.State.float rng 6.) else None
  in
  let cancel_after =
    if chance rng 4 then Some (Random.State.float rng 5.) else None
  in
  let what =
    pick rng
      [
        `Read; `Read; `Read; `Read; `Idle_timeout; `Idle_timeout; `Abort; `Leave;
      ]
  in
  let over = ref false in
  let start = Vrun.now () in
  Hashtbl.replace started id start;
  let url = (if https then "https" else "http") ^ "://example.test/" in
  let headers = [ ("x-id", string_of_int id) ] in
  let body : Client.body =
    if meth = `POST then post_body rng ~id ~over else Empty
  in
  let on_response (resp : Client.response) =
    trace "request %d (%s): %d" id (C.meth_to_string meth) resp.status;
    match what with
    | `Abort ->
        trace "request %d: body aborted" id;
        Client.Body.abort resp.body;
        Vrun.return ()
    | `Leave -> Vrun.return ()
    | (`Read | `Idle_timeout) as what ->
        if what = `Idle_timeout then
          Client.Body.set_idle_timeout resp.body
            (0.1 +. Random.State.float rng 1.);
        let* whole = read_response rng ~id resp.body in
        if whole then check_keep_alive ~id;
        Vrun.return ()
  in
  let head_timed () =
    match deadline with
    | Some d when Vrun.now () > start +. d +. eps ->
        violation "request %d: its head after its deadline" id
    | _ -> ()
  in
  (* [with_response] ends a body that the function leaves; with [send], that
     is the caller's to do. *)
  let p =
    if what = `Leave || Random.State.bool rng then
      Client.with_response client ~attempt_timeout:timeout
        ?total_timeout:deadline ~headers ~body meth url (fun r ->
          ok
            (head_timed ();
             on_response r))
    else
      let q =
        Client.send client ~attempt_timeout:timeout ?total_timeout:deadline
          ~headers ~body meth url
      in
      let* r = q in
      match r with
      | Ok resp ->
          head_timed ();
          let* () =
            Vrun.protect
              (fun () -> on_response resp)
              ~finally:(fun () -> Client.Body.abort resp.body)
          in
          Vrun.return (Ok ())
      | Error e -> Vrun.return (Error e)
  in
  Option.iter (fun d -> Vrun.after d (fun () -> Vrun.cancel p)) cancel_after;
  let* r =
    Vrun.catch
      (fun () -> Vrun.bind p (fun r -> Vrun.return (Some r)))
      (function
        | Vrun.Cancelled ->
            trace "request %d (%s): cancelled" id (C.meth_to_string meth);
            Vrun.return None
        | e -> Vrun.fail e)
  in
  over := true;
  (match Hashtbl.find_opt released id with
  | Some 0 -> violation "request %d: over, and its stream not released" id
  | _ -> ());
  (match r with
  | None | Some (Ok ()) -> ()
  | Some (Error e) ->
      head_timed ();
      trace "request %d (%s): %s%s" id (C.meth_to_string meth)
        (C.error_to_string e)
        (if e.sent then "" else " [not sent]");
      check_ping id e;
      (* Looked at again at the end of the run ([unsent]). *)
      if not e.sent then Hashtbl.replace unsent id (C.error_to_string e));
  Vrun.return ()

(* A connection that switches protocols, whose writes may fail while the
   server's messages come: all of them are read, then the end. *)
let upgrade rng client ~id =
  let* r = Client.upgrade client ~protocol:"x" `GET "http://ws.test/" in
  match r with
  | Error e ->
      trace "request %d (upgrade): %s" id (C.error_to_string e);
      Vrun.return ()
  | Ok (`Response _) ->
      violation "request %d: not switched" id;
      Vrun.return ()
  | Ok (`Upgraded u) ->
      let rec write i =
        if i = 0 then Vrun.return ()
        else
          let* () = sleep (Random.State.float rng 2.) in
          let* _ = Client.Upgraded.write u "mine" in
          write (i - 1)
      in
      Vrun.spawn () (fun () -> write 3);
      let got = Buffer.create 100 in
      let rec read () =
        let* () =
          if chance rng 3 then sleep (Random.State.float rng 1.)
          else Vrun.return ()
        in
        let* r = Client.Upgraded.read u in
        match r with
        | Ok (Some s) ->
            Buffer.add_string got s;
            read ()
        | Ok None ->
            let all =
              String.concat ""
                (List.init switched_messages (fun i ->
                     Printf.sprintf "message %d;" (i + 1)))
            in
            trace "request %d (upgrade): got %s" id (Buffer.contents got);
            if Buffer.contents got <> all then
              violation "request %d: a switched connection's bytes lost" id;
            Vrun.return ()
        | Error e ->
            violation "request %d: a switched connection failed: %s" id
              (C.error_to_string e);
            Vrun.return ()
      in
      let* () = read () in
      Client.Upgraded.close u;
      Vrun.return ()

let run_seed seed =
  violations := [];
  Hashtbl.reset seen;
  Hashtbl.reset posts;
  Hashtbl.reset unsent;
  Hashtbl.reset conn_of;
  Hashtbl.reset request_body;
  Hashtbl.reset response_size;
  Hashtbl.reset released;
  conns := [];
  wires := [];
  last_wire := None;
  Vrun.reset ();
  Vrun.on_bytes := see_bytes;
  let rng = Random.State.make [| seed |] in
  focus := pick rng [ `Any; `Any; `Any; `Shared; `Behind; `Behind ];
  let https =
    match !focus with
    | `Any | `Behind -> Random.State.bool rng
    | `Shared -> true
  in
  let config =
    {
      C.max_connections =
        (if !focus = `Any then 1 + Random.State.int rng 4 else 1);
      decompress = false;
      decoders = [];
      max_decompressed = C.default_config.max_decompressed;
      idle_timeout = 1. +. Random.State.float rng 30.;
      http2_idle_timeout = 0.;
      http2_idle_ping = 0.;
      http2_idle_ping_interval = 0.;
      http2_busy_ping = infinity;
      (* Without a draw of its own, so that the seeds keep their runs. *)
      http2_stream_window =
        (if seed mod 3 = 0 then 65535 else C.default_config.http2_stream_window);
      connect_timeout = 0.5 +. Random.State.float rng 3.;
      protocols =
        (if !focus <> `Any || Random.State.int rng 4 > 0 then [ `Http1; `Http2 ]
         else [ `Http1 ]);
      ping_timeout = 0.5 +. Random.State.float rng 5.;
      max_lifetime =
        (if Random.State.bool rng then 2. +. Random.State.float rng 20.
         else 600.);
      non_idempotent_reuse = Random.State.float rng 5.;
      queue_timeout =
        (if Random.State.int rng 4 = 0 then 0.5 +. Random.State.float rng 5.
         else infinity);
      response_timeout =
        (if Random.State.int rng 4 = 0 then 0.5 +. Random.State.float rng 5.
         else infinity);
      (* Never infinite: a server that goes silent in the middle of a body
         would hold its request for ever. *)
      read_timeout =
        (if Random.State.int rng 4 = 0 then 0.5 +. Random.State.float rng 5.
         else 30.);
      fail_fast =
        (if Random.State.int rng 4 = 0 then Random.State.float rng 5. else 0.);
      proxy = No_proxy;
      sensitive_headers = C.default_config.sensitive_headers;
      tls_tracing = false;
      cleartext = C.default_config.cleartext;
      cleartext_proxy_password = C.default_config.cleartext_proxy_password;
    }
  in
  (* The same idle timeout for both protocols, and PINGs within it, without
     a draw of their own, so that the seeds keep their runs. *)
  let config =
    {
      config with
      http2_idle_timeout = config.idle_timeout;
      http2_idle_ping = config.idle_timeout /. 3.;
      http2_idle_ping_interval = config.idle_timeout /. 4.;
    }
  in
  trace "seed %d: %s, HTTP/2 %b, cap %d, idle %.2fs, lifetime %.2fs" seed
    (if https then "https" else "http")
    (List.mem `Http2 config.protocols)
    config.max_connections config.idle_timeout config.max_lifetime;
  (* The connections' events, in an order that makes sense: numbers that
     follow one another, connected once, one last event. *)
  let events = Hashtbl.create 16 and failed = ref 0 in
  let connected = Hashtbl.create 16 in
  let idle_pings = ref 0 and busy_pings = ref 0 in
  pings := [];
  ping_timeout := config.ping_timeout;
  let on_event (e : C.event) =
    let id = e.connection in
    (match e.what with
    (* An HTTP/2 connection is ready once the server's first bytes came. *)
    | `Connected _ -> Hashtbl.replace connected id !last_wire
    | `Ping_sent why ->
        let last_read () =
          match Hashtbl.find_opt connected id with
          | Some (Some w) -> w.last_read
          | _ -> neg_infinity
        in
        pings := (Vrun.now (), why = `Check, last_read) :: !pings
    | _ -> ());
    (match e.what with
    | `Ping_sent `Idle -> incr idle_pings
    | `Ping_sent `Busy -> incr busy_pings
    | _ -> ());
    let state = Option.value (Hashtbl.find_opt events id) ~default:`Opening in
    let next =
      match (state, e.what) with
      | `Opening, `Connected _ -> `Open
      | `Opening, (`Connect_failed _ | `Connect_timeout _) ->
          incr failed;
          `Over
      | (`Opening | `Open), `Closed _ -> `Over
      | ((`Opening | `Open) as s), `Goaway _ -> s
      | `Open, (`Ping_sent _ | `Ping_acked _) -> `Open
      | (`Opening | `Open | `Over), _ ->
          violation "connection %d: an event out of order" id;
          state
    in
    Hashtbl.replace events id next
  in
  let client =
    Client.create
      ~tls:(if https then Runner_tls else No_tls)
      ~config ~on_event ()
  in
  (* An HTTP/2 server that takes one request at a time makes the others
     wait for its end. *)
  let max_concurrent =
    if !focus = `Any && chance rng 3 then Some (1 + Random.State.int rng 2)
    else None
  in
  one_stream := max_concurrent = Some 1;
  hosts rng config ~https ~max_concurrent;
  let n = 1 + Random.State.int rng 15 in
  (* Sometimes, [close] while requests go on: they still end. *)
  (if Random.State.int rng 3 = 0 then
     let at = Random.State.float rng 10. in
     Vrun.after at (fun () ->
         trace "close";
         Client.close client));
  let finished = ref 0 in
  (* Sometimes many at once. *)
  let span = pick rng [ 10.; 3. ] in
  let main () =
    for id = 1 to n do
      let start = Random.State.float rng span in
      Vrun.after start (fun () ->
          Vrun.spawn () (fun () ->
              let* () =
                if chance rng 20 then upgrade rng client ~id
                else request rng client ~id ~https
              in
              incr finished;
              Vrun.return ()))
    done;
    Vrun.wait (fun k ->
        let rec check () =
          if !finished = n then k () else Vrun.after 0.1 check
        in
        check ();
        ignore)
  in
  (match Vrun.run ~max_time:600. main with
  | () -> ()
  | exception e ->
      violation "the run failed (%d of %d requests ended): %s" !finished n
        (Printexc.to_string e));
  (* Everything idle: the connections close, their timers go. 60 s is
     more than the idle timeout, PING and connect timeout, and less than
     the default lifetime, which would close them otherwise. *)
  (match Vrun.settle ~d:60. () with
  | () -> ()
  | exception e -> violation "settling failed: %s" (Printexc.to_string e));
  (* The writes that still wait go: a request said not sent is not among
     them. *)
  List.iter Vrun.resume !Vrun.sockets;
  Vrun.settle ~d:10. ();
  Hashtbl.iter
    (fun id e ->
      if times id > 0 then
        violation "request %d: said not sent, but the server saw it (%s)" id e)
    unsent;
  (* Each request opens at most two connections (one if it is not sent
     again), and the pool a few ahead for the queue. *)
  if !Vrun.connects > (2 * n) + config.max_connections then
    violation "%d connections for %d requests" !Vrun.connects n;
  let stats = Client.stats client in
  for id = 1 to stats.opened do
    if Hashtbl.find_opt events id <> Some `Over then
      violation "connection %d: no last event" id
  done;
  if Hashtbl.length events <> stats.opened then
    violation "events for %d connections of %d" (Hashtbl.length events)
      stats.opened;
  if !failed <> stats.connect_failures then
    violation "%d events for %d failures to connect" !failed
      stats.connect_failures;
  if (!idle_pings, !busy_pings) <> (stats.idle_pings, stats.busy_pings) then
    violation "PINGs: %d idle and %d busy in the events, %d and %d counted"
      !idle_pings !busy_pings stats.idle_pings stats.busy_pings;
  if Client.connection_list client <> [] then
    violation "connections listed once idle";
  if live () > 0 then
    violation "%d connection(s) still open once idle" (live ());
  if Client.connections client > 0 then
    violation "the client counts %d connection(s) once idle"
      (Client.connections client);
  if !Vrun.timers <> [] then
    violation "%d timer(s) left once idle, due in %s" (List.length !Vrun.timers)
      (String.concat ", "
         (List.map
            (fun (t, _, _) -> Printf.sprintf "%.2fs" (t -. Vrun.now ()))
            !Vrun.timers));
  Hashtbl.iter
    (fun id () ->
      if times id > 1 then
        violation "request %d: a POST processed %d times" id (times id))
    posts;
  Hashtbl.iter
    (fun id times ->
      if times <> 1 then
        violation "request %d: its stream released %d times" id times)
    released;
  List.rev !violations

let run_seeds first last =
  let failed = ref 0 in
  for seed = first to last do
    match run_seed seed with
    | [] -> ()
    | v :: _ ->
        incr failed;
        if !failed <= 20 then Printf.printf "seed %d: %s\n" seed v
  done;
  Printf.printf "%d seeds, %d with a violation\n" (last - first + 1) !failed

let () =
  match Sys.argv with
  | [| _; first; last |] -> run_seeds (int_of_string first) (int_of_string last)
  | [| _; seed |] ->
      verbose := true;
      ignore (run_seed (int_of_string seed) : string list)
  | _ -> run_seeds 1 1000
