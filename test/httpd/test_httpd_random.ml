(* Httpd.Server on the virtual runner, with schedules drawn at random: for
   each seed, a configuration, and HTTP/1.1 and HTTP/2 clients that write
   bytes to pipes, some of them hostile: they cut heads and bodies anywhere,
   stop reading, keep their windows shut, reset streams or make the server
   reset them, send garbage, or leave midway. The handlers answer late,
   stream, do not read the request's body, or not all of it, raise, or
   compress; the server is sometimes drained or closed. Each run checks what
   must always hold:

   - a handler gets the requests that a client sent, once each, and nothing
     that a client hid in another request;
   - a request's body that the handler reads to its end is the client's, and
     the client had sent its end;
   - each response is the one to its request, and whole, or cut in a way that
     the client can see;
   - a client that does nothing wrong has all its responses, unless the server
     is drained or closed, and it can read them before a reset;
   - the server sends no more than the client's windows allow;
   - the handlers of a connection and the connections stay under their caps;
   - of a client that does not read, the server does not read for ever, and
     it does not serve for ever one that makes it reset its streams;
   - [drain] ends in time, with no connection left;
   - once the clients are silent, the handlers and the connections end within
     the limits of the configuration, and no timer is left.

   [test_httpd_random.exe SEED] runs one seed and prints what happens;
   [test_httpd_random.exe FROM TO] runs many. *)

open Httpc_test_support
open Frames

(* A runner whose [catch], as those of the drivers, lets a cancellation
   through, and that knows whether closing a socket would reset it. *)
module R = struct
  include Vrun

  let catch f h =
    Vrun.catch f (function
      | Vrun.Cancelled -> Vrun.fail Vrun.Cancelled
      | e -> h e)

  let on_close : (Vrun.socket -> unit) ref = ref ignore

  let close (s : Vrun.socket) =
    if not s.closed then !on_close s;
    Vrun.close s
end

module S = Httpd.Server.Make (R)

let ( let* ) = Vrun.bind
let return = Vrun.return
let verbose = ref false

let trace fmt =
  Printf.ksprintf
    (fun s -> if !verbose then Printf.printf "%8.3f %s\n%!" (Vrun.now ()) s)
    fmt

(* What went wrong in a run. *)
let violations : string list ref = ref []

let violation fmt =
  Printf.ksprintf
    (fun s ->
      trace "VIOLATION: %s" s;
      violations := s :: !violations)
    fmt

let sleep d =
  if d <= 0. then return ()
  else
    Vrun.wait (fun k ->
        Vrun.after d k;
        ignore)

(* {1 Randomness} *)

let rng = ref (Random.State.make [| 0 |])
let int n = Random.State.int !rng n
let float x = Random.State.float !rng x
let chance p = Random.State.float !rng 1. < p
let pick l = List.nth l (int (List.length l))

(* {1 Requests}

   What the client sends, what the handler does with it, and what the client
   then expects. *)

type body_read = Nothing | Some_of_it | All
type failure = Works | Fails_first | Fails_midway | Cancelled_midway
type shape = Empty | Whole | Pieces | Pieces_of_length

type plan = {
  id : int;
  conn : int;
  meth : string;
  upload : string;
  read : body_read;
  delay : float; (* before the response *)
  failure : failure;
  shape : shape;
  size : int;
  piece_delay : float;
  compress : bool;
  trailers : bool;
  mutable upload_sent : bool; (* to its end *)
  mutable garbled : bool; (* with something else *)
  mutable calls : int; (* of the handler *)
}

(* The connection's part in a run, as its client and the handlers see it. *)
type conn = {
  n : int;
  h2 : bool;
  mutable clean : bool; (* the client does nothing wrong *)
  mutable handlers : int; (* in progress *)
  mutable plans : plan list; (* the last first *)
  mutable stopped_reading : bool;
}

let plans : (int, plan) Hashtbl.t = Hashtbl.create 16
let conns : (int, conn) Hashtbl.t = Hashtbl.create 16
let config = ref Httpd.Server.default_config

(* Drained or closed: a request may have no response. *)
let stopping = ref false

(* The last time that a client did something. *)
let last_action = ref 0.
let acted () = last_action := Vrun.now ()

(* The longest time that a handler spends by itself. *)
let max_delay = 3.
let max_pieces = 5

let content id n =
  String.init n (fun i ->
      Char.unsafe_chr (97 + (((i * 7) + (i / 97) + id) mod 26)))

let new_plan conn =
  let id = Hashtbl.length plans + 1 in
  let meth = pick [ "GET"; "GET"; "POST"; "POST"; "POST"; "HEAD" ] in
  let size () =
    pick [ 0; 1; int 100; int 2000; int 2000; int 20_000; int 60_000 ]
  in
  let upload = if meth = "POST" then content (id + 13) (size ()) else "" in
  let size = size () in
  let plan =
    {
      id;
      conn = conn.n;
      meth;
      upload;
      read = pick [ Nothing; Some_of_it; All; All ];
      delay = pick [ 0.; 0.; float 0.1; float max_delay ];
      failure =
        (if chance 0.85 then Works
         else pick [ Fails_first; Fails_midway; Cancelled_midway ]);
      shape = pick [ Empty; Whole; Whole; Pieces; Pieces; Pieces_of_length ];
      size;
      piece_delay = pick [ 0.; 0.; float (max_delay /. 10.) ];
      compress = chance 0.2;
      trailers = chance 0.2;
      upload_sent = false;
      garbled = false;
      calls = 0;
    }
  in
  trace "plan %d: read %s, delay %.3f, %s, %s, size %d, pause %.3f%s%s" id
    (match plan.read with
    | Nothing -> "nothing"
    | Some_of_it -> "some"
    | All -> "all")
    plan.delay
    (match plan.failure with
    | Works -> "works"
    | Fails_first -> "fails first"
    | Fails_midway -> "fails midway"
    | Cancelled_midway -> "cancelled midway")
    (match plan.shape with
    | Empty -> "empty"
    | Whole -> "a string"
    | Pieces -> "pieces"
    | Pieces_of_length -> "pieces with a length")
    size plan.piece_delay
    (if plan.compress then ", compressed" else "")
    (if plan.trailers then ", trailers" else "");
  Hashtbl.replace plans id plan;
  conn.plans <- plan :: conn.plans;
  plan

let response_body p = if p.shape = Empty then "" else content p.id p.size

(* Whether the handler's response fails after its head. *)
let fails_midway p =
  match p.failure with
  | Works | Fails_first -> false
  | Fails_midway | Cancelled_midway -> (
      match p.shape with
      | Empty | Whole -> false
      | Pieces | Pieces_of_length -> p.meth <> "HEAD")

(* {1 The handlers} *)

let read_upload conn p (r : S.request) =
  let check_prefix got ~whole =
    let n = String.length got in
    if
      (not p.garbled)
      && (n > String.length p.upload
         || (not (String.equal got (String.sub p.upload 0 n)))
         || (whole && (n < String.length p.upload || not p.upload_sent)))
    then
      violation "request %d: a body of %d bytes%s, of %d, %s" p.id n
        (if whole then ", whole" else "")
        (String.length p.upload)
        (if p.upload_sent then "sent" else "not sent")
  in
  match p.read with
  | Nothing -> return ()
  | Some_of_it -> (
      let* s = S.Body.next r.body in
      match s with
      | Ok (Some s) ->
          check_prefix s ~whole:false;
          return ()
      | Ok None ->
          check_prefix "" ~whole:true;
          return ()
      | Error _ ->
          if conn.clean && not !stopping then
            violation "request %d: the body cannot be read" p.id;
          return ())
  | All -> (
      let* s = S.Body.to_string r.body in
      match s with
      | Ok s ->
          check_prefix s ~whole:true;
          return ()
      | Error e ->
          trace "request %d: body: %s" p.id (Httpd.Server.error_to_string e);
          if conn.clean && not !stopping then
            violation "request %d: body: %s" p.id
              (Httpd.Server.error_to_string e);
          return ())

let stream p =
  let body = response_body p in
  let n = 1 + (p.id mod max_pieces) in
  let i = ref 0 in
  let next () =
    let* () = sleep p.piece_delay in
    let k = !i in
    incr i;
    if k = n / 2 && p.failure = Fails_midway then failwith "midway"
    else if k = n / 2 && p.failure = Cancelled_midway then
      Vrun.fail Vrun.Cancelled
    else if k >= n then return None
    else
      let at k = k * String.length body / n in
      return (Some (String.sub body (at k) (at (k + 1) - at k)))
  in
  let length =
    if p.shape = Pieces_of_length then Some (Int64.of_int p.size) else None
  in
  S.stream ?length next

let handler (r : S.request) =
  match
    Option.bind (List.assoc_opt "x-id" r.headers) (fun id ->
        Hashtbl.find_opt plans (int_of_string id))
  with
  | None ->
      violation "a request that no client sent: %s" r.target;
      return (S.response 404 Empty)
  | Some p ->
      let conn = Hashtbl.find conns p.conn in
      p.calls <- p.calls + 1;
      trace "handler %d on %d: %s, upload %d" p.id conn.n p.meth
        (String.length p.upload);
      if p.calls > 1 then violation "request %d: %d calls" p.id p.calls;
      if Navette_kit.Method.to_string r.meth <> p.meth then
        violation "request %d: %s instead of %s" p.id
          (Navette_kit.Method.to_string r.meth)
          p.meth;
      conn.handlers <- conn.handlers + 1;
      let cap = if conn.h2 then max 1 !config.max_concurrent_streams else 1 in
      if conn.handlers > cap then
        violation "connection %d: %d handlers" conn.n conn.handlers;
      Vrun.protect
        (fun () ->
          let* () = read_upload conn p r in
          let* () = sleep p.delay in
          if p.failure = Fails_first then
            if p.id mod 2 = 0 then failwith "first"
            else Vrun.fail Vrun.Cancelled
          else
            let body =
              match p.shape with
              | Empty -> S.Empty
              | Whole -> S.String (response_body p)
              | Pieces | Pieces_of_length -> stream p
            in
            let trailers =
              if p.trailers then
                Some (fun () -> return [ ("x-trailer", string_of_int p.id) ])
              else None
            in
            let resp =
              S.response 200 ?trailers
                ~headers:[ ("x-id", string_of_int p.id) ]
                body
            in
            return (if p.compress then S.compress_response r resp else resp))
        ~finally:(fun () ->
          trace "handler %d ends" p.id;
          conn.handlers <- conn.handlers - 1)

(* {1 What the client checks} *)

let decompress encoding s =
  match encoding with
  | None -> Some s
  | Some encoding -> (
      let gzip = encoding = "gzip" in
      let z = Zlib.inflate_init (not gzip) in
      let out = Bytes.create 0x4000 and b = Buffer.create 1000 in
      let rec go off =
        let finished, used, n =
          Zlib.inflate_string z s off
            (String.length s - off)
            out 0 (Bytes.length out) Zlib.Z_SYNC_FLUSH
        in
        Buffer.add_subbytes b out 0 n;
        if finished then
          let left = String.length s - off - used in
          if left = if gzip then 8 else 0 then Some (Buffer.contents b)
          else None
        else if used = 0 && n = 0 then None
        else go (off + used)
      in
      (* gzip's header, as the server writes it, has 10 bytes. *)
      match go (if gzip then 10 else 0) with
      | r ->
          Zlib.inflate_end z;
          r
      | exception (Zlib.Error _ | Invalid_argument _) -> None)

(* What [on_response] said of each request, by its id. *)
let reports : (int, Httpd.Server.sent) Hashtbl.t = Hashtbl.create 16

(* A response that the client takes for whole. *)
let check_response p ~status ~headers body =
  trace "response %d: %d, %d bytes" p.id status (String.length body);
  (if p.calls > 0 && (Hashtbl.find conns p.conn).clean && not (fails_midway p)
   then
     match Hashtbl.find_opt reports p.id with
     | None -> violation "request %d: not reported" p.id
     | Some { status = status'; bytes; complete } ->
         (* The server may stop between the last byte and the stream's end. *)
         let end_not_seen = !stopping && p.shape = Pieces_of_length in
         (* Or have ended the request before the handler's response. *)
         let ended_before =
           (Hashtbl.find conns p.conn).h2 && status = 500 && body = ""
           && bytes = 0 && not complete
         in
         if
           (not ended_before)
           && (status' <> status
              || bytes <> String.length body
              || not (complete || end_not_seen))
         then
           violation "request %d: %d, %d bytes, reported as %d, %d, %b" p.id
             status (String.length body) status' bytes complete);
  let id = List.assoc_opt "x-id" headers in
  (* The handler fails after the whole length that it announced. *)
  let all_sent =
    List.mem_assoc "content-length" headers
    && String.equal body (response_body p)
  in
  match status with
  | 200 ->
      if id <> Some (string_of_int p.id) then
        violation "request %d: the response to %s" p.id
          (Option.value id ~default:"none");
      if p.failure = Fails_first then
        violation "request %d: a response, not a failure" p.id;
      if fails_midway p && not all_sent then
        violation "request %d: a response that failed taken for whole" p.id
      else if p.meth = "HEAD" then (
        if body <> "" then violation "request %d: HEAD with a body" p.id)
      else if
        decompress (List.assoc_opt "content-encoding" headers) body
        <> Some (response_body p)
      then
        violation "request %d: a body of %d bytes instead of %d" p.id
          (String.length body) p.size
  | 500 ->
      (* Or the request's body did not come. Over HTTP/2, a body that the
         handler leaves unread for [read_timeout] ends when it holds the
         connection's window that another handler's read waits for. *)
      let conn = Hashtbl.find conns p.conn in
      let held_window =
        conn.h2 && p.read <> All
        && String.length p.upload > 0
        && p.delay >= !config.read_timeout
      in
      if p.failure <> Fails_first && conn.clean && not held_window then
        violation "request %d: 500" p.id
  | _ ->
      if (Hashtbl.find conns p.conn).clean then
        violation "request %d: status %d" p.id status

(* {1 Clients} *)

type client = {
  conn : conn;
  socket : Vrun.socket;
  mutable left : bool; (* closed its socket *)
  mutable ended : bool; (* read the server's end *)
}

let writes = ref 0

(* Writes [s], cut in pieces with short pauses. *)
let send ?(pause = 0.) c s =
  let rec go off =
    let left = String.length s - off in
    if left = 0 || c.left then return ()
    else
      let n =
        if chance 0.5 then left
        else 1 + int (min left (pick [ 3; 100; 20_000 ]))
      in
      acted ();
      incr writes;
      let* () =
        Vrun.catch
          (fun () -> Vrun.write c.socket [ String.sub s off n ])
          (fun _ -> return ())
      in
      acted ();
      let* () = if chance 0.7 then return () else sleep (float pause) in
      go (off + n)
  in
  go 0

let leave c =
  if not c.left then (
    trace "client %d leaves" c.conn.n;
    c.left <- true;
    c.conn.clean <- false;
    acted ();
    Vrun.close c.socket)

(* Reads what the server sends, until its end or [stop_after] bytes. *)
let read_all c ?(stop_after = max_int) on_data =
  let buf = Bigstringaf.create 0x4000 in
  let rec go total =
    if total >= stop_after then (
      trace "client %d stops reading" c.conn.n;
      c.conn.stopped_reading <- true;
      c.conn.clean <- false;
      return ())
    else
      let* n =
        Vrun.catch
          (fun () -> Vrun.read c.socket buf ~off:0 ~len:0x4000)
          (fun _ -> return (-1))
      in
      if n <= 0 then (
        trace "client %d: the server's end" c.conn.n;
        c.ended <- true;
        return ())
      else (
        on_data (Bigstringaf.substring buf ~off:0 ~len:n);
        go (total + n))
  in
  go 0

(* The pauses of a client that does nothing wrong. *)
let short_pause () =
  let { Httpd.Server.header_timeout; idle_timeout; read_timeout; _ } =
    !config
  in
  Float.min 0.2
    (Float.min header_timeout (Float.min idle_timeout read_timeout) /. 20.)

let accept_encoding () =
  pick
    [ []; [ ("accept-encoding", "gzip") ]; [ ("accept-encoding", "deflate") ] ]

(* {2 HTTP/1.1} *)

let chunks s =
  let b = Buffer.create (String.length s + 100) in
  let rec go off =
    let left = String.length s - off in
    if left > 0 then (
      let n = 1 + int (min left (pick [ 10; 5000; 50_000 ])) in
      Buffer.add_string b (Printf.sprintf "%x\r\n" n);
      Buffer.add_string b (String.sub s off n);
      Buffer.add_string b "\r\n";
      go (off + n))
  in
  go 0;
  Buffer.add_string b "0\r\n\r\n";
  Buffer.contents b

(* The responses in [log], all that the server sent, to [requests], in
   order. *)
let check_h1 c requests log ~protocol_errors =
  let len = String.length log in
  let find_from pos sub =
    let n = String.length sub in
    let rec go i =
      if i + n > len then None
      else if String.sub log i n = sub then Some i
      else go (i + 1)
    in
    go pos
  in
  let incomplete p pos =
    (* Cut: the client sees it, as the connection has ended. *)
    trace "response %d: cut" p.id;
    if (not c.ended) && (not c.left) && not c.conn.stopped_reading then
      violation "request %d: a response without an end" p.id;
    if c.conn.clean && (not !stopping) && not (fails_midway p) then
      violation "request %d: a response cut at %d" p.id (len - pos)
  in
  let rec go pos = function
    | [] ->
        if pos < len && not protocol_errors then
          violation "connection %d: %d bytes after the responses" c.conn.n
            (len - pos)
    | (p, version) :: rest as requests -> (
        match find_from pos "\r\n\r\n" with
        | None ->
            if pos < len then incomplete p pos
            else if c.conn.clean && not !stopping then
              violation "request %d: no response" p.id
        | Some e -> (
            let lines =
              String.split_on_char '\n' (String.sub log pos (e - pos))
              |> List.map String.trim
            in
            let status = int_of_string (String.sub (List.hd lines) 9 3) in
            let headers =
              List.map
                (fun l ->
                  let i = String.index l ':' in
                  ( String.lowercase_ascii (String.sub l 0 i),
                    String.trim (String.sub l (i + 1) (String.length l - i - 1))
                  ))
                (List.tl lines)
            in
            let e = e + 4 in
            let closes = List.assoc_opt "connection" headers = Some "close" in
            let whole body next =
              check_response p ~status ~headers body;
              if
                closes || version = "1.0" || fails_midway p
                || (status = 400 && protocol_errors)
              then (
                if next < len then
                  violation "connection %d: more after the last response"
                    c.conn.n)
              else go next rest
            in
            if status = 100 then go e requests
            else if p.meth = "HEAD" then whole "" e
            else
              match
                ( List.assoc_opt "content-length" headers,
                  List.assoc_opt "transfer-encoding" headers )
              with
              | Some _, Some _ ->
                  violation "request %d: two lengths in the response" p.id
              | Some n, None ->
                  let n = int_of_string n in
                  if e + n > len then incomplete p e
                  else whole (String.sub log e n) (e + n)
              | None, Some te -> (
                  if te <> "chunked" || version = "1.0" then
                    violation "request %d: %s for HTTP/%s" p.id te version;
                  let b = Buffer.create 1000 in
                  let rec chunk pos =
                    match find_from pos "\r\n" with
                    | None -> None
                    | Some i ->
                        let n =
                          int_of_string ("0x" ^ String.sub log pos (i - pos))
                        in
                        if n = 0 then
                          (* Then the trailers. *)
                          Option.map (fun i -> i + 4) (find_from i "\r\n\r\n")
                        else if i + 2 + n + 2 > len then None
                        else (
                          Buffer.add_string b (String.sub log (i + 2) n);
                          chunk (i + 2 + n + 2))
                  in
                  match chunk e with
                  | None -> incomplete p e
                  | Some next -> whole (Buffer.contents b) next)
              | None, None ->
                  if version <> "1.0" || not closes then
                    violation "request %d: a response without a length" p.id;
                  (* Its end is that of the connection: that of a response that
                     failed looks the same, in HTTP/1.0. *)
                  let body = String.sub log e (len - e) in
                  if
                    c.ended && c.conn.clean && (not !stopping)
                    && not (fails_midway p)
                  then whole body len))
  in
  go 0 requests

let garbage () = String.init (1 + int 40) (fun _ -> Char.chr (int 256))

(* A client that sends requests one after the other, without waiting for the
   responses, or after some time. *)
let h1_client c =
  let log = Buffer.create 1000 in
  let hostile = not c.conn.clean in
  let requests = ref [] in
  let protocol_errors = ref false in
  let pause = if hostile then float 2. else short_pause () in
  let stop_after = if hostile && chance 0.3 then Some (int 50_000) else None in
  let half_close = chance 0.3 in
  let reader = ref false in
  Vrun.spawn () (fun () ->
      let* () = read_all c ?stop_after (Buffer.add_string log) in
      reader := true;
      return ());
  let rec requests_ n =
    if n = 0 || c.left then return ()
    else
      let p = new_plan c.conn in
      let version = if chance 0.1 then "1.0" else "1.1" in
      let chunked = version = "1.1" && p.meth = "POST" && chance 0.5 in
      let connection =
        if chance 0.1 then [ ("Connection", "close") ]
        else if version = "1.0" && chance 0.5 then
          [ ("Connection", "keep-alive") ]
        else []
      in
      let expect =
        if p.meth = "POST" && version = "1.1" && chance 0.1 then
          [ ("Expect", "100-continue") ]
        else []
      in
      let framing =
        if chunked then [ ("Transfer-Encoding", "chunked") ]
        else if p.meth = "POST" then
          [ ("Content-Length", string_of_int (String.length p.upload)) ]
        else []
      in
      let both_lengths = hostile && chunked && chance 0.2 in
      let connect = hostile && p.meth = "GET" && chance 0.1 in
      let head =
        let target =
          if connect then "CONNECT a:1" else p.meth ^ " /" ^ string_of_int p.id
        in
        let headers =
          [ ("Host", "a"); ("x-id", string_of_int p.id) ]
          @ accept_encoding () @ connection @ expect @ framing
          @ if both_lengths then [ ("Content-Length", "3") ] else []
        in
        Printf.sprintf "%s HTTP/%s\r\n%s\r\n" target version
          (String.concat ""
             (List.map (fun (n, v) -> n ^ ": " ^ v ^ "\r\n") headers))
      in
      let head = if chance 0.1 then "\r\n" ^ head else head in
      let body = if chunked then chunks p.upload else p.upload in
      let all = head ^ body in
      (* Where the client stops, or goes wrong, if it does. *)
      let cut =
        if hostile && chance 0.2 then Some (int (String.length all)) else None
      in
      trace "client %d: request %d, HTTP/%s, upload %d%s%s%s" c.conn.n p.id
        version (String.length p.upload)
        (if chunked then " in chunks" else "")
        (if both_lengths then ", both lengths" else "")
        (match cut with Some n -> Printf.sprintf ", cut at %d" n | None -> "");
      match cut with
      | Some n ->
          if n >= String.length head - 4 then
            requests := (p, version) :: !requests
          else protocol_errors := true;
          let* () = send c ~pause (String.sub all 0 n) in
          let what = int 3 in
          if what = 0 then (
            leave c;
            return ())
          else if what = 1 then (
            (* Could be anything, even the rest of a body. *)
            protocol_errors := true;
            p.garbled <- true;
            send c ~pause (garbage ()))
          else return ()
      | None ->
          (* The end of a body may be read before [send] returns. *)
          requests := (p, version) :: !requests;
          if connect then
            (* Neither the method nor what comes after is what the plan
               says. *)
            Hashtbl.replace plans p.id
              { p with meth = "CONNECT"; upload_sent = true };
          p.upload_sent <- true;
          let* () = send c ~pause all in
          if both_lengths || connect then
            (* This must not be read as a request. *)
            let* () = send c ~pause "GET /hidden HTTP/1.1\r\nHost: a\r\n\r\n" in
            return ()
          else if connection <> [] || version = "1.0" then return ()
          else
            let* () =
              if chance 0.5 then return ()
              else
                sleep
                  (float
                     (if hostile then 2. *. !config.idle_timeout else pause))
            in
            requests_ (n - 1)
  in
  let* () = requests_ (1 + int 5) in
  let* () =
    if hostile && chance 0.4 then (
      let* () = sleep (float 3.) in
      leave c;
      return ())
    else (
      if half_close && not c.left then (
        trace "client %d: half-close" c.conn.n;
        Option.iter
          (fun ((_, up) : Vrun.pipe * Vrun.pipe) -> up.eof <- true)
          c.socket.link);
      return ())
  in
  return (fun () ->
      check_h1 c (List.rev !requests) (Buffer.contents log)
        ~protocol_errors:!protocol_errors)

(* {2 HTTP/2} *)

type stream = {
  plan : plan;
  data : Buffer.t;
  mutable head : (int * (string * string) list) option;
  mutable whole : bool; (* END_STREAM *)
  mutable reset : bool; (* by either side *)
  mutable granted : int; (* by its WINDOW_UPDATE frames *)
}

let h2_client c =
  let hostile = not c.conn.clean in
  let pause = if hostile then float 2. else short_pause () in
  let streams : (int, stream) Hashtbl.t = Hashtbl.create 16 in
  let decoder = Hpack.Decoder.create 4096 in
  let input = Buffer.create 1000 in
  (* The windows: the server may not have seen the last SETTINGS yet. *)
  let window = ref 65535 and not_acked = Queue.create () in
  let set_window w =
    Queue.push w not_acked;
    settings_frame [ (4, Int32.of_int w) ]
  in
  let conn_granted = ref 65535 and conn_received = ref 0 in
  (* What the server's window for the connection still lets the client
     send. *)
  let server_window = ref 65535 in
  (* The server may have ended the connection because of an error. *)
  let goaway = ref false in
  let updates = if hostile then pick [ `Prompt; `Slow; `Never ] else `Prompt in
  (* One task writes: no frame comes in the middle of another. *)
  let output = Queue.create () in
  let wake_writer = ref ignore in
  let push s ~pause k =
    Queue.push (s, pause, k) output;
    let k = !wake_writer in
    wake_writer := ignore;
    k ()
  in
  let rec write_all () =
    match Queue.take_opt output with
    | None ->
        let* () =
          Vrun.wait (fun k ->
              wake_writer := k;
              ignore)
        in
        write_all ()
    | Some (s, pause, k) ->
        let* () = send c ~pause s in
        k ();
        write_all ()
  in
  Vrun.spawn () write_all;
  let send_now s = push s ~pause:0. ignore in
  let send_frames s =
    Vrun.wait (fun k ->
        push s ~pause k;
        ignore)
  in
  let slow_updates = ref 5 in
  let update stream n =
    let grant n =
      conn_granted := !conn_granted + n;
      stream.granted <- stream.granted + n;
      let s =
        window_update_frame ~stream:0 (Int32.of_int n)
        ^
        if stream.whole || stream.reset then ""
        else
          window_update_frame
            ~stream:
              (Hashtbl.fold
                 (fun id s found -> if s == stream then id else found)
                 streams 0)
            (Int32.of_int n)
      in
      send_now s
    in
    match updates with
    | `Never -> ()
    | `Prompt ->
        if chance 0.5 then grant n
        else
          (* After a round trip. *)
          Vrun.after (float pause) (fun () ->
              if not (c.left || c.ended) then grant n)
    | `Slow ->
        if !slow_updates > 0 then (
          decr slow_updates;
          Vrun.after
            (float (0.9 *. !config.write_timeout))
            (fun () -> if not (c.left || c.ended) then grant (max 1 (n / 2))))
  in
  let on_frame ~typ ~flags ~id payload =
    let len = String.length payload in
    let stream = Hashtbl.find_opt streams id in
    let ends stream = if flags land 1 = 1 then stream.whole <- true in
    match (typ, stream) with
    | 0, Some s ->
        if s.whole || (s.reset && not hostile) then
          violation "stream %d: DATA after its end" id;
        if s.head = None then violation "stream %d: DATA before HEADERS" id;
        Buffer.add_string s.data payload;
        conn_received := !conn_received + len;
        if len > 0 then (
          if !conn_received > !conn_granted then
            violation "connection %d: %d bytes, in a window of %d" c.conn.n
              !conn_received !conn_granted;
          let w = Queue.fold max !window not_acked + s.granted in
          if Buffer.length s.data > w then
            violation "stream %d: %d bytes, in a window of %d" id
              (Buffer.length s.data) w);
        ends s;
        if len > 0 then update s len
    | 1, Some s -> (
        match
          Angstrom.parse_string ~consume:All
            (Hpack.Decoder.decode_headers decoder)
            payload
        with
        | Ok (Ok headers) ->
            let headers =
              List.rev_map
                (fun { Hpack.name; value; _ } -> (name, value))
                headers
            in
            (match (s.head, List.assoc_opt ":status" headers) with
            | None, Some status when status <> "100" ->
                s.head <- Some (int_of_string status, headers)
            | None, Some _ -> ()
            | Some _, None ->
                if
                  List.assoc_opt "x-trailer" headers
                  <> Some (string_of_int s.plan.id)
                then violation "stream %d: wrong trailers" id
            | _ -> violation "stream %d: wrong headers" id);
            if s.whole then violation "stream %d: HEADERS after its end" id;
            ends s
        | _ -> violation "stream %d: HPACK" id)
    | (0 | 1), None -> violation "a response on stream %d, not opened" id
    | 3, Some s ->
        trace "client %d: stream %d reset: %s" c.conn.n id
          (error_code_name (Int32.to_int (String.get_int32_be payload 0)));
        s.reset <- true
    | 4, _ ->
        if flags land 1 = 1 then
          Option.iter (fun w -> window := w) (Queue.take_opt not_acked)
        else send_now (settings_frame ~ack:true [])
    | 6, _ -> ()
    | 8, _ when id = 0 && len = 4 ->
        server_window :=
          !server_window
          + (Int32.to_int (String.get_int32_be payload 0) land 0x7fffffff)
    | 7, _ ->
        let code = Int32.to_int (String.get_int32_be payload 4) in
        trace "client %d: GOAWAY, %s" c.conn.n (error_code_name code);
        goaway := true;
        if c.conn.clean && code <> 0 then
          violation "connection %d: GOAWAY, %s" c.conn.n (error_code_name code)
    | _ -> ()
  in
  let rec frames () =
    let s = Buffer.contents input in
    let rec go pos =
      if pos + 9 <= String.length s then
        let len =
          (Int32.to_int (String.get_int32_be s pos) lsr 8) land 0xffffff
        in
        if pos + 9 + len <= String.length s then (
          on_frame
            ~typ:(Char.code s.[pos + 3])
            ~flags:(Char.code s.[pos + 4])
            ~id:(Int32.to_int (String.get_int32_be s (pos + 5)))
            (String.sub s (pos + 9) len);
          go (pos + 9 + len))
        else pos
      else pos
    in
    let pos = go 0 in
    Buffer.clear input;
    Buffer.add_substring input s pos (String.length s - pos)
  and on_data s =
    Buffer.add_string input s;
    frames ()
  in
  let stop_after = if hostile && chance 0.2 then Some (int 50_000) else None in
  Vrun.spawn () (fun () -> read_all c ?stop_after on_data);
  let next_id = ref 1 in
  let open_streams () =
    Hashtbl.fold
      (fun _ s n -> if s.whole || s.reset then n else n + 1)
      streams 0
  in
  (* Something that a client should not do, about stream [id], or that costs
     the server. *)
  let harm id =
    let mark f = Option.iter f (Hashtbl.find_opt streams id) in
    let reset () = mark (fun s -> s.reset <- true) in
    match int 13 with
    | 0 ->
        reset ();
        rst_stream_frame ~stream:id (pick [ 0; 8 ])
    | 1 -> window_update_frame ~stream:id 0l
    | 2 ->
        (* Too much, unless the window is 0. *)
        mark (fun s -> s.granted <- s.granted + 0x7fffffff);
        window_update_frame ~stream:id 0x7fffffffl
    | 3 -> data_frame ~stream:id "late"
    | 4 ->
        frame ~typ:1 ~flags:0x25 ~stream:id
          ("\x00\x00\x00" ^ String.make 1 (Char.chr (id land 127)) ^ "\x10")
    | 5 ->
        String.concat "" (List.init (int 60) (fun _ -> ping_frame "12345678"))
    | 6 ->
        (* A block that decodes to megabytes. *)
        let id = !next_id in
        next_id := id + 2;
        Hashtbl.replace streams id
          {
            plan = { (Hashtbl.find streams 1).plan with id = -1; meth = "HEAD" };
            data = Buffer.create 1;
            head = None;
            whole = false;
            reset = true;
            granted = 0;
          };
        headers_frame ~end_stream:true ~stream:id
          (hpack_block (std_get ())
          ^ "\x40" ^ hpack_str "x-a"
          ^ hpack_str (String.make 4000 'a')
          ^ String.make 5000 '\xbe')
    | 7 -> set_window (pick [ 0; 1000; 65535; 1_000_000 ])
    | 8 -> priority_frame ~stream:id ~dep:id ~weight:3
    | 9 -> goaway_frame 0
    | 10 -> garbage ()
    | 11 ->
        String.concat ""
          (List.init 30 (fun _ -> window_update_frame ~stream:id 0l))
    | _ -> frame ~typ:77 ~flags:3 ~stream:id "unknown"
  in
  let initial =
    if hostile then pick [ 0; 100; 65535; 65535; 1_000_000 ]
    else pick [ 5000; 65535; 1_000_000 ]
  in
  let cut = ref false in
  let rec requests n =
    if n = 0 || c.left || !cut then return ()
    else if
      (not hostile) && open_streams () >= max 1 !config.max_concurrent_streams
    then
      if c.ended then return ()
      else
        let* () = sleep 0.05 in
        requests n
    else
      let p = new_plan c.conn in
      let id = !next_id in
      next_id := id + 2;
      let s =
        {
          plan = p;
          data = Buffer.create 100;
          head = None;
          whole = false;
          reset = false;
          granted = 0;
        }
      in
      Hashtbl.replace streams id s;
      let with_body = p.meth = "POST" in
      let headers =
        [
          (":method", p.meth);
          (":scheme", "http");
          (":path", "/" ^ string_of_int p.id);
          ("x-id", string_of_int p.id);
        ]
        @ accept_encoding ()
        @
        if with_body && chance 0.5 then
          [ ("content-length", string_of_int (String.length p.upload)) ]
        else []
      in
      trace "client %d: request %d on stream %d, upload %d" c.conn.n p.id id
        (String.length p.upload);
      let head =
        headers_frame ~end_stream:(not with_body) ~stream:id
          (hpack_block headers)
      in
      let rec upload off =
        (* The server's windows: 65535 at least for the stream, and what it
           gives for the connection. A client that does nothing wrong stops
           when the server needs no more. *)
        let left = String.length p.upload - off in
        if c.left || s.reset || !cut then return ()
        else if !server_window <= 0 then
          (* A client that does not read does not see the window open. *)
          if c.ended || c.conn.stopped_reading then return ()
          else
            let* () =
              Vrun.wait (fun k ->
                  Vrun.after 0.01 k;
                  ignore)
            in
            upload off
        else
          let n = min (min left (1 + int 16384)) !server_window in
          server_window := !server_window - n;
          let last = off + n = String.length p.upload in
          if last then p.upload_sent <- true;
          let* () =
            send_frames
              (data_frame ~end_stream:last ~stream:id
                 (String.sub p.upload off n))
          in
          if last then return () else upload (off + n)
      in
      if not with_body then p.upload_sent <- true;
      let* () =
        if hostile && chance 0.1 then (
          cut := true;
          trace "client %d: cut" c.conn.n;
          (* The head may be whole, but not its frame. *)
          let* () =
            send_frames (String.sub head 0 (int (String.length head)))
          in
          return ())
        else
          let* () = send_frames head in
          if with_body then upload 0 else return ()
      in
      let* () =
        if hostile && (not !cut) && chance 0.4 then (
          let s = harm (1 + (2 * int (!next_id / 2))) in
          trace "client %d: harm, %S" c.conn.n
            (String.sub s 0 (min 20 (String.length s)));
          send_frames s)
        else return ()
      in
      let* () = if chance 0.5 then return () else sleep (float pause) in
      requests (n - 1)
  in
  let* () =
    send_frames
      (preface ^ set_window initial
      ^
      if chance 0.5 then (
        conn_granted := !conn_granted + 1_000_000;
        window_update_frame ~stream:0 1_000_000l)
      else "")
  in
  let* () = requests (1 + int 8) in
  let* () =
    if hostile && chance 0.4 then (
      let* () = sleep (float 3.) in
      leave c;
      return ())
    else if (not !cut) && chance 0.3 then
      (* No more requests: the responses still come. *)
      send_frames (goaway_frame 0)
    else return ()
  in
  return (fun () ->
      Hashtbl.iter
        (fun id s ->
          let p = s.plan in
          match s.head with
          | Some (status, headers) when s.whole ->
              if p.id > 0 then (
                let body = Buffer.contents s.data in
                (match List.assoc_opt "content-length" headers with
                | Some n
                  when p.meth <> "HEAD" && int_of_string n <> String.length body
                  ->
                    violation "stream %d: %s bytes announced, %d sent" id n
                      (String.length body)
                | _ -> ());
                check_response p ~status ~headers body)
          | _ ->
              trace "stream %d, request %d: no whole response" id p.id;
              (match Hashtbl.find_opt reports p.id with
              | Some { complete = true; bytes; _ }
                when not (c.left || c.conn.stopped_reading) ->
                  violation "request %d: reported complete, %d bytes, of %d"
                    p.id bytes (Buffer.length s.data)
              | _ -> ());
              if c.conn.clean && (not !stopping) && not (fails_midway p) then
                violation "stream %d, request %d: no whole response" id p.id
              else if
                not (s.reset || c.ended || c.left || c.conn.stopped_reading)
              then violation "stream %d: a response without an end" id)
        streams)

(* The calls of the handler for the clients below, whose requests have no
   plan. *)
let flood_calls = ref 0

(* A client that asks, and reads nothing; or that makes the server reset each
   of its requests. *)
let flood_client c =
  c.conn.stopped_reading <- true;
  c.conn.clean <- false;
  let resets = c.conn.h2 && chance 0.5 in
  let sent = ref 0 in
  let up =
    match c.socket.link with Some (_, up) -> up | None -> assert false
  in
  let request i =
    if c.conn.h2 then
      let stream = (2 * i) + 1 in
      headers_frame ~end_stream:true ~stream
        (hpack_block (std_get ~extra:[ ("x-id", "0") ] ()))
      ^ if resets then window_update_frame ~stream 0l else ""
    else "GET / HTTP/1.1\r\nHost: a\r\nx-id: 0\r\n\r\n"
  in
  let start = if c.conn.h2 then preface ^ settings_frame [] else "" in
  Buffer.add_string up.data start;
  let i = ref 0 in
  let rec go n =
    if n = 0 || up.gone then return ()
    else (
      while Buffer.length up.data < if resets then 5000 else 65536 do
        let s = request !i in
        incr i;
        sent := !sent + String.length s;
        Buffer.add_string up.data s
      done;
      acted ();
      let* () = sleep 0.0001 in
      go (n - 1))
  in
  let* () = go 40 in
  let taken = !sent - Buffer.length up.data in
  trace "client %d: flood%s, %d bytes taken, %d handlers" c.conn.n
    (if resets then " of resets" else "")
    taken !flood_calls;
  if (not up.gone) && taken > 1_500_000 then
    violation "connection %d: %d bytes read, and nothing sent" c.conn.n taken;
  (* The last requests may be on their way, and some of the allowance has come
     back. *)
  if
    resets && (not up.gone)
    && !config.max_concurrent_streams > 0
    && !i - 300 > !config.max_resets
  then violation "connection %d: %d requests reset, and it goes on" c.conn.n !i;
  return ignore

(* {1 A run} *)

let run_seed seed =
  Vrun.reset ();
  R.on_close := ignore;
  rng := Random.State.make [| seed |];
  Hashtbl.reset plans;
  Hashtbl.reset conns;
  violations := [];
  stopping := false;
  last_action := 0.;
  flood_calls := 0;
  let seconds () = pick [ 1.; 5.; 10.; 30. ] in
  config :=
    {
      Httpd.Server.default_config with
      max_concurrent_streams = pick [ 0; 1; 3; 10; 100 ];
      max_resets = pick [ 200; 1000; max_int ];
      stream_window = pick [ 65535; 1024 * 1024 ];
      connection_window = pick [ 65535; 2 * 65535; 4 * 1024 * 1024 ];
      max_connections = pick [ 1; 3; 100 ];
      header_timeout = seconds ();
      idle_timeout = seconds ();
      read_timeout = seconds ();
      write_timeout = seconds ();
      min_data_rate = pick [ 0; 0; 1; 100; 10_000 ];
    };
  let cfg = !config in
  trace
    "seed %d: %d streams, %d connections, header %.0f, idle %.0f, read %.0f, \
     write %.0f"
    seed cfg.max_concurrent_streams cfg.max_connections cfg.header_timeout
    cfg.idle_timeout cfg.read_timeout cfg.write_timeout;
  (* The requests of the floods. *)
  Hashtbl.replace conns 0
    {
      n = 0;
      h2 = true;
      clean = false;
      handlers = 0;
      plans = [];
      stopped_reading = true;
    };
  let flood = chance 0.03 in
  (* As a driver's [listen] does: connections wait for room. *)
  let waits = (not flood) && chance 0.5 in
  Hashtbl.reset reports;
  let open_ = ref 0 and calls = ref 0 and reported = ref 0 in
  let server =
    S.create ~config:cfg
      ~on_error:(fun _ e _ -> trace "on_error: %s" (Printexc.to_string e))
      ~refusal_page:(fun { status; target; _ } ->
        trace "refused: %d" status;
        (* At once, or late. *)
        let late =
          match target with Some s -> String.length s mod 4 | None -> 2
        in
        let* () =
          if late = 0 then return ()
          else Vrun.wait (fun k -> Vrun.timer () (float_of_int late) k)
        in
        return ([ ("x-refused", "yes") ], "refused"))
      ~on_connection:(fun _ ->
        incr open_;
        let closed = ref false in
        Httpd.Server.admit
          ~on_close:(fun () ->
            if !closed then violation "a connection closed twice";
            closed := true;
            decr open_)
          ())
      ~on_response:(fun r sent ->
        incr reported;
        match List.assoc_opt "x-id" r.headers with
        | Some id when id <> "0" ->
            let id = int_of_string id in
            if Hashtbl.mem reports id then
              violation "request %d: reported twice" id;
            trace "sent %d: %d, %d bytes, %b" id sent.status sent.bytes
              sent.complete;
            Hashtbl.replace reports id sent
        | _ -> ())
      ()
      (fun r ->
        incr calls;
        if List.assoc_opt "x-id" r.headers = Some "0" then (
          incr flood_calls;
          return (S.response 204 Empty))
        else
          let gone = ref false and stopped = ref false in
          let (_ : unit -> unit) =
            S.watch_client r (fun event ->
                if !gone then violation "%s: told after it was gone" r.target;
                match event with
                | `Gone _ ->
                    trace "%s: gone" r.target;
                    gone := true
                | `Stopped_sending ->
                    trace "%s: the client stopped sending" r.target;
                    if !stopped then violation "%s: stopped twice" r.target;
                    stopped := true)
          in
          handler r)
  in
  let checks = ref [] in
  let clients = 1 + int 4 in
  let connect n =
    let conn =
      {
        n;
        h2 = chance 0.6;
        clean = chance 0.4;
        handlers = 0;
        plans = [];
        stopped_reading = false;
      }
    in
    (* This one would have no stream. *)
    if conn.h2 && cfg.max_concurrent_streams = 0 then conn.clean <- false;
    Hashtbl.replace conns n conn;
    let pipe () : Vrun.pipe =
      { data = Buffer.create 256; eof = false; gone = false }
    in
    let up = pipe () and down = pipe () in
    let placeholder = Server.raw ignore in
    let theirs : Vrun.socket =
      { server = placeholder; closed = false; link = Some (up, down) }
    and ours : Vrun.socket =
      { server = placeholder; closed = false; link = Some (down, up) }
    in
    let refused =
      !stopping || ((not waits) && S.connections server >= cfg.max_connections)
    in
    trace "client %d: HTTP/%s, %s%s" n
      (if conn.h2 then "2" else "1.1")
      (if conn.clean then "clean" else "hostile")
      (if refused then ", refused" else "");
    let c = { conn; socket = ours; left = false; ended = false } in
    let on_close = !R.on_close in
    (R.on_close :=
       fun s ->
         if s == theirs then (
           trace "the server closes connection %d" n;
           if
             conn.clean && (not !stopping) && (not refused)
             && (not (List.exists fails_midway conn.plans))
             && Buffer.length up.data > 0
           then
             violation "connection %d: closed with %d bytes not read" n
               (Buffer.length up.data))
         else on_close s);
    Vrun.spawn () (fun () ->
        if waits then S.serve server theirs ~next:ignore
        else S.serve server theirs);
    if refused then (
      let* () = sleep 0.001 in
      if not up.gone then violation "connection %d: not refused" n;
      return ())
    else
      let* check =
        if flood && n = 1 then flood_client c
        else if conn.h2 then h2_client c
        else h1_client c
      in
      checks := check :: !checks;
      return ()
  in
  let pending = ref clients in
  for n = 1 to clients do
    Vrun.after
      (pick [ 0.; float 1.; float 20. ])
      (fun () ->
        Vrun.spawn () (fun () ->
            let* () = connect n in
            decr pending;
            return ()))
  done;
  (* For the connections that come next. *)
  if chance 0.2 then
    Vrun.after (float 10.) (fun () ->
        S.set_config server
          {
            cfg with
            read_timeout = seconds ();
            write_timeout = seconds ();
            idle_timeout = seconds ();
          });
  (* Drained or closed, sometimes. *)
  if chance 0.25 then
    Vrun.after (float 10.) (fun () ->
        stopping := true;
        acted ();
        if chance 0.3 then (
          trace "close";
          S.close server)
        else
          let timeout = pick [ 0.; 1.; 30. ] in
          trace "drain %.0f" timeout;
          let t0 = Vrun.now () in
          incr pending;
          Vrun.spawn () (fun () ->
              let* () = S.drain ~timeout server in
              decr pending;
              let d = Vrun.now () -. t0 in
              trace "drained in %.1f s" d;
              if d > timeout +. 1.1 then violation "drain took %.1f s" d;
              if S.connections server > 0 then
                violation "drained, and %d connections" (S.connections server);
              return ()));
  let settle d =
    (try Vrun.settle ~d ()
     with e ->
       violation "exception: %s" (Printexc.to_string e);
       Printexc.print_backtrace stdout);
    if S.connections server > cfg.max_connections then
      violation "%d connections" (S.connections server)
  in
  (* Until the clients are silent. *)
  let rounds = ref 0 in
  while (!pending > 0 || Vrun.now () < 25.) && !rounds < 1000 do
    incr rounds;
    settle 1.
  done;
  if !pending > 0 then violation "a client is stuck";
  (* Then what is left of the handlers, of the body that one reads, of the
     responses to write, of a connection that lingers or is idle. *)
  let handlers = max_delay *. 2.5 in
  let limits =
    handlers +. (2. *. cfg.read_timeout) +. (2. *. cfg.write_timeout)
    +. cfg.header_timeout +. cfg.idle_timeout +. 40.
  in
  let rec wait () =
    let until = !last_action +. limits in
    if Vrun.now () < until then (
      settle (until -. Vrun.now ());
      wait ())
  in
  wait ();
  if S.connections server > 0 then
    violation "%d connections left" (S.connections server);
  if !open_ <> 0 then violation "%d connections not told closed" !open_;
  if !calls <> !reported then
    violation "%d requests handled, %d reported" !calls !reported;
  Hashtbl.iter
    (fun n (conn : conn) ->
      if conn.handlers > 0 then
        violation "connection %d: %d handlers left" n conn.handlers)
    conns;
  if !Vrun.timers <> [] then
    violation "%d timers left" (List.length !Vrun.timers);
  List.iter (fun check -> check ()) (List.rev !checks);
  List.rev !violations

let () =
  match Sys.argv with
  | [| _; seed |] ->
      verbose := true;
      List.iter (Printf.printf "%s\n") (run_seed (int_of_string seed))
  | _ ->
      let first, last =
        match Sys.argv with
        | [| _; first; last |] -> (int_of_string first, int_of_string last)
        | _ -> (1, 1000)
      in
      let failed = ref 0 in
      for seed = first to last do
        match run_seed seed with
        | [] -> ()
        | l ->
            incr failed;
            if !failed <= 20 then
              Printf.printf "seed %d: %s\n%!" seed (String.concat "; " l)
      done;
      Printf.printf "%d seeds, %d with a violation\n" (last - first + 1) !failed
