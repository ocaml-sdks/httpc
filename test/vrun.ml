open Httpc_test_support
(* A deterministic runner for Httpc.Client.Make: promises run by a loop, a
   virtual clock that moves only when nothing else can run, and sockets
   connected in memory to servers without I/O (Server). Promises can be
   cancelled, as Lwt's can. *)

exception Cancelled

type 'a state =
  | Pending of (('a, exn) result -> unit) list
  | Done of ('a, exn) result

type 'a io = { mutable st : 'a state; mutable cancel : unit -> unit }

let ready : (unit -> unit) Queue.t = Queue.create ()
let clock = ref 0.
let timers : (float * int * (unit -> unit)) list ref = ref []
let seq = ref 0

let resolve p r =
  match p.st with
  | Done _ -> ()
  | Pending ks ->
      p.st <- Done r;
      p.cancel <- ignore;
      List.iter (fun k -> Queue.push (fun () -> k r) ready) (List.rev ks)

let on_done p k =
  match p.st with
  | Done r -> Queue.push (fun () -> k r) ready
  | Pending ks -> p.st <- Pending (k :: ks)

let return x = { st = Done (Ok x); cancel = ignore }
let fail e = { st = Done (Error e); cancel = ignore }

let bind p f =
  let q = { st = Pending []; cancel = ignore } in
  q.cancel <- (fun () -> p.cancel ());
  on_done p (function
    | Error e -> resolve q (Error e)
    | Ok x -> (
        match f x with
        | r ->
            q.cancel <- (fun () -> r.cancel ());
            on_done r (resolve q)
        | exception e -> resolve q (Error e)));
  q

let catch f h =
  let q = { st = Pending []; cancel = ignore } in
  let handle e =
    match h e with
    | r ->
        q.cancel <- (fun () -> r.cancel ());
        on_done r (resolve q)
    | exception e -> resolve q (Error e)
  in
  (match f () with
  | p ->
      q.cancel <- (fun () -> p.cancel ());
      on_done p (function Ok x -> resolve q (Ok x) | Error e -> handle e)
  | exception e -> handle e);
  q

(* [catch] lets nothing through: a task is never cancelled from outside. *)
let catch_all = catch

let protect f ~finally =
  let once = ref false in
  let run_finally () =
    if not !once then (
      once := true;
      finally ())
  in
  let q = { st = Pending []; cancel = ignore } in
  (match f () with
  | p ->
      q.cancel <-
        (fun () ->
          p.cancel ();
          run_finally ());
      on_done p (fun r ->
          run_finally ();
          resolve q r)
  | exception e ->
      run_finally ();
      resolve q (Error e));
  q

let wait register =
  let p = { st = Pending []; cancel = ignore } in
  let undo = register (fun v -> resolve p (Ok v)) in
  (match p.st with
  | Pending _ ->
      p.cancel <-
        (fun () ->
          resolve p (Error Cancelled);
          undo ())
  | Done _ -> ());
  p

(* Cancels what [p] waits for, as [Lwt.cancel] does. *)
let cancel p = p.cancel ()
let now () = !clock

(* Resolved once nothing else is ready, as [Lwt.pause] and
   [Eio.Fiber.yield]: a task that waits for nothing goes on meanwhile. *)
let paused : (unit -> unit) Queue.t = Queue.create ()

let yield () =
  let p = { st = Pending []; cancel = ignore } in
  Queue.push (fun () -> resolve p (Ok ())) paused;
  p

let some_ready () =
  if Queue.is_empty ready then Queue.transfer paused ready;
  not (Queue.is_empty ready)

type scope = unit

let spawn () f =
  Queue.push
    (fun () ->
      match f () with
      | p -> on_done p (function Ok () -> () | Error e -> raise e)
      | exception e -> raise e)
    ready

let timer () d f =
  incr seq;
  let id = !seq in
  timers := (!clock +. Float.max 0. d, id, f) :: !timers;
  fun () -> timers := List.filter (fun (_, i, _) -> i <> id) !timers

let with_timeout scope d f =
  let q = { st = Pending []; cancel = ignore } in
  let cancel_timer = ref ignore in
  let work = try f () with e -> fail e in
  let done_ = ref false in
  let finish r =
    if not !done_ then (
      done_ := true;
      !cancel_timer ();
      resolve q r)
  in
  q.cancel <-
    (fun () ->
      if not !done_ then (
        done_ := true;
        !cancel_timer ();
        work.cancel ();
        resolve q (Error Cancelled)));
  on_done work (function
    | Ok v -> finish (Ok (`Ok v))
    | Error e -> finish (Error e));
  (match work.st with
  | Done _ -> ()
  | Pending _ ->
      cancel_timer :=
        timer scope d (fun () ->
            if not !done_ then (
              done_ := true;
              work.cancel ();
              resolve q (Ok `Timeout))));
  q

(* Calls [f] in [d] seconds of virtual time. *)
let after d f = ignore (timer () d f : unit -> unit)

(* Sockets *)

(* One way of a connection in memory, between httpc and httpd: the bytes
   written and not read yet, at most [pipe_capacity] of them, after which
   writes wait. *)
type pipe = {
  data : Buffer.t;
  mutable eof : bool; (* the writer closed its socket *)
  mutable gone : bool; (* the reader closed its socket: writes fail *)
}

let pipe_capacity = ref 65536

type socket = {
  server : Server.t; (* a placeholder for a socket of a pipe *)
  mutable closed : bool; (* closed by the client *)
  link : (pipe * pipe) option; (* what it reads, and what it writes *)
}

(* Reads waiting for the server's bytes: checked after each step. *)
let blocked : (socket * (unit -> bool)) list ref = ref []

(* What a host does when the client connects. *)
type behaviour =
  | Serve of (unit -> Server.t)
  | Slow of float * (unit -> Server.t)  (** served after that many seconds *)
  | Refuse
  | Hang
  | Pipe of (socket -> unit)
      (** a connection in memory: the function gets the server's end *)

let hosts : (string * int -> behaviour) ref = ref (fun _ -> Refuse)
let connects = ref 0

(* The sockets connected so far, the last first. *)
let sockets : socket list ref = ref []

let served make =
  let s = { server = make (); closed = false; link = None } in
  sockets := s :: !sockets;
  return s

(* The hosts that are not local, with their addresses: with [local_only],
   [connect] refuses them, as the drivers do. Every host is local by
   default. *)
let remote : (string -> Ipaddr.t list) ref = ref (fun _ -> [])

(* The addresses that [resolve] gives, for SOCKS5: those of [remote], or
   127.0.0.1, unless [addresses] says otherwise; [resolved] counts the
   queries. *)
let addresses : (string -> Ipaddr.t list option) ref = ref (fun _ -> None)
let resolved = ref 0

(* Connections that hang, stopped by the client. *)
let connects_stopped = ref 0

let connect () ~host ~port ~local_only ~on_cancel =
  incr connects;
  match !remote host with
  | _ :: _ as addresses when local_only ->
      fail (Failure (Httpc.Happy_eyeballs.refused_message host addresses))
  | _ -> (
      match !hosts (host, port) with
      | Serve make -> served make
      | Slow (delay, make) ->
          bind
            (wait (fun k ->
                 after delay k;
                 ignore))
            (fun () -> served make)
      | Pipe serve ->
          let pipe () =
            { data = Buffer.create 100; eof = false; gone = false }
          in
          let up = pipe () and down = pipe () in
          let placeholder = Server.raw ignore in
          serve { server = placeholder; closed = false; link = Some (up, down) };
          return
            { server = placeholder; closed = false; link = Some (down, up) }
      | Refuse -> fail (Failure "connection refused")
      | Hang ->
          let p = { st = Pending []; cancel = ignore } in
          on_cancel (fun () ->
              if match p.st with Pending _ -> true | Done _ -> false then (
                incr connects_stopped;
                resolve p (Error (Failure "stopped"))));
          p)

(* The runner's own TLS, for [Runner_tls]: here, the bytes go in clear. The
   server is the one at the end of a proxy's tunnel, if any. *)
(* The runner's TLS's hosts, ports and ALPN, the last first. *)
let tls_started : (string * int * string list) list ref = ref []

let start_tls () s ~host ~port ~alpn =
  tls_started := (host, port, alpn) :: !tls_started;
  let server = Server.innermost s.server in
  let protocol =
    if Server.has_h2 server && List.mem "h2" alpn then `Http2 else `Http1
  in
  Server.choose server protocol;
  return (s, Some (if protocol = `Http2 then "h2" else "http/1.1"))

let read_pipe s (inbox : pipe) buf ~off ~len =
  let attempt k =
    if s.closed then (
      k (Error (Failure "read on a closed socket"));
      true)
    else if Buffer.length inbox.data > 0 then (
      let data = Buffer.contents inbox.data in
      let n = min len (String.length data) in
      Bigstringaf.blit_from_string data ~src_off:0 buf ~dst_off:off ~len:n;
      Buffer.clear inbox.data;
      Buffer.add_string inbox.data (String.sub data n (String.length data - n));
      k (Ok n);
      true)
    else if inbox.eof then (
      k (Ok 0);
      true)
    else false
  in
  let p = { st = Pending []; cancel = ignore } in
  if not (attempt (resolve p)) then
    blocked := (s, fun () -> attempt (resolve p)) :: !blocked;
  p

(* The servers that reset the connection: once what they sent is read, reads
   fail. *)
let resets : Server.t list ref = ref []

(* Sees the bytes of the connections to servers: what the client reads, and
   what it writes, even if the write waits or fails. *)
let on_bytes : (socket -> [ `Read | `Written ] -> string -> unit) ref =
  ref (fun _ _ _ -> ())

let rec read s buf ~off ~len =
  match s.link with
  | Some (inbox, _) -> read_pipe s inbox buf ~off ~len
  | None -> read_server s buf ~off ~len

and read_server s buf ~off ~len =
  let attempt k =
    if s.closed then (
      k (Error (Failure "read on a closed socket"));
      true)
    else if List.memq s.server !resets && not (Server.has_output s.server) then (
      k (Error (Failure "connection reset by peer"));
      true)
    else if Server.has_output s.server then (
      let data = Server.take s.server len in
      !on_bytes s `Read data;
      Bigstringaf.blit_from_string data ~src_off:0 buf ~dst_off:off
        ~len:(String.length data);
      k (Ok (String.length data));
      true)
    else if s.server.out_closed then (
      k (Ok 0);
      true)
    else false
  in
  let p = { st = Pending []; cancel = ignore } in
  if not (attempt (resolve p)) then
    blocked := (s, fun () -> attempt (resolve p)) :: !blocked;
  p

(* With [stall_writes], a server that reads nothing: writes wait until
   the client closes the socket, and then fail. *)
let stall_writes = ref false

(* Seconds that the client's bytes take to come to the server. *)
let latency = ref 0.

(* The writes that wait, the last first, with their bytes. *)
let stalled : (socket * string list * ((unit, exn) result -> unit)) list ref =
  ref []

(* The faults of one socket's writes, whichever its server: they wait, as
   with [stall_writes], or fail, as when the peer has reset the
   connection. Its reads go on. *)
type fault = Stall | Fail

let faults : (socket * fault) list ref = ref []

(* The sockets whose writes that wait have gone but for their last byte, as
   when the peer's window closes in the middle of a write: the server may
   answer what it has. *)
let partial : socket list ref = ref []

let fault s =
  match List.assq_opt s !faults with
  | Some f -> Some f
  | None -> if !stall_writes then Some Stall else None

let write_error = Failure "write: broken pipe"

(* Writes to a pipe wait while it holds [pipe_capacity] bytes. *)
let write_pipe s (outbox : pipe) strings =
  let rest = ref (String.concat "" strings) in
  let attempt k =
    if s.closed then (
      k (Error (Failure "write on a closed socket"));
      true)
    else if outbox.gone then (
      k (Error (Failure "connection reset by peer"));
      true)
    else
      let room = !pipe_capacity - Buffer.length outbox.data in
      let n = min room (String.length !rest) in
      Buffer.add_string outbox.data (String.sub !rest 0 n);
      rest := String.sub !rest n (String.length !rest - n);
      if !rest = "" then (
        k (Ok ());
        true)
      else false
  in
  let p = { st = Pending []; cancel = ignore } in
  if not (attempt (resolve p)) then
    blocked := (s, fun () -> attempt (resolve p)) :: !blocked;
  p

let rec write s strings =
  match s.link with
  | Some (_, outbox) -> write_pipe s outbox strings
  | None -> write_server s strings

and write_server s strings =
  if s.closed then fail (Failure "write on a closed socket")
  else (
    List.iter (!on_bytes s `Written) strings;
    match fault s with
    | Some Fail -> fail write_error
    | Some Stall ->
        let strings =
          let s' = String.concat "" strings in
          let n = String.length s' in
          if n > 1 && List.memq s !partial then (
            Server.input s.server (String.sub s' 0 (n - 1));
            [ String.sub s' (n - 1) 1 ])
          else strings
        in
        let p = { st = Pending []; cancel = ignore } in
        stalled := (s, strings, resolve p) :: !stalled;
        p
    | None ->
        let input () = List.iter (Server.input s.server) strings in
        if !latency > 0. then after !latency input else input ();
        return ())

(* Takes the writes of [s] that wait out of [stalled], the first first. *)
let take_stalled s =
  let mine, others = List.partition (fun (s', _, _) -> s' == s) !stalled in
  stalled := others;
  List.rev mine

(* The writes of [s] wait from now on; with [all_but_a_byte], for their last
   byte only. *)
let stall ?(all_but_a_byte = false) s =
  if all_but_a_byte && not (List.memq s !partial) then partial := s :: !partial;
  faults := (s, Stall) :: List.remove_assq s !faults

(* The writes of [s] go again, those that waited first. *)
let resume s =
  faults := List.remove_assq s !faults;
  if not s.closed then
    List.iter
      (fun (_, strings, k) ->
        List.iter (Server.input s.server) strings;
        k (Ok ()))
      (take_stalled s)

(* The writes of [s] fail from now on, those that wait too. *)
let break s =
  faults := (s, Fail) :: List.remove_assq s !faults;
  List.iter (fun (_, _, k) -> k (Error write_error)) (take_stalled s)

let write_iovecs s iovecs =
  write s
    (List.map
       (fun { Httpun.IOVec.buffer; off; len } ->
         Bigstringaf.substring buffer ~off ~len)
       iovecs)

let write_last = write

(* Over a pipe, the reader sees the end; a server without I/O ignores it. *)
let shutdown_write s =
  (match s.link with
  | Some (_, outbox) when not s.closed -> outbox.eof <- true
  | _ -> ());
  return ()

let rec close s =
  match s.link with
  | Some (inbox, outbox) ->
      if not s.closed then (
        s.closed <- true;
        outbox.eof <- true;
        inbox.gone <- true;
        Buffer.clear inbox.data)
  | None -> close_server s

and close_server s =
  if not s.closed then (
    s.closed <- true;
    Server.input_eof s.server;
    List.iter
      (fun (_, _, k) -> k (Error (Failure "write on a closed socket")))
      (take_stalled s))

let check_blocked () =
  let still = List.filter (fun (_, attempt) -> not (attempt ())) !blocked in
  blocked := still

(* Runs [main] to its end: ready tasks first, then the earliest timer.
   Fails after too many steps or too much virtual time. *)
let run ?(max_time = 3600.) main =
  let result = ref None in
  spawn () (fun () ->
      bind (main ()) (fun v ->
          result := Some v;
          return ()));
  let steps = ref 0 in
  let rec loop () =
    incr steps;
    if !steps > 1_000_000 then failwith "Vrun.run: too many steps";
    match !result with
    | Some v -> v
    | None -> (
        if some_ready () then (
          (Queue.pop ready) ();
          check_blocked ();
          loop ())
        else
          match List.sort compare !timers with
          | [] -> failwith "Vrun.run: blocked, no timer"
          | (time, id, f) :: _ ->
              if time > max_time then failwith "Vrun.run: too much time";
              timers := List.filter (fun (_, i, _) -> i <> id) !timers;
              clock := Float.max !clock time;
              f ();
              check_blocked ();
              loop ())
  in
  loop ()

(* Lets everything settle: runs tasks, and timers up to [d] seconds from
   now. *)
let settle ?(d = 0.) () =
  let until = !clock +. d in
  let rec loop () =
    if some_ready () then (
      (Queue.pop ready) ();
      check_blocked ();
      loop ())
    else
      match List.sort compare !timers with
      | (time, id, f) :: _ when time <= until ->
          timers := List.filter (fun (_, i, _) -> i <> id) !timers;
          clock := Float.max !clock time;
          f ();
          check_blocked ();
          loop ()
      | _ -> clock := Float.max !clock until
  in
  loop ()

(* Forgets the tasks, timers and reads of the tests before. *)
let reset () =
  (remote := fun _ -> []);
  (addresses := fun _ -> None);
  tls_started := [];
  resolved := 0;
  Queue.clear ready;
  Queue.clear paused;
  timers := [];
  blocked := [];
  stall_writes := false;
  stalled := [];
  faults := [];
  resets := [];
  partial := [];
  latency := 0.;
  connects := 0;
  connects_stopped := 0;
  sockets := [];
  clock := 0.

(* Shadows the resolution of promises, which comes before. *)
let resolve () host =
  incr resolved;
  match !addresses host with
  | Some l -> return l
  | None -> (
      match !remote host with
      | _ :: _ as l -> return l
      | [] -> return [ Ipaddr.of_string_exn "127.0.0.1" ])
