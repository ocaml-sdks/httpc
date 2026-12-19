open Httpc_test_support
(* Httpc.Client on the virtual runner, with schedules drawn at random: for
   each seed, a configuration, requests at random times, and servers that
   answer late, close, go silent, send GOAWAY or refuse to connect. Each
   run checks what must always hold:

   - every request ends;
   - a response is the one to its own request;
   - a request said not sent was not seen by the server;
   - a POST is processed at most once;
   - a host never has more connections than the cap;
   - a request opens at most two connections, and the queue a few more;
   - once everything is idle, every connection is closed, and no timer is
     left.

   [test_random.exe SEED] runs one seed and prints what happens. *)

module C = Httpc.Client
module Client = C.Make (Vrun)
module H = Httpun

let ( let* ) = Vrun.bind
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

type server_conn = {
  n : int;
  opened_at : float;
  mutable gone_away : bool; (* HTTP/2: GOAWAY sent, with last = 0 *)
  mutable pending : int list; (* HTTP/2: requests not answered yet *)
}

let body_of id = Printf.sprintf "id %d" id
let pick rng l = List.nth l (Random.State.int rng (List.length l))

let h1_handler rng conn server reqd =
  let id =
    int_of_string
      (Option.get (H.Headers.get (H.Reqd.request reqd).headers "x-id"))
  in
  processed id;
  let respond ?(headers = []) () =
    let body = body_of id in
    H.Reqd.respond_with_string reqd
      (H.Response.create
         ~headers:
           (H.Headers.of_list
              (("Content-Length", string_of_int (String.length body)) :: headers))
         `OK)
      body
  in
  let d = Random.State.float rng 2. in
  match
    pick rng [ `Answer; `Answer; `Answer; `Close_after; `Close; `Silent ]
  with
  | `Answer ->
      trace "conn %d: request %d answered in %.2fs" conn.n id d;
      later d respond
  | `Close_after ->
      trace "conn %d: request %d answered in %.2fs, then the server closes"
        conn.n id d;
      later d (respond ~headers:[ ("Connection", "close") ])
  | `Close ->
      trace "conn %d: request %d, the server closes in %.2fs" conn.n id d;
      later d (fun () -> Server.close (Lazy.force server))
  | `Silent ->
      trace "conn %d: request %d, the server goes silent" conn.n id;
      (Lazy.force server).Server.silent <- true

let h2_handler rng conn server reqd =
  let id =
    int_of_string
      (Option.get (H2.Headers.get (H2.Reqd.request reqd).headers "x-id"))
  in
  if conn.gone_away then trace "conn %d: request %d after GOAWAY" conn.n id
  else (
    processed id;
    conn.pending <- id :: conn.pending;
    let respond () =
      if not conn.gone_away then (
        conn.pending <- List.filter (( <> ) id) conn.pending;
        let body = body_of id in
        H2.Reqd.respond_with_string reqd
          (H2.Response.create
             ~headers:
               (H2.Headers.of_list
                  [ ("content-length", string_of_int (String.length body)) ])
             `OK)
          body)
    in
    let d = Random.State.float rng 2. in
    match
      pick rng [ `Answer; `Answer; `Answer; `Answer; `Goaway; `Close; `Silent ]
    with
    | `Answer ->
        trace "conn %d: request %d answered in %.2fs" conn.n id d;
        later d respond
    | `Goaway ->
        (* The requests not answered yet were not processed. *)
        trace "conn %d: request %d, GOAWAY in %.2fs" conn.n id d;
        later d (fun () ->
            if not conn.gone_away then (
              conn.gone_away <- true;
              List.iter not_processed conn.pending;
              trace "conn %d: GOAWAY, not processed: %s" conn.n
                (String.concat " " (List.map string_of_int conn.pending));
              Server.inject (Lazy.force server) (Server.goaway ~last:0 ~code:0)))
    | `Close ->
        trace "conn %d: request %d, the server closes in %.2fs" conn.n id d;
        later d (fun () -> Server.close (Lazy.force server))
    | `Silent ->
        trace "conn %d: request %d, the server goes silent" conn.n id;
        (Lazy.force server).Server.silent <- true)

let live () =
  List.length (List.filter (fun s -> not s.Vrun.closed) !Vrun.sockets)

(* The servers' connections, by their server. *)
let conns : (Server.t * server_conn) list ref = ref []

(* The connections open that are still in the pool: not past their
   lifetime (less 10%), nor sent GOAWAY. Those that left the pool close
   once their requests end, and do not count. *)
let in_pool config =
  List.length
    (List.filter
       (fun s ->
         (not s.Vrun.closed)
         &&
         match List.assq_opt s.Vrun.server !conns with
         | Some c ->
             (not c.gone_away)
             && Vrun.now () -. c.opened_at < 0.9 *. config.C.max_lifetime
         | None -> true)
       !Vrun.sockets)

let hosts rng config ~https =
  let n = ref 0 in
  Vrun.hosts :=
    fun _ ->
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
            { n = !n; opened_at = Vrun.now (); gone_away = false; pending = [] }
          in
          Vrun.Serve
            (fun () ->
              let rec server =
                lazy
                  (Server.create
                     ?h2:
                       (* In clear, a server with HTTP/2 speaks it. *)
                       (if https then
                          Some (fun reqd -> h2_handler rng conn server reqd)
                        else None)
                     (fun reqd -> h1_handler rng conn server reqd))
              in
              let server = Lazy.force server in
              conns := (server, conn) :: !conns;
              server)

let request rng client ~id ~https =
  let meth = pick rng [ `GET; `GET; `POST ] in
  if meth = `POST then Hashtbl.replace posts id ();
  let timeout = 0.5 +. Random.State.float rng 6. in
  let cancel_after =
    if Random.State.int rng 4 = 0 then Some (Random.State.float rng 5.)
    else None
  in
  let abort = Random.State.int rng 5 = 0 in
  let p =
    Client.send client ~timeout
      {
        meth;
        url = (if https then "https" else "http") ^ "://example.test/";
        headers = [ ("x-id", string_of_int id) ];
        body = (if meth = `POST then String "{}" else Empty);
      }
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
  match r with
  | None -> Vrun.return ()
  | Some (Error e) ->
      trace "request %d (%s): %s%s" id (C.meth_to_string meth)
        (C.error_to_string e)
        (if e.sent then "" else " [not sent]");
      if (not e.sent) && times id > 0 then
        violation "request %d: said not sent, but the server saw it (%s)" id
          (C.error_to_string e);
      Vrun.return ()
  | Some (Ok resp) ->
      if abort then (
        trace "request %d (%s): %d, body aborted" id (C.meth_to_string meth)
          resp.status;
        Client.Body.abort resp.body;
        Vrun.return ())
      else
        let* body = Client.Body.to_string resp.body in
        (match body with
        | Ok b ->
            trace "request %d (%s): %d %s" id (C.meth_to_string meth)
              resp.status b;
            if b <> body_of id then
              violation "request %d: got the response %S" id b
        | Error e ->
            trace "request %d (%s): body: %s" id (C.meth_to_string meth)
              (C.error_to_string e));
        Vrun.return ()

let run_seed seed =
  violations := [];
  Hashtbl.reset seen;
  Hashtbl.reset posts;
  conns := [];
  Vrun.reset ();
  let rng = Random.State.make [| seed |] in
  let https = Random.State.bool rng in
  let config =
    {
      C.max_connections = 1 + Random.State.int rng 4;
      decompress = false;
      decoders = [];
      max_decompressed = C.default_config.max_decompressed;
      idle_timeout = 1. +. Random.State.float rng 30.;
      http2_idle_timeout = 0.;
      http2_idle_ping = 0.;
      http2_idle_ping_interval = 0.;
      http2_busy_ping = infinity;
      connect_timeout = 0.5 +. Random.State.float rng 3.;
      protocols =
        (if Random.State.int rng 4 > 0 then [ `Http1; `Http2 ] else [ `Http1 ]);
      ping_timeout = 0.5 +. Random.State.float rng 5.;
      max_lifetime =
        (if Random.State.bool rng then 2. +. Random.State.float rng 20.
         else 600.);
      non_idempotent_reuse = Random.State.float rng 5.;
      queue_timeout =
        (if Random.State.int rng 4 = 0 then 0.5 +. Random.State.float rng 5.
         else infinity);
      (* Not drawn, so that the seeds keep their scenarios. *)
      response_timeout = infinity;
      read_timeout =
        (if Random.State.int rng 4 = 0 then 0.5 +. Random.State.float rng 5.
         else infinity);
      fail_fast =
        (if Random.State.int rng 4 = 0 then Random.State.float rng 5. else 0.);
      proxy = No_proxy;
      sensitive_headers = C.default_config.sensitive_headers;
      cleartext = C.default_config.cleartext;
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
  let client =
    Client.create ~tls:(if https then Runner_tls else No_tls) ~config ()
  in
  hosts rng config ~https;
  let n = 1 + Random.State.int rng 15 in
  (* Sometimes, [close] while requests go on: they still end. *)
  (if Random.State.int rng 3 = 0 then
     let at = Random.State.float rng 10. in
     Vrun.after at (fun () ->
         trace "close";
         Client.close client));
  let finished = ref 0 in
  let main () =
    for id = 1 to n do
      let start = Random.State.float rng 10. in
      Vrun.after start (fun () ->
          Vrun.spawn () (fun () ->
              let* () = request rng client ~id ~https in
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
  (* Each request opens at most two connections (one if it is not sent
     again), and the pool a few ahead for the queue. *)
  if !Vrun.connects > (2 * n) + config.max_connections then
    violation "%d connections for %d requests" !Vrun.connects n;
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
  List.rev !violations

let () =
  match Sys.argv with
  | [| _; seed |] ->
      verbose := true;
      ignore (run_seed (int_of_string seed) : string list)
  | _ ->
      let seeds = 1000 in
      let failed = ref 0 in
      for seed = 1 to seeds do
        match run_seed seed with
        | [] -> ()
        | v :: _ ->
            incr failed;
            if !failed <= 20 then Printf.printf "seed %d: %s\n" seed v
      done;
      Printf.printf "%d seeds, %d with a violation\n" seeds !failed
