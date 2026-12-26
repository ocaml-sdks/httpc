module Runner = struct
  type 'a io = 'a

  let return x = x
  let bind x f = f x
  let fail = raise

  (* A [Cancelled] is the fibre's own cancellation, which goes on, only if
     the fibre is cancelled. It may also come out of something that [f]
     waited for, such as a promise that a cancelled fibre was to fulfil: a
     failure as any other. *)
  let catch_all f h =
    match f () with
    | v -> v
    | exception (Eio.Cancel.Cancelled _ as e) ->
        Eio.Fiber.check ();
        h e
    | exception e -> h e

  let catch = catch_all
  let protect f ~finally = Fun.protect ~finally f

  let wait register =
    let p, r = Eio.Promise.create () in
    let undo =
      register (fun v -> ignore (Eio.Promise.try_resolve r v : bool))
    in
    match Eio.Promise.await p with
    | v -> v
    | exception (Eio.Cancel.Cancelled _ as e) -> (
        match Eio.Promise.peek p with
        | Some v -> v
        | None ->
            undo ();
            raise e)

  (* The handlers and their streams run in the program's switch, and are
     cancelled with it. What serves them does not: a handler under
     [Eio.Cancel.protect] may still read its request. *)
  type scope = {
    spawn : (unit -> unit) -> unit;
    tasks : Navette_eio_tasks.t;
    clock : float Eio.Time.clock_ty Eio.Resource.t;
  }

  let now () = Mtime.Span.to_float_ns (Mtime_clock.elapsed ()) *. 1e-9
  let yield = Eio.Fiber.yield

  let handler_scope ~sw ~clock tasks =
    let spawn f =
      Eio.Fiber.fork_daemon ~sw (fun () ->
          f ();
          `Stop_daemon)
    in
    { spawn; tasks; clock }

  let connection_scope ~clock tasks =
    { spawn = Navette_eio_tasks.fork tasks; tasks; clock }

  let spawn { spawn; _ } f = spawn f

  let timer { tasks; clock; _ } d f =
    if not (Float.is_finite d) then ignore
    else
      let cancelled = ref false in
      let context = ref None in
      Navette_eio_tasks.fork tasks (fun () ->
          (try
             Eio.Cancel.sub (fun c ->
                 context := Some c;
                 Fun.protect
                   ~finally:(fun () -> context := None)
                   (fun () ->
                     if not !cancelled then
                       Eio.Time.sleep clock (Float.max 0. d)))
           with Eio.Cancel.Cancelled _ when !cancelled -> Eio.Fiber.check ());
          if not !cancelled then f ());
      fun () ->
        if not !cancelled then (
          cancelled := true;
          Option.iter (fun c -> Eio.Cancel.cancel c Exit) !context)

  let with_timeout (scope : scope) d f =
    match Eio.Time.with_timeout scope.clock d (fun () -> Ok (f ())) with
    | Ok v -> `Ok v
    | Error `Timeout -> `Timeout

  type socket = {
    clock : float Eio.Time.clock_ty Eio.Resource.t;
    flow : Eio.Flow.two_way_ty Eio.Resource.t;
    tcp : Eio.Flow.two_way_ty Eio.Resource.t;
    mutable wbuf : Cstruct.t option;
    mutable writing : bool;
    mutable ended : bool; (* The output, by [shutdown_write]. *)
    mutable closed : bool;
    mutable waits : Eio.Cancel.t list; (* See [interruptible]. *)
  }

  let set_nodelay flow =
    match Eio_unix.Resource.fd_opt flow with
    | Some fd -> (
        try
          Eio_unix.Fd.use_exn "TCP_NODELAY" fd (fun fd ->
              Unix.setsockopt fd Unix.TCP_NODELAY true)
        with Unix.Unix_error _ -> ())
    | None -> ()

  let of_flow ~clock ?tcp flow =
    let flow = (flow :> Eio.Flow.two_way_ty Eio.Resource.t) in
    let tcp =
      match tcp with
      | Some t -> (t :> Eio.Flow.two_way_ty Eio.Resource.t)
      | None -> flow
    in
    set_nodelay tcp;
    {
      clock :> float Eio.Time.clock_ty Eio.Resource.t;
      flow;
      tcp;
      wbuf = None;
      writing = false;
      ended = false;
      closed = false;
      waits = [];
    }

  let message = function
    | Failure m -> m
    | End_of_file -> "the connection closed"
    | Eio.Io _ as e -> Fmt.str "%a" Eio.Exn.pp e
    | e -> Printexc.to_string e

  (* Runs [f], a TLS's use of the socket [tcp], and keeps the descriptor
     open meanwhile, even if the socket is closed. Such a TLS as eio-ssl
     waits for the descriptor, and then reads or writes it by its number,
     which would be that of another file by then. The shutdown that comes
     before the close wakes it, or [interrupt]. *)
  let hold tcp f =
    match Eio_unix.Resource.fd_opt tcp with
    | None -> f ()
    | Some fd ->
        Eio_unix.Fd.use fd
          (fun _ -> f ())
          ~if_closed:(fun () -> failwith "the connection closed")

  (* Whether shutting a socket down wakes what waits for it: not on Windows,
     where Eio waits with [select]. *)
  let shutdown_wakes = not Sys.win32

  (* Runs [f], a use of the socket, which [close] interrupts. *)
  let interruptible s f =
    if shutdown_wakes then f ()
    else
      match
        Eio.Cancel.sub (fun c ->
            s.waits <- c :: s.waits;
            Fun.protect f ~finally:(fun () ->
                s.waits <- List.filter (fun c' -> c' != c) s.waits))
      with
      | v -> v
      | exception Eio.Cancel.Cancelled _ when s.closed ->
          Eio.Fiber.check ();
          failwith "the connection closed"

  let interrupt s =
    let waits = s.waits in
    s.waits <- [];
    List.iter (fun c -> Eio.Cancel.cancel c Exit) waits

  let with_flow s f =
    interruptible s (fun () ->
        if s.flow == s.tcp then f s.flow else hold s.tcp (fun () -> f s.flow))

  let write_flow s bufs =
    s.writing <- true;
    Fun.protect
      ~finally:(fun () -> s.writing <- false)
      (fun () -> with_flow s (fun flow -> Eio.Flow.write flow bufs))

  let read s buf ~off ~len =
    if s.closed then 0
    else
      match
        with_flow s (fun flow ->
            Eio.Flow.single_read flow (Cstruct.of_bigarray buf ~off ~len))
      with
      | n -> n
      | exception End_of_file -> 0
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception _ when s.closed -> 0
      | exception e -> failwith (message e)

  let write_buf_size = 65536

  let get_wbuf s =
    match s.wbuf with
    | Some b -> b
    | None ->
        let b = Cstruct.create write_buf_size in
        s.wbuf <- Some b;
        b

  let write s strings =
    let flush_buf wbuf len =
      if len > 0 then write_flow s [ Cstruct.sub wbuf 0 len ]
    in
    match strings with
    | [] -> ()
    | _ -> (
        try
          let wbuf = get_wbuf s in
          let pos = ref 0 in
          let write_str str =
            let slen = String.length str in
            let soff = ref 0 in
            while !soff < slen do
              let space = write_buf_size - !pos in
              let take = min space (slen - !soff) in
              Cstruct.blit_from_string str !soff wbuf !pos take;
              pos := !pos + take;
              soff := !soff + take;
              if !pos = write_buf_size then (
                flush_buf wbuf write_buf_size;
                pos := 0)
            done
          in
          List.iter write_str strings;
          flush_buf wbuf !pos
        with
        | Eio.Cancel.Cancelled _ as e -> raise e
        | e -> failwith (message e))

  let write_iovecs s iovecs =
    match iovecs with
    | [] -> ()
    | [ { Navette_wire.Httpun.IOVec.buffer; off; len } ] -> (
        try write_flow s [ Cstruct.of_bigarray buffer ~off ~len ] with
        | Eio.Cancel.Cancelled _ as e -> raise e
        | e -> failwith (message e))
    | _ when s.flow == s.tcp -> (
        try
          write_flow s
            (List.map
               (fun { Navette_wire.Httpun.IOVec.buffer; off; len } ->
                 Cstruct.of_bigarray buffer ~off ~len)
               iovecs)
        with
        | Eio.Cancel.Cancelled _ as e -> raise e
        | e -> failwith (message e))
    | _ -> (
        try
          let wbuf = get_wbuf s in
          let dst = wbuf.Cstruct.buffer in
          let dst_base = wbuf.Cstruct.off in
          let pos = ref 0 in
          let flush_buf len =
            if len > 0 then write_flow s [ Cstruct.sub wbuf 0 len ]
          in
          let write_one { Navette_wire.Httpun.IOVec.buffer; off; len } =
            let soff = ref off in
            let rem = ref len in
            while !rem > 0 do
              if !pos = 0 && !rem >= write_buf_size then (
                write_flow s [ Cstruct.of_bigarray buffer ~off:!soff ~len:!rem ];
                rem := 0)
              else
                let space = write_buf_size - !pos in
                let take = min space !rem in
                Bigstringaf.blit buffer ~src_off:!soff dst
                  ~dst_off:(dst_base + !pos) ~len:take;
                pos := !pos + take;
                soff := !soff + take;
                rem := !rem - take;
                if !pos = write_buf_size then (
                  flush_buf write_buf_size;
                  pos := 0)
            done
          in
          List.iter write_one iovecs;
          flush_buf !pos
        with
        | Eio.Cancel.Cancelled _ as e -> raise e
        | e -> failwith (message e))

  let write_last s strings =
    Eio.Cancel.protect (fun () ->
        match
          Eio.Time.with_timeout s.clock 1. (fun () -> Ok (write s strings))
        with
        | Ok () -> ()
        | Error `Timeout -> failwith "the client took nothing for a second")

  (* Ends the output: TLS's close_notify, within a second in case the
     client no longer reads, then TCP's end. *)
  let shutdown_write s =
    if not (s.closed || s.ended) then (
      s.ended <- true;
      Eio.Cancel.protect (fun () ->
          (if s.flow != s.tcp then
             try
               ignore
                 (Eio.Time.with_timeout s.clock 1. (fun () ->
                      with_flow s (fun flow -> Eio.Flow.shutdown flow `Send);
                      Ok ())
                   : (unit, [ `Timeout ]) result)
             with _ -> ());
          try Eio.Flow.shutdown s.tcp `Send with _ -> ()))

  let close s =
    if not s.closed then (
      s.closed <- true;
      s.wbuf <- None;
      Eio.Cancel.protect (fun () ->
          let shutdown flow = try Eio.Flow.shutdown flow `All with _ -> () in
          (if s.tcp != s.flow && (not s.ended) && not s.writing then
             try with_flow s shutdown with _ -> ());
          shutdown s.tcp;
          interrupt s))
end

module S = Httpd.Server.Make (Runner)

type 'a io = 'a

module Body = S.Body
module Upgraded = S.Upgraded

type body = S.body =
  | Empty
  | String of string
  | Stream of {
      length : int64 option;
      next : unit -> string option io;
      release : unit -> unit;
    }
  | Upgrade of (Upgraded.t -> unit io)

type request = S.request = {
  meth : Navette_kit.Method.t;
  target : string;
  headers : (string * string) list;
  body : Body.t;
  protocol : Httpd.Server.protocol;
  version : int * int;
  https : bool;
  peer : Unix.sockaddr option;
  client_certificate : X509.Certificate.t option;
  context : Httpd.Server.Context.t;
}

type response = S.response = {
  status : int;
  headers : (string * string) list;
  body : body;
  trailers : unit -> (string * string) list io;
  on_sent : (Httpd.Server.sent -> unit) option;
}

let response = S.response
let stream = S.stream
let push_stream = S.push_stream
let watch_client = S.watch_client
let upgrade = S.upgrade

type handler = S.handler

let default_on_error = S.default_on_error
let compress_response = S.compress_response
let compress = S.compress

module Io = S.Io

(* Serves the connections in the background fibres. *)
module Serving = struct
  type t = { sw : Eio.Switch.t; tasks : Navette_eio_tasks.t }

  (* A connection's handlers that run. *)
  type handlers = { mutable running : int; ended : Eio.Condition.t }

  let key : handlers Httpd.Server.Context.key = Httpd.Server.Context.key ()
  let create sw = { sw; tasks = Navette_eio_tasks.create sw }

  let socket_key : Eio_unix.Fd.t Httpd.Server.Context.key =
    Httpd.Server.Context.key ()

  (* Marks a handler part as running until the returned idempotent [leave] is
     called. *)
  let enter context =
    match Httpd.Server.Context.find key context with
    | None -> ignore
    | Some h ->
        h.running <- h.running + 1;
        let left = ref false in
        fun () ->
          if not !left then (
            left := true;
            h.running <- h.running - 1;
            if h.running = 0 then Eio.Condition.broadcast h.ended)

  (* Runs a part of a handler, for a request with this context. *)
  let counted context f =
    let leave = enter context in
    Fun.protect f ~finally:leave

  (* [serve context] serves a connection until it has closed. If the server's
     switch is cancelled, so are the handlers. Those that are protected may
     still need the connection, which closes once they have ended. *)
  let run t ~context serve =
    let handlers = { running = 0; ended = Eio.Condition.create () } in
    let context = Httpd.Server.Context.add key handlers context in
    let finished, finish = Eio.Promise.create () in
    let cancel_context = ref None in
    if
      Navette_eio_tasks.try_fork t.tasks (fun () ->
          Eio.Promise.resolve finish
            (match
               Eio.Cancel.sub (fun c ->
                   cancel_context := Some c;
                   Fun.protect
                     ~finally:(fun () -> cancel_context := None)
                     (fun () -> serve context))
             with
            | () -> Ok ()
            | exception Eio.Cancel.Cancelled _ -> Ok ()
            | exception e -> Error e))
    then
      match Eio.Promise.await finished with
      | Ok () -> ()
      | Error e -> raise e
      | exception (Eio.Cancel.Cancelled _ as e) ->
          Eio.Cancel.protect (fun () ->
              if Eio.Switch.get_error t.sw <> None then
                while
                  handlers.running > 0 && not (Eio.Promise.is_resolved finished)
                do
                  Eio.Condition.await_no_mutex handlers.ended
                done;
              Option.iter (fun c -> Eio.Cancel.cancel c Exit) !cancel_context;
              ignore (Eio.Promise.await finished : (unit, exn) result));
          raise e
end

type t = {
  server : S.t;
  sw : Eio.Switch.t;
  serving : Serving.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  on_error : request option -> exn -> Printexc.raw_backtrace -> unit;
  mutable stops : (int * (unit -> unit)) list;
  mutable next_stop : int;
  mutable draining : bool;
  mutable closed : bool;
}

let request ?headers ?body ?protocol ?version ?https ?peer ?client_certificate
    ?context ?server meth target =
  S.request ?headers ?body ?protocol ?version ?https ?peer ?client_certificate
    ?context
    ?server:(Option.map (fun t -> t.server) server)
    meth target

let connections t = S.connections t.server
let config t = S.config t.server
let set_config t config = S.set_config t.server config

let report t e =
  try t.on_error None e (Printexc.get_raw_backtrace ()) with _ -> ()

let stop_listeners t =
  let stops = t.stops in
  t.stops <- [];
  List.iter (fun (_, stop) -> try stop () with _ -> ()) stops

let drain ?timeout t =
  (match timeout with
  | Some d when Float.is_nan d || d < 0. ->
      invalid_arg "Httpd.Server.drain: invalid timeout"
  | _ -> ());
  if not t.draining then (
    t.draining <- true;
    stop_listeners t);
  S.drain ?timeout t.server

let close t =
  if not t.closed then (
    t.closed <- true;
    t.draining <- true;
    S.close t.server;
    stop_listeners t)

let register_stop t stop =
  t.next_stop <- t.next_stop + 1;
  let id = t.next_stop in
  t.stops <- (id, stop) :: t.stops;
  fun () -> t.stops <- List.filter (fun (id', _) -> id' <> id) t.stops

let seed_rng =
  let mutex = Mutex.create () and seeded = ref false in
  fun () ->
    if not !seeded then
      Mutex.protect mutex (fun () ->
          if not !seeded then (
            (match Mirage_crypto_rng.generate 1 with
            | _ -> ()
            | exception _ -> Mirage_crypto_rng_unix.use_default ());
            seeded := true))

let socket (req : request) =
  Httpd.Server.Context.find Serving.socket_key req.context

let context_of fd = Httpd.Server.Context.(add Serving.socket_key fd empty)
let no_trailers = (S.response 200 Empty).trailers

let counted (handler : handler) (req : request) =
  let counted f = Serving.counted req.context f in
  let resp, leave_stream =
    counted (fun () ->
        let resp = handler req in
        let leave =
          match resp.body with
          | Stream _ -> Some (Serving.enter req.context)
          | Empty | String _ | Upgrade _ -> None
        in
        (resp, leave))
  in
  let trailers =
    if resp.trailers == no_trailers then resp.trailers
    else fun () -> counted resp.trailers
  in
  let body =
    match (resp.body, leave_stream) with
    | Stream ({ next; release; _ } as s), Some leave ->
        Stream
          {
            s with
            next = (fun () -> counted next);
            release =
              (fun () -> Fun.protect ~finally:leave (fun () -> counted release));
          }
    | Upgrade f, _ -> Upgrade (fun u -> counted (fun () -> f u))
    | (Empty | String _ | Stream _), _ -> resp.body
  in
  { resp with body; trailers }

let create ?tls ?config ?(on_error = default_on_error) ?on_refused ?refusal_page
    ?current_config ?on_connection ?on_response ?pool ~sw ~clock handler =
  if tls <> None then seed_rng ();
  let clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let serving = Serving.create sw in
  let server =
    S.create ?tls ?config ~on_error ?on_refused ?refusal_page ?current_config
      ?on_connection ?on_response ?pool
      ~connection_scope:(Runner.connection_scope ~clock serving.tasks)
      (Runner.handler_scope ~sw ~clock serving.tasks)
      (counted handler)
  in
  {
    server;
    sw;
    serving;
    clock;
    on_error;
    stops = [];
    next_stop = 0;
    draining = false;
    closed = false;
  }

let serve_next ?next ?peer t flow =
  let context =
    match Eio_unix.Resource.fd_opt flow with
    | Some fd -> context_of fd
    | None -> Httpd.Server.Context.empty
  in
  Serving.run t.serving ~context (fun context ->
      S.serve ?next ?peer ~context t.server (Runner.of_flow ~clock:t.clock flow))

let serve ?peer t fd = serve_next ?peer t fd

let listen t listening_socket =
  if t.closed || t.draining then ()
  else
    let stopped = ref false and cancel_ctx = ref None in
    let stop () =
      if not !stopped then (
        stopped := true;
        Option.iter (fun c -> Eio.Cancel.cancel c Exit) !cancel_ctx)
    in
    let unregister = register_stop t stop in
    Fun.protect ~finally:unregister (fun () ->
        let rec loop () =
          if !stopped || t.closed || t.draining then ()
          else
            match
              Eio.Cancel.sub (fun ctx ->
                  cancel_ctx := Some ctx;
                  Fun.protect
                    ~finally:(fun () -> cancel_ctx := None)
                    (fun () ->
                      if !stopped || t.closed || t.draining then raise Exit
                      else
                        let admitted, admit = Eio.Promise.create () in
                        let release_admit () =
                          ignore (Eio.Promise.try_resolve admit () : bool)
                        in
                        Eio.Net.accept_fork ~sw:t.sw listening_socket
                          ~on_error:(fun e ->
                            release_admit ();
                            report t e)
                          (fun flow addr ->
                            Fun.protect ~finally:release_admit (fun () ->
                                serve_next ~next:release_admit
                                  ~peer:(Eio_unix.Net.sockaddr_to_unix addr)
                                  t flow));
                        (* The next one once this one has its place. *)
                        Eio.Promise.await admitted))
            with
            | () -> loop ()
            | exception Exit when !stopped -> ()
            | exception Eio.Cancel.Cancelled _ when !stopped ->
                Eio.Fiber.check ()
            | exception (Eio.Cancel.Cancelled _ as e) -> raise e
            | exception Eio.Io (Eio.Net.E (Connection_failure _), _) -> loop ()
            | exception
                Eio.Io
                  ( Eio.Exn.X
                      (Eio_unix.Unix_error
                         ( ( ECONNABORTED | ECONNRESET | EINTR | EAGAIN
                           | EWOULDBLOCK ),
                           _,
                           _ )),
                    _ ) ->
                loop ()
            | exception
                Eio.Io
                  ( Eio.Exn.X
                      (Eio_unix.Unix_error ((EBADF | EINVAL | ENOTSOCK), _, _)),
                    _ ) ->
                (* The listening socket is no longer one. *)
                ()
            | exception (Eio.Io _ as e) ->
                (* The system's or the network's, not the socket's, so it may
                   pass: no descriptor or memory left, or an error of the new
                   connection, which accept gives on Linux. *)
                report t e;
                Eio.Time.sleep t.clock 0.05;
                loop ()
            | exception e ->
                if not (!stopped || t.closed || t.draining) then report t e
        in
        loop ())
