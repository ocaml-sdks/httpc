module type TLS = sig
  type tag = private [> `Generic ]
  type config

  val connect :
    config ->
    host:string ->
    port:int ->
    alpn:string list ->
    tag Eio.Net.stream_socket_ty Eio.Resource.t ->
    Eio.Flow.two_way_ty Eio.Resource.t * string option
end

module No_tls = struct
  type tag = [ `Generic ]
  type config = unit

  let connect () ~host:_ ~port:_ ~alpn:_ _ =
    failwith "Httpc_eio has no TLS of its own: use Ocaml_tls"
end

(* [f ()], which blocks, in one of a bounded number of threads. Unlike
   [Eio_unix.run_in_systhread], which waits for the thread whatever happens,
   the wait can be cancelled: the thread then goes on alone, and its result is
   dropped. The bound keeps a DNS stall from using up the system's threads.

   A thread ends once nothing waits for one, rather than wait for more: a
   domain ends only once all its threads have. For the same reason each
   domain has its own threads, and waits for its own lookups only. *)
type threads = {
  mutex : Mutex.t;
  tasks : (unit -> unit) Queue.t;
  mutable running : int;
}

let max_threads = 32

let threads =
  Domain.DLS.new_key (fun () ->
      { mutex = Mutex.create (); tasks = Queue.create (); running = 0 })

let in_thread_pool task =
  let t = Domain.DLS.get threads in
  let rec work () =
    match
      Mutex.protect t.mutex (fun () ->
          let task = Queue.take_opt t.tasks in
          if task = None then t.running <- t.running - 1;
          task)
    with
    | None -> ()
    | Some task ->
        (try task () with _ -> ());
        work ()
  in
  Mutex.protect t.mutex (fun () ->
      (* The new thread waits for the mutex, so for the task. If there cannot
         be one, those that run take the task. *)
      (if t.running < max_threads then
         match Thread.create work () with
         | (_ : Thread.t) -> t.running <- t.running + 1
         | exception e -> if t.running = 0 then raise e);
      Queue.push task t.tasks)

let in_thread_cancel ?cancelled f =
  let result, set_result = Eio.Promise.create () in
  let local_cancelled = Atomic.make false in
  let is_cancelled () =
    Atomic.get local_cancelled
    || match cancelled with Some c -> Atomic.get c | None -> false
  in
  in_thread_pool (fun () ->
      if not (is_cancelled ()) then
        Eio.Promise.resolve set_result
          (match f () with v -> Ok v | exception e -> Error e));
  try Eio.Promise.await_exn result
  with Eio.Cancel.Cancelled _ as e ->
    Atomic.set local_cancelled true;
    raise e

let in_thread f = in_thread_cancel f

module Make_runner (T : TLS) = struct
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
        (* The value may have come between the cancellation and this
           fibre's turn: it is taken, as Lwt and Async would, and the
           cancellation comes at the next wait. Dropped, it would be lost:
           a place in the pool, or a chunk of a body. *)
        match Eio.Promise.peek p with
        | Some v -> v
        | None ->
            undo ();
            raise e)

  type scope = {
    tasks : Navette_eio_tasks.t;
    net : T.tag Eio.Net.ty Eio.Resource.t;
    clock : float Eio.Time.clock_ty Eio.Resource.t;
    tls : T.config;
  }

  (* A monotonic clock: setting the system's clock moves no deadline. *)
  let now () = Mtime.Span.to_float_ns (Mtime_clock.elapsed ()) *. 1e-9

  let with_timeout scope d f =
    match Eio.Time.with_timeout scope.clock d (fun () -> Ok (f ())) with
    | Ok v -> `Ok v
    | Error `Timeout -> `Timeout

  let yield = Eio.Fiber.yield
  let spawn { tasks; _ } f = Navette_eio_tasks.fork tasks f

  (* [context] is the timer's while it sleeps only: Eio refuses to cancel a
     context that has finished, and [f] runs outside it, so that cancelling
     the timer from [f] does not cancel [f]. *)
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

  type socket = {
    clock : float Eio.Time.clock_ty Eio.Resource.t;
    flow : Eio.Flow.two_way_ty Eio.Resource.t;
    tcp : Eio.Flow.two_way_ty Eio.Resource.t;
        (* The TCP socket, under the TLS that [flow] may add. *)
    stream : T.tag Eio.Net.stream_socket_ty Eio.Resource.t;
        (* The same, for [T.connect]. *)
    release : unit Eio.Promise.u;
    in_last : int ref;
    last_done : Eio.Condition.t;
    mutable wbuf : Cstruct.t option;
    mutable writing : bool;
    mutable ended : bool; (* The output, by [shutdown_write]. *)
    mutable closed : bool;
    mutable waits : Eio.Cancel.t list; (* See [interruptible]. *)
  }

  let message = function
    | Failure m -> m
    | End_of_file -> "the connection closed"
    | Eio.Io _ as e -> Fmt.str "%a" Eio.Exn.pp e
    | e -> Printexc.to_string e

  (* The socket belongs to a switch of its own, in a background fibre,
     released when the socket is closed or the scope's switch ends. The function given to [on_cancel] stops the connection while it
     is being made. *)
  let connect_one { tasks; net; clock; _ } addr ~on_cancel =
    let ready, set_ready = Eio.Promise.create () in
    let released, release = Eio.Promise.create () in
    let in_last = ref 0 and last_done = Eio.Condition.create () in
    let stopped = ref false and context = ref None in
    on_cancel (fun () ->
        if not !stopped then (
          stopped := true;
          Option.iter (fun c -> Eio.Cancel.cancel c Exit) !context));
    if
      not
        (Navette_eio_tasks.try_fork tasks (fun () ->
             try
               Eio.Switch.run (fun sw ->
                   match
                     Eio.Cancel.sub (fun c ->
                         context := Some c;
                         Fun.protect
                           ~finally:(fun () -> context := None)
                           (fun () ->
                             if !stopped then failwith "cancelled";
                             Eio.Net.connect ~sw net addr))
                   with
                   | exception Eio.Cancel.Cancelled _ when !stopped ->
                       Eio.Fiber.check ();
                       Eio.Promise.resolve set_ready
                         (Error (Failure "cancelled"))
                   | flow ->
                       (* Requests are written whole: Nagle's algorithm would
                          only hold back the next one, or an HTTP/2 frame,
                          until the server acknowledges the last. *)
                       (match Eio_unix.Resource.fd_opt flow with
                       | Some fd -> (
                           try
                             Eio_unix.Fd.use_exn "TCP_NODELAY" fd (fun fd ->
                                 Unix.setsockopt fd Unix.TCP_NODELAY true)
                           with Unix.Unix_error _ -> ())
                       | None -> ());
                       Eio.Promise.resolve set_ready (Ok flow);
                       Fun.protect
                         ~finally:(fun () ->
                           if !in_last > 0 then
                             Eio.Cancel.protect (fun () ->
                                 ignore
                                   (Eio.Time.with_timeout clock 1.5 (fun () ->
                                        while !in_last > 0 do
                                          Eio.Condition.await_no_mutex last_done
                                        done;
                                        Ok ())
                                     : (unit, [ `Timeout ]) result)))
                         (fun () -> Eio.Promise.await released)
                   | exception (Eio.Cancel.Cancelled _ as e) -> raise e
                   | exception e -> Eio.Promise.resolve set_ready (Error e))
             with
             | Eio.Cancel.Cancelled _ as e ->
                 ignore (Eio.Promise.try_resolve set_ready (Error e) : bool);
                 raise e
             | e -> ignore (Eio.Promise.try_resolve set_ready (Error e) : bool)))
    then failwith "the client has ended";
    match Eio.Promise.await ready with
    | Ok flow -> (flow, release, in_last, last_done)
    | Error (Eio.Cancel.Cancelled _ as e) -> raise e
    | Error e -> failwith (message e)

  module Race = Httpc.Happy_eyeballs.Make (struct
    type nonrec 'a io = 'a io
    type nonrec scope = scope

    let return = return
    let bind = bind
    let catch = catch
    let wait = wait
    let spawn = spawn
    let timer = timer
  end)

  let ip : Eio.Net.Sockaddr.stream -> Ipaddr.t option = function
    | `Tcp (ip, _) -> Some (Ipaddr.of_octets_exn (ip :> string))
    | `Unix _ -> None

  (* The host's addresses of one family. Eio's [getaddrinfo] asks for both
     at once: [Unix.getaddrinfo], in a thread, asks for one. An IP literal
     builds the socket address directly without any syscall or thread. *)
  let resolve ?cancelled ?waits ~host ~port family =
    match Ipaddr.of_string host with
    | Ok (Ipaddr.V4 v4) -> (
        match family with
        | `V4 -> [ `Tcp (Eio.Net.Ipaddr.of_raw (Ipaddr.V4.to_octets v4), port) ]
        | `V6 -> [])
    | Ok (Ipaddr.V6 v6) -> (
        match family with
        | `V6 -> [ `Tcp (Eio.Net.Ipaddr.of_raw (Ipaddr.V6.to_octets v6), port) ]
        | `V4 -> [])
    | Error _ ->
        let family =
          match family with `V6 -> Unix.PF_INET6 | `V4 -> Unix.PF_INET
        in
        let lookup () =
          Unix.getaddrinfo host (string_of_int port)
            [ Unix.AI_FAMILY family; Unix.AI_SOCKTYPE Unix.SOCK_STREAM ]
        in
        let run () = in_thread_cancel ?cancelled lookup in
        let addrs =
          match waits with
          | None -> run ()
          | Some waits -> (
              match
                Eio.Cancel.sub (fun c ->
                    waits := c :: !waits;
                    Fun.protect run ~finally:(fun () ->
                        waits := List.filter (fun c' -> c' != c) !waits))
              with
              | v -> v
              | exception Eio.Cancel.Cancelled _
                when Option.fold ~none:false ~some:Atomic.get cancelled ->
                  Eio.Fiber.check ();
                  []
              | exception e -> raise e)
        in
        addrs
        |> List.map (fun a ->
            Eio_unix.Net.sockaddr_of_unix_stream a.Unix.ai_addr)
        |> List.filter (fun a ->
            not (Httpc.Happy_eyeballs.is_mapped ~host (ip a)))

  (* The host's addresses, IPv6 and IPv4 in turn, a short delay apart,
     until one connects (RFC 8305). *)
  let connect_raw ~cancelled ~waits scope ~host ~port ~local_only =
    match
      Race.connect_host scope
        ~resolve:(resolve ~cancelled ~waits ~host ~port)
        ~ip ~local_only ~attempt:(connect_one scope)
        ~close:(fun (_, release, _, _) ->
          ignore (Eio.Promise.try_resolve release () : bool))
        ~message host
    with
    | Ok s -> s
    | Error m -> failwith m

  (* Stopped by the client: the fibre's own context is cancelled, which
     ends the attempts. A connection that comes all the same is given. *)
  let connect scope ~host ~port ~local_only ~on_cancel =
    let stopped = ref false and finished = ref false in
    let dns_cancelled = Atomic.make false in
    let dns_waits = ref [] in
    let stop_dns () =
      Atomic.set dns_cancelled true;
      let ws = !dns_waits in
      dns_waits := [];
      List.iter (fun c -> Eio.Cancel.cancel c Exit) ws
    in
    let stream, release, in_last, last_done =
      try
        Eio.Cancel.sub (fun ctx ->
            on_cancel (fun () ->
                if not (!finished || !stopped) then (
                  stopped := true;
                  stop_dns ();
                  Eio.Cancel.cancel ctx Exit));
            Fun.protect
              ~finally:(fun () ->
                finished := true;
                stop_dns ())
              (fun () ->
                connect_raw ~cancelled:dns_cancelled ~waits:dns_waits scope
                  ~host ~port ~local_only))
      with Eio.Cancel.Cancelled _ as e when !stopped ->
        (* Cancelled from outside too: that cancellation goes on. *)
        Eio.Fiber.check ();
        ignore e;
        failwith "the connection attempt was stopped"
    in
    let flow = (stream :> Eio.Flow.two_way_ty Eio.Resource.t) in
    {
      clock = scope.clock;
      flow;
      tcp = flow;
      stream;
      release;
      in_last;
      last_done;
      wbuf = None;
      writing = false;
      ended = false;
      closed = false;
      waits = [];
    }

  (* For SOCKS5: IPv6 addresses first, then IPv4 ones, resolved concurrently. *)
  let resolve _ host =
    let ips family = List.filter_map ip (resolve ~host ~port:0 family) in
    let v6, v4 =
      try Eio.Fiber.pair (fun () -> ips `V6) (fun () -> ips `V4) with
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e -> failwith (message e)
    in
    List.fold_left
      (fun l a -> if List.mem a l then l else l @ [ a ])
      [] (v6 @ v4)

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
      | exception
          ((Httpc.Client.Handshake_refused _ | Httpc.Client.Input_cut) as e) ->
          raise e
      | exception e -> failwith (message e)

  let write_buf_size = 65536

  let get_wbuf s =
    match s.wbuf with
    | Some b -> b
    | None ->
        let b = Cstruct.create write_buf_size in
        s.wbuf <- Some b;
        b

  (* Small writes go as one: a TLS of the runner's own, such as eio-ssl,
     makes a record of each buffer. Reusing a per-socket Cstruct avoids
     allocating a fresh Bigarray on every write. *)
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

  (* Not cancelled with the scope's switch, which would end the connection
     without TLS's close_notify, but given a second, in case the server no
     longer reads. *)
  let write_last s strings =
    incr s.in_last;
    Fun.protect
      ~finally:(fun () ->
        decr s.in_last;
        if !(s.in_last) = 0 then Eio.Condition.broadcast s.last_done)
      (fun () ->
        Eio.Cancel.protect (fun () ->
            match
              Eio.Time.with_timeout s.clock 1. (fun () -> Ok (write s strings))
            with
            | Ok () -> ()
            | Error `Timeout -> failwith "the server took nothing for a second"))

  (* Ends the output: TLS's close_notify, within a second in case the
     server no longer reads, then TCP's end. *)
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

  (* TLS's close, then TCP's, which also wakes a read in progress. The
     socket's switch may have ended already. The descriptor closes once the
     reads and writes in progress are over ([hold]). *)
  let close s =
    if not s.closed then (
      s.closed <- true;
      s.wbuf <- None;
      Eio.Cancel.protect (fun () ->
          Fun.protect
            ~finally:(fun () ->
              ignore (Eio.Promise.try_resolve s.release () : bool))
            (fun () ->
              let shutdown flow =
                try Eio.Flow.shutdown flow `All with _ -> ()
              in
              (if s.tcp != s.flow && (not s.ended) && not s.writing then
                 try with_flow s shutdown with _ -> ());
              shutdown s.tcp;
              interrupt s)))

  (* TLS on the socket, by [T]: the socket is closed if it fails. *)
  let start_tls scope s ~host ~port ~alpn =
    match
      interruptible s (fun () ->
          hold s.tcp (fun () -> T.connect scope.tls ~host ~port ~alpn s.stream))
    with
    | tls, chosen ->
        if s.closed then failwith "the connection closed"
        else ({ s with flow = tls; closed = false; waits = [] }, chosen)
    | exception e ->
        s.closed <- true;
        ignore (Eio.Promise.try_resolve s.release () : bool);
        raise e
end

module Runner = Make_runner (No_tls)
include Httpc.Client.Make (Runner)

(* ocaml-tls needs Mirage_crypto_rng's generator. *)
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

(* ocaml-tls, with the system's CA certificates, read at the first
   connection that needs them. *)
let system_tls () =
  Httpc.Client.Ocaml_tls_deferred
    (fun () ->
      match
        Httpc.Ca.authenticator ~trust_anchors:Ca_certs.trust_anchors
          ~now:(fun () -> Some (Ptime_clock.now ()))
          ()
      with
      | Ok a -> Ok a
      | Error (`Msg m) -> Error (`Msg ("the system's CA certificates: " ^ m)))

let create ?tls ?certificate ?config ?on_error ?on_event ~sw ~net ~clock () =
  seed_rng ();
  let tls = match tls with Some t -> t | None -> system_tls () in
  (* The switch does not keep a client that the program has closed. *)
  let forget = ref ignore in
  let tasks = Navette_eio_tasks.create sw in
  let c =
    create ~tls ?certificate ?config ?on_error ?on_event
      ~on_close:(fun () -> !forget ())
      ~alive:(fun () -> Navette_eio_tasks.try_fork tasks ignore)
      {
        Runner.tasks;
        net :> [ `Generic ] Eio.Net.ty Eio.Resource.t;
        clock :> float Eio.Time.clock_ty Eio.Resource.t;
        tls = ();
      }
  in
  let hook = Eio.Switch.on_release_cancellable sw (fun () -> close c) in
  (forget := fun () -> Eio.Switch.remove_hook hook);
  c
