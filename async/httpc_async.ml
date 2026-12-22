module Deferred = Async_kernel.Deferred
module Ivar = Async_kernel.Ivar
module Fd = Async_unix.Fd

let ( >>= ) d f = Deferred.bind d ~f

type flow = {
  read : Bigstringaf.t -> off:int -> len:int -> int Deferred.t;
  write : string -> unit Deferred.t;
  write_bigstring : Bigstringaf.t -> off:int -> len:int -> unit Deferred.t;
  finish : unit -> unit Deferred.t;
  shutdown : unit -> unit;
}

module type TLS = sig
  type config

  val connect :
    config ->
    host:string ->
    port:int ->
    alpn:string list ->
    Fd.t ->
    (flow * string option) Deferred.t
end

module No_tls = struct
  type config = unit

  let connect () ~host:_ ~port:_ ~alpn:_ _ =
    failwith "Httpc_async has no TLS of its own: use Ocaml_tls"
end

let message = function
  | Failure m -> m
  | End_of_file -> "the connection closed"
  | Unix.Unix_error (e, f, _) -> f ^ ": " ^ Unix.error_message e
  | e -> Printexc.to_string e

let catch f h =
  Deferred.bind (Async_kernel.Monitor.try_with ~extract_exn:true f) ~f:(function
    | Ok v -> Deferred.return v
    | Error e -> h e)

(* Interrupts. Async cannot cancel a deferred: [with_interrupt] runs its
   function in an execution context that carries an interrupt context,
   and every wait of the runner started in that context (and in the
   continuations bound in it) registers there, so that the interrupt can
   stop it. Background tasks and timers run without it: they serve other
   requests too. *)

type context = {
  mutable fired : bool;  (** Its interrupt is determined. *)
  waits : (int, context -> unit) Hashtbl.t;
      (** The waits in progress under it, nested contexts included, with
          the function that stops each. *)
  cleanups : (int, unit -> unit) Hashtbl.t;
      (** Finalizers registered by [protect] under this context. *)
  stopped : unit Ivar.t;
      (** A wait was stopped: the result is [`Interrupted]. *)
  parent : context option;
}

let key : context Core.Type_equal.Id.t =
  Core.Type_equal.Id.create ~name:"Httpc_async interrupt" (fun _ ->
      Core.Sexp.Atom "<interrupt>")

let current () = Async_kernel.Async_kernel_scheduler.find_local key
let outside f = Async_kernel.Async_kernel_scheduler.with_local key None ~f

let run_cleanups ctx =
  let fs = Hashtbl.fold (fun _ f l -> f :: l) ctx.cleanups [] in
  Hashtbl.clear ctx.cleanups;
  List.iter (fun f -> try f () with _ -> ()) fs

let fire ctx =
  ctx.fired <- true;
  let stops = Hashtbl.fold (fun _ stop l -> stop :: l) ctx.waits [] in
  List.iter (fun stop -> stop ctx) stops

let with_interrupt ~interrupt f =
  let ctx =
    {
      fired = false;
      waits = Hashtbl.create 1;
      cleanups = Hashtbl.create 1;
      stopped = Ivar.create ();
      parent = current ();
    }
  in
  let result =
    Async_kernel.Monitor.try_with ~extract_exn:true (fun () ->
        Async_kernel.Async_kernel_scheduler.with_local key (Some ctx) ~f)
  in
  Deferred.upon
    (Deferred.choose
       [
         Deferred.choice interrupt (fun () -> true);
         Deferred.choice result (fun _ -> false);
       ])
    (fun fired -> if fired then fire ctx);
  (* [choose] takes the first of the determined: a [with_interrupt] nested
     in this one may be determined in the same cycle, with [`Interrupted]
     too. *)
  Deferred.choose
    [
      Deferred.choice (Ivar.read ctx.stopped) (fun () -> `Interrupted);
      Deferred.choice result (function Ok v -> `Ok v | Error e -> raise e);
    ]

let next_wait = ref 0

(* A wait under interrupt contexts: [chain] is its own and those around
   it, innermost first. Once [k] has given the result, the wait cannot be
   stopped; once stopped, [k] does nothing. *)
let wait_under chain register =
  let result = Ivar.create () in
  let state = ref `Pending in
  incr next_wait;
  let id = !next_wait in
  let forget () = List.iter (fun c -> Hashtbl.remove c.waits id) chain in
  let undo =
    register (fun v ->
        if !state = `Pending then (
          state := `Done;
          forget ();
          Ivar.fill_if_empty result v))
  in
  (* Stopped by the interrupt of [upto]: the contexts from the wait's own
     to [upto] end with [`Interrupted]. *)
  let stop upto =
    if !state = `Pending then (
      state := `Stopped;
      forget ();
      undo ();
      let rec signal = function
        | [] -> ()
        | c :: rest ->
            Ivar.fill_if_empty c.stopped ();
            run_cleanups c;
            if c != upto then signal rest
      in
      signal chain)
  in
  (if !state = `Pending then
     (* A wait that starts once an interrupt is determined stops at
        once. *)
     match List.rev (List.filter (fun c -> c.fired) chain) with
     | upto :: _ -> stop upto
     | [] -> List.iter (fun c -> Hashtbl.replace c.waits id stop) chain);
  Ivar.read result

let chain_of ctx =
  let rec go c = c :: (match c.parent with Some p -> go p | None -> []) in
  go ctx

let wait register =
  match current () with
  | None ->
      Deferred.create (fun result ->
          ignore (register (Ivar.fill_if_empty result) : unit -> unit))
  | Some ctx -> wait_under (chain_of ctx) register

let protect f ~finally =
  let once = ref false in
  let chain = match current () with None -> [] | Some ctx -> chain_of ctx in
  incr next_wait;
  let id = !next_wait in
  let run_finally () =
    if not !once then (
      once := true;
      List.iter (fun c -> Hashtbl.remove c.cleanups id) chain;
      finally ())
  in
  List.iter (fun c -> Hashtbl.replace c.cleanups id run_finally) chain;
  Async_kernel.Monitor.try_with ~extract_exn:true f >>= fun res ->
  run_finally ();
  match res with Ok v -> Deferred.return v | Error e -> raise e

(* The socket's own flow, without TLS. The file descriptor is
   non-blocking: a read or a write that would block waits for the
   socket to be ready. *)
let rec plain_read fd buf ~off ~len =
  match
    Fd.with_file_descr ~nonblocking:true fd (fun ufd ->
        Bigstring_unix.read_assume_fd_is_nonblocking ufd ~pos:off ~len buf)
  with
  | `Already_closed -> Deferred.return 0
  | `Error e -> failwith (message e)
  | `Ok r -> (
      let module R = Core_unix.Syscall_result.Int in
      if R.is_ok r then Deferred.return (R.ok_exn r)
      else
        match R.error_exn r with
        | EAGAIN | EWOULDBLOCK | EINTR -> (
            Fd.ready_to fd `Read >>= function
            | `Ready -> plain_read fd buf ~off ~len
            | `Closed -> Deferred.return 0
            | `Bad_fd -> failwith "read: bad file descriptor")
        | e -> failwith ("read: " ^ Unix.error_message e))

let rec plain_write fd s off =
  if off >= String.length s then Deferred.return ()
  else
    match
      Fd.with_file_descr ~nonblocking:true fd (fun ufd ->
          Unix.single_write_substring ufd s off (String.length s - off))
    with
    | `Ok n ->
        if n = 0 then failwith "the connection closed"
        else plain_write fd s (off + n)
    | `Already_closed -> failwith "the connection closed"
    | `Error (Unix.Unix_error ((EAGAIN | EWOULDBLOCK | EINTR), _, _)) -> (
        Fd.ready_to fd `Write >>= function
        | `Ready -> plain_write fd s off
        | `Closed -> failwith "the connection closed"
        | `Bad_fd -> failwith "write: bad file descriptor")
    | `Error e -> failwith (message e)

let rec plain_write_bigstring fd buf off len =
  if len <= 0 then Deferred.return ()
  else
    match
      Fd.with_file_descr ~nonblocking:true fd (fun ufd ->
          Bigstring_unix.write_assume_fd_is_nonblocking ufd ~pos:off ~len buf)
    with
    | `Ok n ->
        if n = 0 then failwith "the connection closed"
        else if n >= len then Deferred.return ()
        else plain_write_bigstring fd buf (off + n) (len - n)
    | `Already_closed -> failwith "the connection closed"
    | `Error (Unix.Unix_error ((EAGAIN | EWOULDBLOCK | EINTR), _, _)) -> (
        Fd.ready_to fd `Write >>= function
        | `Ready -> plain_write_bigstring fd buf off len
        | `Closed -> failwith "the connection closed"
        | `Bad_fd -> failwith "write: bad file descriptor")
    | `Error e -> failwith (message e)

let max_iovecs = max 1 (min 64 (Lazy.force Core_unix.IOVec.max_iovecs))

let rec drop_iovecs n = function
  | [] -> []
  | ({ Navette_wire.Httpun.IOVec.buffer; off; len } as v) :: rest ->
      if n <= 0 then v :: rest
      else if n >= len then drop_iovecs (n - len) rest
      else
        { Navette_wire.Httpun.IOVec.buffer; off = off + n; len = len - n }
        :: rest

let rec plain_write_iovecs fd iovecs =
  let rec collect acc count total = function
    | [] -> (List.rev acc, count, total, [])
    | { Navette_wire.Httpun.IOVec.len = 0; _ } :: rest ->
        collect acc count total rest
    | ({ Navette_wire.Httpun.IOVec.len; _ } as v) :: rest as all ->
        if count >= max_iovecs then (List.rev acc, count, total, all)
        else collect (v :: acc) (count + 1) (total + len) rest
  in
  match collect [] 0 0 iovecs with
  | [], _, _, _ -> Deferred.return ()
  | [ { Navette_wire.Httpun.IOVec.buffer; off; len } ], _, _, [] ->
      plain_write_bigstring fd buffer off len
  | chunk, count, chunk_bytes, tail ->
      let arr =
        Array.of_list
          (List.map
             (fun { Navette_wire.Httpun.IOVec.buffer; off; len } ->
               Core_unix.IOVec.of_bigstring ~pos:off ~len buffer)
             chunk)
      in
      let rec writev_chunk () =
        match
          Fd.with_file_descr ~nonblocking:true fd (fun ufd ->
              Bigstring_unix.writev_assume_fd_is_nonblocking ufd ~count arr)
        with
        | `Ok n ->
            if n = 0 then failwith "the connection closed"
            else if n >= chunk_bytes then
              match tail with
              | [] -> Deferred.return ()
              | _ -> plain_write_iovecs fd tail
            else plain_write_iovecs fd (drop_iovecs n iovecs)
        | `Already_closed -> failwith "the connection closed"
        | `Error (Unix.Unix_error ((EAGAIN | EWOULDBLOCK | EINTR), _, _)) -> (
            Fd.ready_to fd `Write >>= function
            | `Ready -> writev_chunk ()
            | `Closed -> failwith "the connection closed"
            | `Bad_fd -> failwith "write: bad file descriptor")
        | `Error e -> failwith (message e)
      in
      writev_chunk ()

let shutdown_fd ?(how = Unix.SHUTDOWN_ALL) fd =
  ignore
    (Fd.with_file_descr fd (fun ufd ->
         try Unix.shutdown ufd how with Unix.Unix_error _ -> ()));
  ()

let plain fd =
  {
    read = plain_read fd;
    write = (fun s -> plain_write fd s 0);
    write_bigstring = (fun b ~off ~len -> plain_write_bigstring fd b off len);
    finish = Deferred.return;
    shutdown = (fun () -> shutdown_fd fd);
  }

(* Closing wakes a read or a write that waits for the socket. *)
let close_fd fd =
  Deferred.don't_wait_for
    (Deferred.ignore_m
       (Async_kernel.Monitor.try_with (fun () ->
            Fd.close
              ~file_descriptor_handling:
                (Close_file_descriptor Do_not_shutdown_socket) fd)))

module Make_runner (T : TLS) = struct
  type 'a io = 'a Deferred.t

  let return = Deferred.return
  let bind d f = Deferred.bind d ~f
  let fail = raise
  let catch = catch

  (* Nothing is cancelled with Async: a wait that an interrupt stops never
     ends, and no handler sees it. *)
  let catch_all = catch
  let protect = protect
  let wait = wait

  (* A monotonic clock: setting the system's clock moves no deadline. *)
  let now () = Mtime.Span.to_float_ns (Mtime_clock.elapsed ()) *. 1e-9
  let yield = Async_kernel.Async_kernel_scheduler.yield

  type scope = { tls : T.config }

  (* Background tasks and timers serve every request: they run outside
     the interrupt context of the request that starts them. *)
  let spawn _ f = outside (fun () -> Deferred.don't_wait_for (f ()))

  let timer _ d f =
    (* Beyond Time_ns's range, or infinite: never. *)
    if not (d < 1e9) then ignore
    else
      let event =
        outside (fun () ->
            Async_kernel.Clock_ns.Event.run_after
              (Core.Time_ns.Span.of_sec (Float.max 0. d))
              f ())
      in
      fun () -> Async_kernel.Clock_ns.Event.abort_if_possible event ()

  let with_timeout scope d f =
    let stop = Ivar.create () in
    let cancel_timer = timer scope d (fun () -> Ivar.fill_if_empty stop ()) in
    (* [f]'s failure as a value: raised only if it comes before the timeout,
       it would otherwise reach the caller's monitor once it is gone. *)
    let work =
      with_interrupt ~interrupt:(Ivar.read stop) (fun () ->
          Async_kernel.Monitor.try_with ~extract_exn:true f)
    in
    Deferred.bind
      (Deferred.choose
         [
           Deferred.choice work (function
             | `Ok (Ok v) -> `Ok v
             | `Ok (Error e) -> raise e
             | `Interrupted -> `Timeout);
           Deferred.choice (Ivar.read stop) (fun () -> `Timeout);
         ])
      ~f:(fun res ->
        cancel_timer ();
        Ivar.fill_if_empty stop ();
        Deferred.return res)

  type socket = {
    fd : Fd.t;
    flow : flow;
    plain : bool;
    mutable wbuf : Bigstringaf.t option;
    mutable ended : bool; (* The output, by [shutdown_write]. *)
    mutable closed : bool;
  }

  let write_buf_size = 65536

  let get_wbuf s =
    match s.wbuf with
    | Some b -> b
    | None ->
        let b = Bigstringaf.create write_buf_size in
        s.wbuf <- Some b;
        b

  (* A non-blocking connect, which [stop] interrupts. Requests are written
     whole: Nagle's algorithm would only hold back the next one, or an
     HTTP/2 frame, until the server acknowledges the last. *)
  let connect_one addr ~stop =
    let fd =
      Fd.create (Socket `Active)
        (Unix.socket ~cloexec:true
           (Unix.domain_of_sockaddr addr)
           Unix.SOCK_STREAM 0)
        (Core.Info.of_string "Httpc_async")
    in
    let connected () =
      ignore
        (Fd.with_file_descr fd (fun ufd ->
             try Unix.setsockopt ufd Unix.TCP_NODELAY true
             with Unix.Unix_error _ -> ()));
      return fd
    in
    let failed e =
      close_fd fd;
      raise e
    in
    match
      Fd.with_file_descr ~nonblocking:true fd (fun ufd -> Unix.connect ufd addr)
    with
    | `Ok () -> connected ()
    | `Already_closed -> failed (Failure "connect: closed")
    | `Error (Unix.Unix_error ((EINPROGRESS | EINTR | EAGAIN), _, _)) -> (
        Fd.interruptible_ready_to fd `Write ~interrupt:stop >>= function
        | `Ready -> (
            match Fd.with_file_descr fd Unix.getsockopt_error with
            | `Ok None -> connected ()
            | `Ok (Some e) -> failed (Unix.Unix_error (e, "connect", ""))
            | `Error e -> failed e
            | `Already_closed -> failed (Failure "connect: closed"))
        | `Interrupted -> failed (Failure "cancelled")
        | `Closed | `Bad_fd -> failed (Failure "connect: closed"))
    | `Error e -> failed e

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

  let attempt addr ~on_cancel =
    let stop = Ivar.create () in
    on_cancel (fun () -> Ivar.fill_if_empty stop ());
    connect_one addr ~stop:(Ivar.read stop)

  (* The host's addresses, IPv6 and IPv4 in turn, a short delay apart,
     until one connects (RFC 8305). Async resolves names in a thread. *)
  let ip = function
    | Unix.ADDR_INET (a, _) -> Some (Ipaddr_unix.of_inet_addr a)
    | Unix.ADDR_UNIX _ -> None

  (* The host's addresses of one family. *)
  let resolve ~host ~port family =
    let family =
      match family with `V6 -> Unix.PF_INET6 | `V4 -> Unix.PF_INET
    in
    Async_unix.Unix.Addr_info.get ~service:(string_of_int port) ~host
      [ AI_FAMILY family; AI_SOCKTYPE SOCK_STREAM ]
    >>= fun addresses ->
    return
      (List.map (fun (a : Async_unix.Unix.Addr_info.t) -> a.ai_addr) addresses)

  let connect_raw scope ~host ~port ~local_only =
    Race.connect_host scope ~resolve:(resolve ~host ~port) ~ip ~local_only
      ~attempt ~close:close_fd ~message host
    >>= function
    | Ok fd -> return fd
    | Error m -> failwith m

  (* Stopped by the client: an interrupt, which ends the attempts. A
     connection that comes all the same is closed. *)
  let connect scope ~host ~port ~local_only ~on_cancel =
    let stop = Ivar.create () and attempt = ref None in
    on_cancel (fun () -> Ivar.fill_if_empty stop ());
    with_interrupt ~interrupt:(Ivar.read stop) (fun () ->
        let d = connect_raw scope ~host ~port ~local_only in
        attempt := Some d;
        d)
    >>= function
    | `Ok fd ->
        return
          {
            fd;
            flow = plain fd;
            plain = true;
            wbuf = None;
            ended = false;
            closed = false;
          }
    | `Interrupted ->
        Option.iter (fun d -> Deferred.upon d close_fd) !attempt;
        failwith "the connection attempt was stopped"

  (* For SOCKS5: IPv6 addresses first, then IPv4 ones, resolved concurrently. *)
  let resolve _ host =
    let ips family =
      Deferred.map (resolve ~host ~port:0 family) ~f:(List.filter_map ip)
    in
    catch
      (fun () ->
        let d6 = ips `V6 and d4 = ips `V4 in
        d6 >>= fun v6 ->
        d4 >>= fun v4 ->
        return
          (List.fold_left
             (fun l a -> if List.mem a l then l else l @ [ a ])
             [] (v6 @ v4)))
      (fun e -> failwith (message e))

  (* TLS on the socket, by [T]: the socket is closed if it fails. *)
  let start_tls { tls } s ~host ~port ~alpn =
    catch
      (fun () ->
        T.connect tls ~host ~port ~alpn s.fd >>= fun (flow, chosen) ->
        if s.closed then failwith "the connection closed"
        else return ({ s with flow; plain = false; closed = false }, chosen))
      (fun e ->
        if not s.closed then (
          s.closed <- true;
          close_fd s.fd);
        raise e)

  (* The plain flow fails with [Failure] only, and returns 0 once
     closed: it needs no monitor of its own. *)
  let read s buf ~off ~len =
    if s.closed then return 0
    else if s.plain then s.flow.read buf ~off ~len
    else
      catch
        (fun () -> s.flow.read buf ~off ~len)
        (function
          | End_of_file -> return 0
          | _ when s.closed -> return 0
          | (Httpc.Client.Handshake_refused _ | Httpc.Client.Input_cut) as e ->
              raise e
          | e -> failwith (message e))

  (* Small writes go as one: a TLS of the runner's own makes a record of
     each write. *)
  let write s strings =
    let rec go = function
      | [] -> return ()
      | x :: rest -> s.flow.write x >>= fun () -> go rest
    in
    let write () =
      match strings with
      | [] -> return ()
      | [ x ] -> s.flow.write x
      | _ ->
          let total =
            List.fold_left (fun n x -> n + String.length x) 0 strings
          in
          if total <= 65536 then s.flow.write (String.concat "" strings)
          else go strings
    in
    if s.plain then write () else catch write (fun e -> failwith (message e))

  let write_iovecs s iovecs =
    if s.plain then plain_write_iovecs s.fd iovecs
    else
      let write () =
        match iovecs with
        | [] -> return ()
        | [ { Navette_wire.Httpun.IOVec.buffer; off; len } ] ->
            if len = 0 then return ()
            else s.flow.write_bigstring buffer ~off ~len
        | _ ->
            let total =
              List.fold_left
                (fun n { Navette_wire.Httpun.IOVec.len; _ } -> n + len)
                0 iovecs
            in
            if total = 0 then return ()
            else if total <= write_buf_size then (
              let wbuf = get_wbuf s in
              let pos = ref 0 in
              List.iter
                (fun { Navette_wire.Httpun.IOVec.buffer; off; len } ->
                  if len > 0 then (
                    Bigstringaf.blit buffer ~src_off:off wbuf ~dst_off:!pos ~len;
                    pos := !pos + len))
                iovecs;
              s.flow.write_bigstring wbuf ~off:0 ~len:!pos)
            else
              let rec go = function
                | [] -> return ()
                | { Navette_wire.Httpun.IOVec.buffer; off; len } :: rest ->
                    if len = 0 then go rest
                    else
                      s.flow.write_bigstring buffer ~off ~len >>= fun () ->
                      go rest
              in
              go iovecs
      in
      catch write (fun e -> failwith (message e))

  let write_last = write

  (* Ends the output: TLS's close_notify, within a second in case the
     server no longer reads, then TCP's end. *)
  let shutdown_write s =
    if s.closed || s.ended then return ()
    else (
      s.ended <- true;
      (if s.plain then return ()
       else
         Deferred.ignore_m
           (Async_kernel.Clock_ns.with_timeout
              (Core.Time_ns.Span.of_sec 1.)
              (catch s.flow.finish (fun _ -> return ()))))
      >>= fun () ->
      shutdown_fd ~how:Unix.SHUTDOWN_SEND s.fd;
      return ())

  (* TLS's close, then TCP's, which also wakes a read in progress. *)
  let close s =
    if not s.closed then (
      s.closed <- true;
      (if not s.ended then try s.flow.shutdown () with _ -> ());
      shutdown_fd s.fd;
      close_fd s.fd)
end

module Runner = Make_runner (No_tls)
include Httpc.Client.Make (Runner)

(* ocaml-tls needs Mirage_crypto_rng's generator. *)
let seed_rng =
  let state = Atomic.make 0 in
  fun () ->
    let rec loop () =
      match Atomic.get state with
      | 2 -> ()
      | 0 ->
          if Atomic.compare_and_set state 0 1 then (
            match
              match Mirage_crypto_rng.generate 1 with
              | _ -> ()
              | exception _ -> Mirage_crypto_rng_unix.use_default ()
            with
            | () -> Atomic.set state 2
            | exception e ->
                Atomic.set state 0;
                raise e)
          else loop ()
      | _ -> loop ()
    in
    loop ()

(* ocaml-tls, with the system's CA certificates. *)
let system_tls () =
  match Ca_certs.authenticator () with
  | Ok a -> Httpc.Client.Ocaml_tls a
  | Error (`Msg m) ->
      failwith ("Httpc_async: the system's CA certificates: " ^ m)

let create ?tls ?certificate ?config () =
  seed_rng ();
  let tls = match tls with Some t -> t | None -> system_tls () in
  create ~tls ?certificate ?config { Runner.tls = () }
