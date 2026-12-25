module Deferred = Async_kernel.Deferred
module Ivar = Async_kernel.Ivar
module Fd = Async_unix.Fd
module Socket = Async_unix.Unix.Socket

let ( >>= ) d f = Deferred.bind d ~f

let message = function
  | Failure m -> m
  | End_of_file -> "the connection closed"
  | Unix.Unix_error (e, f, _) -> f ^ ": " ^ Unix.error_message e
  | e -> Printexc.to_string e

open Navette_async_interrupt

let rec plain_read fd ~is_closed buf ~off ~len =
  if is_closed () then Deferred.return 0
  else
    match
      Fd.with_file_descr ~nonblocking:true fd (fun ufd ->
          Bigstring_unix.read_assume_fd_is_nonblocking ufd ~pos:off ~len buf)
    with
    | `Already_closed -> Deferred.return 0
    | `Error e ->
        if is_closed () then Deferred.return 0 else failwith (message e)
    | `Ok r -> (
        let module R = Core_unix.Syscall_result.Int in
        if R.is_ok r then Deferred.return (R.ok_exn r)
        else
          match R.error_exn r with
          | EAGAIN | EWOULDBLOCK | EINTR -> (
              Fd.ready_to fd `Read >>= function
              | `Ready -> plain_read fd ~is_closed buf ~off ~len
              | `Closed -> Deferred.return 0
              | `Bad_fd ->
                  if is_closed () then Deferred.return 0
                  else failwith "read: bad file descriptor")
          | e ->
              if is_closed () then Deferred.return 0
              else failwith ("read: " ^ Unix.error_message e))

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

let close_fd fd =
  Deferred.don't_wait_for
    (Deferred.ignore_m
       (Async_kernel.Monitor.try_with (fun () ->
            Fd.close
              ~file_descriptor_handling:
                (Close_file_descriptor Do_not_shutdown_socket) fd)))

module Runner = struct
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
  let now () = Mtime.Span.to_float_ns (Mtime_clock.elapsed ()) *. 1e-9
  let yield = Async_kernel.Async_kernel_scheduler.yield

  type scope = unit

  (* As httpc's: out of the interrupts of the handler that starts them. *)
  let spawn () f = outside (fun () -> Deferred.don't_wait_for (f ()))

  let timer () d f =
    if not (d < 1e9) then ignore
    else
      let event =
        outside (fun () ->
            Async_kernel.Clock_ns.Event.run_after
              (Core.Time_ns.Span.of_sec (Float.max 0. d))
              f ())
      in
      fun () -> Async_kernel.Clock_ns.Event.abort_if_possible event ()

  let with_timeout () d f = with_timeout ~timer:(timer ()) d f

  type socket = { fd : Fd.t; mutable closed : bool }

  let of_fd fd =
    ignore
      (Fd.with_file_descr fd (fun ufd ->
           try Unix.setsockopt ufd Unix.TCP_NODELAY true
           with Unix.Unix_error _ -> ()));
    { fd; closed = false }

  let read s buf ~off ~len =
    if s.closed then return 0
    else plain_read s.fd ~is_closed:(fun () -> s.closed) buf ~off ~len

  let write s strings =
    let rec go = function
      | [] -> return ()
      | x :: rest -> plain_write s.fd x 0 >>= fun () -> go rest
    in
    match strings with
    | [] -> return ()
    | [ x ] -> plain_write s.fd x 0
    | _ ->
        let total = List.fold_left (fun n x -> n + String.length x) 0 strings in
        if total <= 65536 then plain_write s.fd (String.concat "" strings) 0
        else go strings

  let write_iovecs s iovecs = plain_write_iovecs s.fd iovecs
  let write_last = write

  let shutdown_write s =
    if not s.closed then shutdown_fd ~how:Unix.SHUTDOWN_SEND s.fd;
    return ()

  let close s =
    if not s.closed then (
      s.closed <- true;
      shutdown_fd s.fd;
      close_fd s.fd)
end

module S = Httpd.Server.Make (Runner)

type 'a io = 'a Deferred.t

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

type t = {
  server : S.t;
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

let socket_key : Async_unix.Fd.t Httpd.Server.Context.key =
  Httpd.Server.Context.key ()

let socket (req : request) = Httpd.Server.Context.find socket_key req.context
let context_of fd = Httpd.Server.Context.(add socket_key fd empty)

let create ?tls ?config ?(on_error = default_on_error) ?on_refused ?refusal_page
    ?current_config ?on_connection ?on_response ?pool handler =
  if tls <> None then seed_rng ();
  let server =
    S.create ?tls ?config ~on_error ?on_refused ?refusal_page ?current_config
      ?on_connection ?on_response ?pool () handler
  in
  {
    server;
    on_error;
    stops = [];
    next_stop = 0;
    draining = false;
    closed = false;
  }

let serve_next ?next ?peer t fd =
  S.serve ?next ?peer ~context:(context_of fd) t.server (Runner.of_fd fd)

let serve ?peer t fd = serve_next ?peer t fd

let listen t sock =
  if t.closed || t.draining then Deferred.return ()
  else
    let stop_ivar = Ivar.create () in
    let interrupt = Ivar.read stop_ivar in
    let unregister =
      register_stop t (fun () -> Ivar.fill_if_empty stop_ivar ())
    in
    protect
      (fun () ->
        let stopped () = t.closed || t.draining || Ivar.is_full stop_ivar in
        let rec loop () =
          if stopped () then Deferred.return ()
          else
            (* Only the wait for a connection is under [catch]: the rest of
               the loop, called from there, would keep its monitor, and
               memory, for each connection. *)
            accept () >>= function
            | `Accepted (fd, peer) ->
                if stopped () then (
                  close_fd fd;
                  Deferred.return ())
                else
                  (* The next one once this one has its place. *)
                  let admitted = Ivar.create () in
                  let release_admit () = Ivar.fill_if_empty admitted () in
                  Deferred.don't_wait_for
                    (outside (fun () ->
                         protect
                           (fun () -> serve_next ~next:release_admit ~peer t fd)
                           ~finally:release_admit));
                  Ivar.read admitted >>= loop
            | `Again -> loop ()
            | `Later ->
                Async_kernel.Clock_ns.after (Core.Time_ns.Span.of_sec 0.05)
                >>= loop
            | `Stop -> Deferred.return ()
        and accept () =
          catch
            (fun () ->
              Socket.accept_interruptible sock ~interrupt >>= function
              | `Socket_closed | `Interrupted -> Deferred.return `Stop
              | `Ok (client, address) ->
                  Deferred.return
                    (`Accepted
                       (Socket.fd client, Socket.Address.to_sockaddr address)))
            (function
              | Unix.Unix_error
                  ( (ECONNABORTED | ECONNRESET | EINTR | EAGAIN | EWOULDBLOCK),
                    _,
                    _ ) ->
                  Deferred.return `Again
              | Unix.Unix_error ((EBADF | EINVAL | ENOTSOCK), _, _) ->
                  (* The listening socket is no longer one. *)
                  Deferred.return `Stop
              | Unix.Unix_error _ as e ->
                  (* The system's or the network's, not the socket's, so it
                     may pass: no descriptor or memory left, or an error of
                     the new connection, which accept gives on Linux. *)
                  report t e;
                  Deferred.return `Later
              | e ->
                  if not (stopped ()) then report t e;
                  Deferred.return `Stop)
        in
        loop ())
      ~finally:unregister
