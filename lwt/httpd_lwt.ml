type flow = {
  read : Bigstringaf.t -> off:int -> len:int -> int Lwt.t;
  write : string -> unit Lwt.t;
  write_bigstring : Bigstringaf.t -> off:int -> len:int -> unit Lwt.t;
  finish : unit -> unit Lwt.t;
  shutdown : unit -> unit;
}

let message = function
  | Failure m -> m
  | End_of_file -> "the connection closed"
  | Unix.Unix_error (e, f, _) -> f ^ ": " ^ Unix.error_message e
  | e -> Printexc.to_string e

let plain fd =
  let rec write s off =
    if off >= String.length s then Lwt.return ()
    else
      Lwt.bind
        (Lwt_unix.write_string fd s off (String.length s - off))
        (fun n ->
          if n = 0 then Lwt.fail (Failure "the connection closed")
          else write s (off + n))
  in
  let rec write_bigstring b off len =
    if len <= 0 then Lwt.return ()
    else
      Lwt.bind (Lwt_bytes.write fd b off len) (fun n ->
          if n = 0 then Lwt.fail (Failure "the connection closed")
          else write_bigstring b (off + n) (len - n))
  in
  {
    read = (fun buf ~off ~len -> Lwt_bytes.read fd buf off len);
    write = (fun s -> write s 0);
    write_bigstring = (fun b ~off ~len -> write_bigstring b off len);
    finish = Lwt.return;
    shutdown =
      (fun () ->
        try Lwt_unix.shutdown fd Unix.SHUTDOWN_ALL
        with Unix.Unix_error _ -> ());
  }

let close_fd fd =
  Lwt.async (fun () ->
      Lwt.catch (fun () -> Lwt_unix.close fd) (fun _ -> Lwt.return ()))

module Runner = struct
  type 'a io = 'a Lwt.t

  let return = Lwt.return
  let bind = Lwt.bind
  let fail = Lwt.fail

  let catch f h =
    Lwt.catch f (function Lwt.Canceled as e -> Lwt.fail e | e -> h e)

  (* Nobody cancels a background task: a [Lwt.Canceled] there comes from a
     promise that the caller's function waited for. It would go to
     [Lwt.async_exception_hook], which ends the program. *)
  let catch_all = Lwt.catch

  let protect f ~finally =
    Lwt.finalize f (fun () ->
        finally ();
        Lwt.return ())

  let wait register =
    let p, r = Lwt.task () in
    let undo =
      register (fun v -> if Lwt.is_sleeping p then Lwt.wakeup_later r v)
    in
    if Lwt.is_sleeping p then Lwt.on_cancel p undo;
    p

  let now () = Mtime.Span.to_float_ns (Mtime_clock.elapsed ()) *. 1e-9
  let yield = Lwt.pause

  type scope = unit

  let spawn () f = Lwt.async f

  let timer () d f =
    if not (Float.is_finite d) then ignore
    else
      let p = Lwt_unix.sleep (Float.max 0. d) in
      Lwt.on_success p f;
      fun () -> Lwt.cancel p

  let with_timeout () d f =
    let timer = Lwt_unix.sleep d in
    let work = Lwt.apply f () in
    Lwt.finalize
      (fun () ->
        Lwt.pick
          [ Lwt.map (fun v -> `Ok v) work; Lwt.map (fun () -> `Timeout) timer ])
      (fun () ->
        Lwt.cancel timer;
        Lwt.cancel work;
        Lwt.return ())

  type socket = {
    fd : Lwt_unix.file_descr;
    flow : flow;
    mutable wbuf : Bigstringaf.t option;
    mutable active : int;
    mutable writing : bool;
    mutable ended : bool; (* The output, by [shutdown_write]. *)
    mutable closed : bool;
    mutable fd_closed : bool;
    mutable next_wait : int;
    mutable waiters : (int * (unit -> unit)) list;
  }

  let maybe_close_fd s =
    if s.closed && s.active = 0 && not s.fd_closed then (
      s.fd_closed <- true;
      close_fd s.fd)

  let with_active s f =
    s.active <- s.active + 1;
    let p = Lwt.apply f () in
    let id = s.next_wait in
    s.next_wait <- id + 1;
    if Sys.win32 then s.waiters <- (id, fun () -> Lwt.cancel p) :: s.waiters;
    Lwt.finalize
      (fun () -> p)
      (fun () ->
        if Sys.win32 then
          s.waiters <- List.filter (fun (k, _) -> k <> id) s.waiters;
        s.active <- s.active - 1;
        maybe_close_fd s;
        Lwt.return ())

  let socket_key : Lwt_unix.file_descr Httpd.Server.Context.key =
    Httpd.Server.Context.key ()

  let of_fd ?flow fd =
    (try Lwt_unix.set_blocking fd false with Unix.Unix_error _ -> ());
    (try Lwt_unix.setsockopt fd Unix.TCP_NODELAY true
     with Unix.Unix_error _ -> ());
    let flow = match flow with Some f -> f | None -> plain fd in
    {
      fd;
      flow;
      wbuf = None;
      active = 0;
      writing = false;
      ended = false;
      closed = false;
      fd_closed = false;
      next_wait = 0;
      waiters = [];
    }

  let write_buf_size = 65536

  let get_wbuf s =
    match s.wbuf with
    | Some b -> b
    | None ->
        let b = Bigstringaf.create write_buf_size in
        s.wbuf <- Some b;
        b

  let read s buf ~off ~len =
    if s.closed then Lwt.return 0
    else
      with_active s (fun () ->
          Lwt.catch
            (fun () -> s.flow.read buf ~off ~len)
            (function
              | Lwt.Canceled when Sys.win32 && s.closed -> Lwt.return 0
              | Lwt.Canceled as e -> Lwt.fail e
              | End_of_file -> Lwt.return 0
              | _ when s.closed -> Lwt.return 0
              | e -> Lwt.fail (Failure (message e))))

  let write s strings =
    if s.closed then Lwt.fail (Failure "the connection closed")
    else
      with_active s (fun () ->
          s.writing <- true;
          Lwt.finalize
            (fun () ->
              let rec go = function
                | [] -> Lwt.return ()
                | _ when s.closed -> Lwt.fail (Failure "the connection closed")
                | x :: rest -> Lwt.bind (s.flow.write x) (fun () -> go rest)
              in
              Lwt.catch
                (fun () ->
                  match strings with
                  | [] -> Lwt.return ()
                  | [ x ] -> s.flow.write x
                  | _ ->
                      let total =
                        List.fold_left
                          (fun n x -> n + String.length x)
                          0 strings
                      in
                      if total <= 65536 then
                        s.flow.write (String.concat "" strings)
                      else go strings)
                (function
                  | Lwt.Canceled when Sys.win32 && s.closed ->
                      Lwt.fail (Failure "the connection closed")
                  | Lwt.Canceled as e -> Lwt.fail e
                  | e -> Lwt.fail (Failure (message e))))
            (fun () ->
              s.writing <- false;
              Lwt.return ()))

  let write_iovecs s iovecs =
    if s.closed then Lwt.fail (Failure "the connection closed")
    else
      with_active s (fun () ->
          s.writing <- true;
          Lwt.finalize
            (fun () ->
              Lwt.catch
                (fun () ->
                  match iovecs with
                  | [] -> Lwt.return ()
                  | [ { Navette_wire.Httpun.IOVec.buffer; off; len } ] ->
                      if len = 0 then Lwt.return ()
                      else s.flow.write_bigstring buffer ~off ~len
                  | _ ->
                      let total =
                        List.fold_left
                          (fun n { Navette_wire.Httpun.IOVec.len; _ } ->
                            n + len)
                          0 iovecs
                      in
                      if total = 0 then Lwt.return ()
                      else if total <= write_buf_size then (
                        let wbuf = get_wbuf s in
                        let pos = ref 0 in
                        List.iter
                          (fun { Navette_wire.Httpun.IOVec.buffer; off; len } ->
                            if len > 0 then (
                              Bigstringaf.blit buffer ~src_off:off wbuf
                                ~dst_off:!pos ~len;
                              pos := !pos + len))
                          iovecs;
                        s.flow.write_bigstring wbuf ~off:0 ~len:!pos)
                      else
                        let rec go = function
                          | [] -> Lwt.return ()
                          | _ when s.closed ->
                              Lwt.fail (Failure "the connection closed")
                          | { Navette_wire.Httpun.IOVec.buffer; off; len }
                            :: rest ->
                              if len = 0 then go rest
                              else
                                Lwt.bind
                                  (s.flow.write_bigstring buffer ~off ~len)
                                  (fun () -> go rest)
                        in
                        go iovecs)
                (function
                  | Lwt.Canceled when Sys.win32 && s.closed ->
                      Lwt.fail (Failure "the connection closed")
                  | Lwt.Canceled as e -> Lwt.fail e
                  | e -> Lwt.fail (Failure (message e))))
            (fun () ->
              s.writing <- false;
              Lwt.return ()))

  let write_last = write

  (* Ends the output: TLS's close_notify, within a second in case the
     client no longer reads, then TCP's end. *)
  let shutdown_write s =
    if s.closed || s.ended then Lwt.return ()
    else (
      s.ended <- true;
      with_active s (fun () ->
          Lwt.bind
            (Lwt.catch
               (fun () -> Lwt.pick [ s.flow.finish (); Lwt_unix.sleep 1. ])
               (fun _ -> Lwt.return ()))
            (fun () ->
              (try Lwt_unix.shutdown s.fd Unix.SHUTDOWN_SEND
               with Unix.Unix_error _ -> ());
              Lwt.return ())))

  let close s =
    if not s.closed then (
      s.closed <- true;
      (if (not s.ended) && not s.writing then
         try s.flow.shutdown () with _ -> ());
      (try Lwt_unix.shutdown s.fd Unix.SHUTDOWN_ALL
       with Unix.Unix_error _ -> ());
      if Sys.win32 then (
        let ws = s.waiters in
        s.waiters <- [];
        List.iter (fun (_, cancel) -> cancel ()) ws);
      maybe_close_fd s)
end

module S = Httpd.Server.Make (Runner)

type 'a io = 'a Lwt.t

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

let run_once f =
  let state = Atomic.make 0 in
  fun () ->
    let rec loop () =
      match Atomic.get state with
      | 2 -> ()
      | 0 ->
          if Atomic.compare_and_set state 0 1 then (
            match f () with
            | () -> Atomic.set state 2
            | exception e ->
                Atomic.set state 0;
                raise e)
          else loop ()
      | _ -> loop ()
    in
    loop ()

let ignore_sigpipe =
  run_once (fun () ->
      if not Sys.win32 then Sys.set_signal Sys.sigpipe Sys.Signal_ignore)

let seed_rng =
  run_once (fun () ->
      match Mirage_crypto_rng.generate 1 with
      | _ -> ()
      | exception _ -> Mirage_crypto_rng_unix.use_default ())

let socket (req : request) =
  Httpd.Server.Context.find Runner.socket_key req.context

let context_of fd = Httpd.Server.Context.(add Runner.socket_key fd empty)

let create ?tls ?config ?(on_error = default_on_error) ?on_refused ?refusal_page
    ?current_config ?on_connection ?on_response ?pool handler =
  ignore_sigpipe ();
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
  if t.closed || t.draining then Lwt.return ()
  else
    let stopped = ref false and cancel_accept = ref ignore in
    let stop () =
      if not !stopped then (
        stopped := true;
        !cancel_accept ())
    in
    let unregister = register_stop t stop in
    Lwt.finalize
      (fun () ->
        let rec loop () =
          if !stopped || t.closed || t.draining then Lwt.return ()
          else
            (* Only the wait for a connection is under [Lwt.catch]: the rest
               of the loop, called from there, would keep its handler, and
               memory, for each connection. *)
            Lwt.bind (accept ()) (function
              | `Accepted (fd, peer) ->
                  cancel_accept := ignore;
                  if !stopped || t.closed || t.draining then (
                    close_fd fd;
                    Lwt.return ())
                  else
                    (* The next one once this one has its place. *)
                    let admitted, admit = Lwt.task () in
                    let released = ref false in
                    let release_admit () =
                      if not !released then (
                        released := true;
                        Lwt.wakeup_later admit ())
                    in
                    Lwt.async (fun () ->
                        Lwt.finalize
                          (fun () -> serve_next ~next:release_admit ~peer t fd)
                          (fun () ->
                            release_admit ();
                            Lwt.return ()));
                    Lwt.bind admitted loop
              | `Again -> loop ()
              | `Later -> Lwt.bind (Lwt_unix.sleep 0.05) loop
              | `Stop -> Lwt.return ())
        and accept () =
          let cancelled = ref false in
          let q =
            Lwt.catch
              (fun () ->
                let p = Lwt_unix.accept ~cloexec:true sock in
                (cancel_accept := fun () -> Lwt.cancel p);
                Lwt.on_success p (fun (fd, _) -> if !cancelled then close_fd fd);
                Lwt.map (fun accepted -> `Accepted accepted) p)
              (function
                | Lwt.Canceled when !stopped -> Lwt.return `Stop
                | Lwt.Canceled as e -> Lwt.fail e
                | Unix.Unix_error
                    ( (ECONNABORTED | ECONNRESET | EINTR | EAGAIN | EWOULDBLOCK),
                      _,
                      _ ) ->
                    Lwt.return `Again
                | Unix.Unix_error ((EBADF | EINVAL | ENOTSOCK), _, _)
                | Invalid_argument _ ->
                    (* The listening socket is no longer one. *)
                    Lwt.return `Stop
                | Unix.Unix_error _ as e ->
                    (* The system's or the network's, not the socket's, so it
                       may pass: no descriptor or memory left, or an error of
                       the new connection, which accept gives on Linux. *)
                    report t e;
                    Lwt.return `Later
                | e ->
                    if not (!stopped || t.closed || t.draining) then report t e;
                    Lwt.return `Stop)
          in
          Lwt.on_cancel q (fun () -> cancelled := true);
          q
        in
        loop ())
      (fun () ->
        cancel_accept := ignore;
        unregister ();
        Lwt.return ())
