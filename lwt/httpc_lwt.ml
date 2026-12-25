type flow = {
  read : Bigstringaf.t -> off:int -> len:int -> int Lwt.t;
  write : string -> unit Lwt.t;
  write_bigstring : Bigstringaf.t -> off:int -> len:int -> unit Lwt.t;
  finish : unit -> unit Lwt.t;
  shutdown : unit -> unit;
}

module type TLS = sig
  type config

  val connect :
    config ->
    host:string ->
    port:int ->
    alpn:string list ->
    Lwt_unix.file_descr ->
    (flow * string option) Lwt.t
end

module No_tls = struct
  type config = unit

  let connect () ~host:_ ~port:_ ~alpn:_ _ =
    Lwt.fail (Failure "Httpc_lwt has no TLS of its own: use Ocaml_tls")
end

let message = function
  | Failure m -> m
  | End_of_file -> "the connection closed"
  | Unix.Unix_error (e, f, _) -> f ^ ": " ^ Unix.error_message e
  | e -> Printexc.to_string e

(* The socket's own flow, without TLS. *)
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

module Make_runner (T : TLS) = struct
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

  (* A monotonic clock: setting the system's clock moves no deadline. *)
  let now () = Mtime.Span.to_float_ns (Mtime_clock.elapsed ()) *. 1e-9

  let with_timeout _scope d f =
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

  let yield = Lwt.pause

  type scope = { tls : T.config }

  let spawn _ f = Lwt.async f

  let timer _ d f =
    if not (Float.is_finite d) then ignore
    else
      let p = Lwt_unix.sleep (Float.max 0. d) in
      Lwt.on_success p f;
      fun () -> Lwt.cancel p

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

  let write_buf_size = 65536

  let get_wbuf s =
    match s.wbuf with
    | Some b -> b
    | None ->
        let b = Bigstringaf.create write_buf_size in
        s.wbuf <- Some b;
        b

  (* Requests are written whole: Nagle's algorithm would only hold back the
     next one, or an HTTP/2 frame, until the server acknowledges the
     last. *)
  let connect_one addr =
    let fd =
      Lwt_unix.socket ~cloexec:true
        (Unix.domain_of_sockaddr addr)
        Unix.SOCK_STREAM 0
    in
    Lwt.catch
      (fun () ->
        Lwt.bind (Lwt_unix.connect fd addr) (fun () ->
            (try Lwt_unix.setsockopt fd Unix.TCP_NODELAY true
             with Unix.Unix_error _ -> ());
            Lwt.return fd))
      (fun e ->
        Lwt.async (fun () ->
            Lwt.catch (fun () -> Lwt_unix.close fd) (fun _ -> Lwt.return ()));
        Lwt.fail e)

  let close_fd fd =
    Lwt.async (fun () ->
        Lwt.catch (fun () -> Lwt_unix.close fd) (fun _ -> Lwt.return ()))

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

  (* An attempt that the race can stop: it then fails with [Failure], not
     [Lwt.Canceled], which would end its [Lwt.async]. *)
  let attempt addr ~on_cancel =
    let stopped = ref false in
    let p = connect_one addr in
    on_cancel (fun () ->
        stopped := true;
        Lwt.cancel p);
    Lwt.catch
      (fun () -> p)
      (function
        | Lwt.Canceled when !stopped -> Lwt.fail (Failure "cancelled")
        | e -> Lwt.fail e)

  (* The host's addresses, IPv6 and IPv4 in turn, a short delay apart,
     until one connects (RFC 8305). *)
  let ip = function
    | Unix.ADDR_INET (a, _) -> Some (Ipaddr_unix.of_inet_addr a)
    | Unix.ADDR_UNIX _ -> None

  (* The host's addresses of one family. *)
  let resolve ~host ~port family =
    let family =
      match family with `V6 -> Unix.PF_INET6 | `V4 -> Unix.PF_INET
    in
    Lwt.map
      (fun l ->
        List.map (fun a -> a.Unix.ai_addr) l
        |> List.filter (fun a ->
            not (Httpc.Happy_eyeballs.is_mapped ~host (ip a))))
      (Lwt_unix.getaddrinfo host (string_of_int port)
         [ Unix.AI_FAMILY family; Unix.AI_SOCKTYPE Unix.SOCK_STREAM ])

  let connect_raw scope ~host ~port ~local_only =
    Lwt.bind
      (Race.connect_host scope ~resolve:(resolve ~host ~port) ~ip ~local_only
         ~attempt ~close:close_fd ~message host)
      (function Ok fd -> Lwt.return fd | Error m -> Lwt.fail (Failure m))

  (* Stopped by the client: the attempts are cancelled. A connection that
     comes all the same is given. *)
  let connect scope ~host ~port ~local_only ~on_cancel =
    let stopped = ref false in
    let p = connect_raw scope ~host ~port ~local_only in
    on_cancel (fun () ->
        stopped := true;
        Lwt.cancel p);
    Lwt.map
      (fun fd ->
        {
          fd;
          flow = plain fd;
          wbuf = None;
          active = 0;
          writing = false;
          ended = false;
          closed = false;
          fd_closed = false;
          next_wait = 0;
          waiters = [];
        })
      (Lwt.catch
         (fun () -> p)
         (function
           | Lwt.Canceled when !stopped ->
               Lwt.fail (Failure "the connection attempt was stopped")
           | e -> Lwt.fail e))

  (* For SOCKS5: IPv6 addresses first, then IPv4 ones, resolved concurrently. *)
  let resolve _ host =
    let ips family =
      Lwt.map (List.filter_map ip) (resolve ~host ~port:0 family)
    in
    Lwt.catch
      (fun () ->
        let p6 = ips `V6 and p4 = ips `V4 in
        Lwt.bind p6 (fun v6 ->
            Lwt.map
              (fun v4 ->
                List.fold_left
                  (fun l a -> if List.mem a l then l else l @ [ a ])
                  [] (v6 @ v4))
              p4))
      (function
        | Lwt.Canceled as e -> Lwt.fail e | e -> Lwt.fail (Failure (message e)))

  (* TLS on the socket, by [T]: the socket is closed if it fails. Guarded by
     [with_active] so a concurrent [close] defers closing [s.fd] until the
     handshake exits. *)
  let start_tls { tls } s ~host ~port ~alpn =
    if s.closed then Lwt.fail (Failure "the connection closed")
    else
      with_active s (fun () ->
          Lwt.catch
            (fun () ->
              Lwt.bind (T.connect tls ~host ~port ~alpn s.fd)
                (fun (flow, chosen) ->
                  if s.closed then Lwt.fail (Failure "the connection closed")
                  else
                    Lwt.return
                      ( {
                          s with
                          flow;
                          active = 0;
                          writing = false;
                          closed = false;
                          fd_closed = false;
                          next_wait = 0;
                          waiters = [];
                        },
                        chosen )))
            (fun e ->
              if not s.closed then s.closed <- true;
              Lwt.fail e))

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
              | (Httpc.Client.Handshake_refused _ | Httpc.Client.Input_cut) as e
                ->
                  Lwt.fail e
              | e -> Lwt.fail (Failure (message e))))

  (* Small writes go as one: a TLS of the runner's own makes a record of
     each write. *)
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
              let total =
                List.fold_left (fun n x -> n + String.length x) 0 strings
              in
              Lwt.catch
                (fun () ->
                  if total <= 65536 then s.flow.write (String.concat "" strings)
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
     server no longer reads, then TCP's end. *)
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

  (* TLS's close, then TCP's, which also wakes a read in progress. Closing
     the OS descriptor waits until active reads/writes exit so OpenSSL never
     touches a reused fd. *)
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

module Runner = Make_runner (No_tls)
include Httpc.Client.Make (Runner)

(* Runs [f] once across domains without requiring [threads] on OCaml 4.14. *)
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

(* A write to a connection that the server closed raises EPIPE, rather
   than kill the program. *)
let ignore_sigpipe =
  run_once (fun () ->
      if not Sys.win32 then Sys.set_signal Sys.sigpipe Sys.Signal_ignore)

(* ocaml-tls needs Mirage_crypto_rng's generator. *)
let seed_rng =
  run_once (fun () ->
      match Mirage_crypto_rng.generate 1 with
      | _ -> ()
      | exception _ -> Mirage_crypto_rng_unix.use_default ())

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

let create ?tls ?certificate ?config ?on_error ?on_event () =
  ignore_sigpipe ();
  seed_rng ();
  let tls = match tls with Some t -> t | None -> system_tls () in
  create ~tls ?certificate ?config ?on_error ?on_event { Runner.tls = () }
