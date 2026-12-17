type flow = {
  read : Bigstringaf.t -> off:int -> len:int -> int Lwt.t;
  write : string -> unit Lwt.t;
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
    Lwt.fail (Failure "httpc-lwt has no TLS of its own: use Ocaml_tls")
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
        (fun n -> write s (off + n))
  in
  {
    read = (fun buf ~off ~len -> Lwt_bytes.read fd buf off len);
    write = (fun s -> write s 0);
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

  let wait register =
    let p, r = Lwt.task () in
    let undo =
      register (fun v -> if Lwt.is_sleeping p then Lwt.wakeup_later r v)
    in
    if Lwt.is_sleeping p then Lwt.on_cancel p undo;
    p

  (* A monotonic clock: setting the system's clock moves no deadline. *)
  let now () = Mtime.Span.to_float_ns (Mtime_clock.elapsed ()) *. 1e-9
  let yield = Lwt.pause

  type scope = { tls : T.config }

  let spawn _ f = Lwt.async f

  let timer _ d f =
    let p = Lwt_unix.sleep d in
    Lwt.on_success p f;
    fun () -> Lwt.cancel p

  type socket = { fd : Lwt_unix.file_descr; flow : flow; mutable closed : bool }

  (* Requests are written whole: Nagle's algorithm would only hold back the
     next one, or an HTTP/2 frame, until the server acknowledges the
     last. *)
  let connect_one addr =
    let fd =
      Lwt_unix.socket (Unix.domain_of_sockaddr addr) Unix.SOCK_STREAM 0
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
      (List.map (fun a -> a.Unix.ai_addr))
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
    let p = connect_raw scope ~host ~port ~local_only in
    on_cancel (fun () -> Lwt.cancel p);
    Lwt.map
      (fun fd -> { fd; flow = plain fd; closed = false })
      (Lwt.catch
         (fun () -> p)
         (function
           | Lwt.Canceled ->
               Lwt.fail (Failure "the connection attempt was stopped")
           | e -> Lwt.fail e))

  (* For SOCKS5: IPv6 addresses first, then IPv4 ones. *)
  let resolve _ host =
    let ips family =
      Lwt.map (List.filter_map ip) (resolve ~host ~port:0 family)
    in
    Lwt.bind (ips `V6) (fun v6 ->
        Lwt.map
          (fun v4 ->
            List.fold_left
              (fun l a -> if List.mem a l then l else l @ [ a ])
              [] (v6 @ v4))
          (ips `V4))

  (* TLS on the socket, by [T]: the socket is closed if it fails. *)
  let start_tls { tls } s ~host ~port ~alpn =
    Lwt.catch
      (fun () ->
        Lwt.map
          (fun (flow, chosen) -> ({ s with flow; closed = false }, chosen))
          (T.connect tls ~host ~port ~alpn s.fd))
      (fun e ->
        if not s.closed then (
          s.closed <- true;
          close_fd s.fd);
        Lwt.fail e)

  let read s buf ~off ~len =
    if s.closed then Lwt.return 0
    else
      Lwt.catch
        (fun () -> s.flow.read buf ~off ~len)
        (function
          | Lwt.Canceled as e -> Lwt.fail e
          | End_of_file -> Lwt.return 0
          | _ when s.closed -> Lwt.return 0
          | Httpc.Client.Handshake_refused _ as e -> Lwt.fail e
          | e -> Lwt.fail (Failure (message e)))

  (* Small writes go as one: a TLS of the runner's own makes a record of
     each write. *)
  let write s strings =
    let rec go = function
      | [] -> Lwt.return ()
      | x :: rest -> Lwt.bind (s.flow.write x) (fun () -> go rest)
    in
    let total = List.fold_left (fun n x -> n + String.length x) 0 strings in
    Lwt.catch
      (fun () ->
        if total <= 65536 then s.flow.write (String.concat "" strings)
        else go strings)
      (function
        | Lwt.Canceled as e -> Lwt.fail e | e -> Lwt.fail (Failure (message e)))

  let write_last = write

  (* TLS's close, then TCP's, which also wakes a read in progress. *)
  let close s =
    if not s.closed then (
      s.closed <- true;
      (try s.flow.shutdown () with _ -> ());
      (try Lwt_unix.shutdown s.fd Unix.SHUTDOWN_ALL
       with Unix.Unix_error _ -> ());
      close_fd s.fd)
end

module Runner = Make_runner (No_tls)
include Httpc.Client.Make (Runner)

(* A write to a connection that the server closed raises EPIPE, rather
   than kill the program. *)
let ignore_sigpipe =
  lazy (if not Sys.win32 then Sys.set_signal Sys.sigpipe Sys.Signal_ignore)

let ignore_sigpipe () = Lazy.force ignore_sigpipe

(* ocaml-tls needs Mirage_crypto_rng's generator. *)
let seed_rng =
  let seeded = ref false in
  fun () ->
    if not !seeded then (
      seeded := true;
      match Mirage_crypto_rng.generate 1 with
      | _ -> ()
      | exception _ -> Mirage_crypto_rng_unix.use_default ())

(* ocaml-tls, with the system's CA certificates. *)
let system_tls () =
  match Ca_certs.authenticator () with
  | Ok a -> Httpc.Client.Ocaml_tls a
  | Error (`Msg m) -> failwith ("httpc-lwt: the system's CA certificates: " ^ m)

let create ?tls ?certificate ?config () =
  ignore_sigpipe ();
  seed_rng ();
  let tls = match tls with Some t -> t | None -> system_tls () in
  create ~tls ?certificate ?config { Runner.tls = () }
