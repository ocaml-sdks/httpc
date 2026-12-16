(* A TCP listener on 127.0.0.1 for the Async tests, whose connections
   each get a test server (Server), with TLS by ocaml-tls if given. *)

open Httpc_test_support
module H = Httpun
module Deferred = Async_kernel.Deferred
module Fd = Async_unix.Fd
module Socket = Async_unix.Unix.Socket

let ( let* ) d f = Deferred.bind d ~f
let return = Deferred.return
let print fmt = Printf.printf (fmt ^^ "\n%!")
let sleep d = Async_kernel.Clock_ns.after (Core.Time_ns.Span.of_sec d)

let respond ?(headers = []) reqd status body =
  H.Reqd.respond_with_string reqd
    (H.Response.create
       ~headers:
         (H.Headers.of_list
            (("Content-Length", string_of_int (String.length body)) :: headers))
       status)
    body

let respond2 reqd status body =
  H2.Reqd.respond_with_string reqd
    (H2.Response.create
       ~headers:
         (H2.Headers.of_list
            [ ("content-length", string_of_int (String.length body)) ])
       status)
    body

type listener = { port : int; mutable accepted : int }

(* Reads and writes on the non-blocking socket; an error ends them, as
   the end of the input does. *)
let rec read_some fd buf =
  match
    Fd.with_file_descr ~nonblocking:true fd (fun u ->
        Unix.read u buf 0 (Bytes.length buf))
  with
  | `Ok n -> return n
  | `Error (Unix.Unix_error ((EAGAIN | EWOULDBLOCK | EINTR), _, _)) -> (
      let* r = Fd.ready_to fd `Read in
      match r with `Ready -> read_some fd buf | `Closed | `Bad_fd -> return 0)
  | `Error _ | `Already_closed -> return 0

let rec write_all fd s off =
  if off >= String.length s then return true
  else
    match
      Fd.with_file_descr ~nonblocking:true fd (fun u ->
          Unix.single_write_substring u s off (String.length s - off))
    with
    | `Ok n -> write_all fd s (off + n)
    | `Error (Unix.Unix_error ((EAGAIN | EWOULDBLOCK | EINTR), _, _)) -> (
        let* r = Fd.ready_to fd `Write in
        match r with
        | `Ready -> write_all fd s off
        | `Closed | `Bad_fd -> return false)
    | `Error _ | `Already_closed -> return false

(* [handler ~wake ~close reqd] answers over HTTP/1.1, [h2 ~wake ~silence
   reqd] over HTTP/2. [wake ()] after an answer made later; [close ()]
   closes the connection after what is written; [silence ()]: the server
   is gone from now on. *)
let listen ?tls ?h2 handler =
  let sock = Socket.create Socket.Type.tcp in
  let sock =
    Socket.listen ~backlog:16
      (Socket.bind_inet sock
         (Socket.Address.Inet.create Async_unix.Unix.Inet_addr.localhost ~port:0))
  in
  let port = Socket.Address.Inet.port (Socket.getsockname sock) in
  let l = { port; accepted = 0 } in
  let serve fd =
    let changed = Async_kernel.Condition.create () in
    let wake () = Async_kernel.Condition.broadcast changed () in
    let self = ref None in
    let close () =
      Option.iter Server.close !self;
      wake ()
    in
    let silence () =
      Option.iter (fun (s : Server.t) -> s.silent <- true) !self
    in
    let server =
      Server.create ?tls
        ?h2:(Option.map (fun h reqd -> h ~wake ~silence reqd) h2)
        (fun reqd -> handler ~wake ~close reqd)
    in
    self := Some server;
    let buf = Bytes.create 4096 in
    let rec read () =
      let* n = read_some fd buf in
      if n = 0 then (
        Server.input_eof server;
        wake ();
        return ())
      else (
        Server.input server (Bytes.sub_string buf 0 n);
        wake ();
        read ())
    in
    let rec write () =
      if Server.has_output server then
        let data = Server.take server max_int in
        let* ok = write_all fd data 0 in
        if ok then write () else return ()
      else if server.out_closed then (
        ignore
          (Fd.with_file_descr fd (fun u ->
               try Unix.shutdown u Unix.SHUTDOWN_SEND
               with Unix.Unix_error _ -> ()));
        return ())
      else
        let* () = Async_kernel.Condition.wait changed in
        write ()
    in
    Deferred.don't_wait_for
      (let* () = Deferred.both (read ()) (write ()) |> Deferred.ignore_m in
       Fd.close fd)
  in
  let rec accept () =
    let* r = Socket.accept sock in
    match r with
    | `Socket_closed -> return ()
    | `Ok (s, _) ->
        l.accepted <- l.accepted + 1;
        serve (Socket.fd s);
        accept ()
  in
  Deferred.don't_wait_for (accept ());
  return l
