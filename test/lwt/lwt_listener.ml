(* A TCP listener on 127.0.0.1 for the Lwt tests, whose connections each
   get a test server (Server), with TLS by ocaml-tls if given. *)

open Httpc_test_support
module H = Httpun

let ( let* ) = Lwt.bind
let print fmt = Printf.printf (fmt ^^ "\n%!")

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

(* [handler ~wake ~close reqd] answers over HTTP/1.1, [h2 ~wake ~silence
   reqd] over HTTP/2. [wake ()] after an answer made later; [close ()]
   closes the connection after what is written; [silence ()]: the server
   is gone from now on. *)
let listen ?tls ?h2 handler =
  let sock = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.setsockopt sock Unix.SO_REUSEADDR true;
  let* () = Lwt_unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
  Lwt_unix.listen sock 16;
  let port =
    match Lwt_unix.getsockname sock with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> assert false
  in
  let l = { port; accepted = 0 } in
  let serve fd =
    let changed = Lwt_condition.create () in
    let wake () = Lwt_condition.broadcast changed () in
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
      let* n =
        Lwt.catch
          (fun () -> Lwt_unix.read fd buf 0 4096)
          (fun _ -> Lwt.return 0)
      in
      if n = 0 then (
        Server.input_eof server;
        wake ();
        Lwt.return ())
      else (
        Server.input server (Bytes.sub_string buf 0 n);
        wake ();
        read ())
    in
    let rec write_all s off =
      if off >= String.length s then Lwt.return ()
      else
        let* n = Lwt_unix.write_string fd s off (String.length s - off) in
        write_all s (off + n)
    in
    let rec write () =
      if Server.has_output server then
        let data = Server.take server max_int in
        let* ok =
          Lwt.catch
            (fun () ->
              let* () = write_all data 0 in
              Lwt.return true)
            (fun _ -> Lwt.return false)
        in
        if ok then write () else Lwt.return ()
      else if server.out_closed then (
        (try Lwt_unix.shutdown fd Unix.SHUTDOWN_SEND
         with Unix.Unix_error _ -> ());
        Lwt.return ())
      else
        let* () = Lwt_condition.wait changed in
        write ()
    in
    Lwt.async (fun () ->
        let* () = Lwt.join [ read (); write () ] in
        Lwt.catch (fun () -> Lwt_unix.close fd) (fun _ -> Lwt.return ()))
  in
  let rec accept () =
    let* fd, _ = Lwt_unix.accept sock in
    l.accepted <- l.accepted + 1;
    serve fd;
    accept ()
  in
  Lwt.async accept;
  Lwt.return l
