(* A TCP listener on 127.0.0.1 for the Eio tests, whose connections each
   get a test server (Server), with TLS by ocaml-tls if given. *)

open Httpc_test_support
module H = Httpun

let print fmt = Printf.printf (fmt ^^ "\n%!")

let respond ?(headers = []) reqd status body =
  H.Reqd.respond_with_string reqd
    (H.Response.create
       ~headers:
         (H.Headers.of_list
            (("Content-Length", string_of_int (String.length body)) :: headers))
       status)
    body

(* A listener whose connections each get a Server. [handler] gets a
   function that wakes the writer, for responses made later. *)
type listener = { port : int; mutable accepted : int }

let listen ~sw ~net ~clock ?tls ?h2 handler =
  let socket =
    Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> port
    | _ -> assert false
  in
  let l = { port; accepted = 0 } in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec accept () =
        Eio.Net.accept_fork ~sw socket ~on_error:ignore (fun flow _ ->
            l.accepted <- l.accepted + 1;
            let changed = Eio.Condition.create () in
            let wake () = Eio.Condition.broadcast changed in
            (* [close ()] closes the connection, after what is written. *)
            let self = ref None in
            let close () =
              Option.iter Server.close !self;
              wake ()
            in
            let server =
              Server.create ?tls
                ?h2:
                  (Option.map
                     (fun h reqd ->
                       (* [silence ()]: the server is gone from now on. *)
                       let silence () =
                         Option.iter
                           (fun (s : Server.t) -> s.silent <- true)
                           !self
                       in
                       h ~wake ~silence reqd)
                     h2)
                (fun reqd -> handler ~clock ~wake ~close reqd)
            in
            self := Some server;
            Eio.Fiber.both
              (fun () ->
                let buf = Cstruct.create 4096 in
                let rec read () =
                  match Eio.Flow.single_read flow buf with
                  | n ->
                      Server.input server (Cstruct.to_string ~len:n buf);
                      wake ();
                      read ()
                  | exception (End_of_file | Eio.Io _) ->
                      Server.input_eof server;
                      wake ()
                in
                read ())
              (fun () ->
                let rec write () =
                  if Server.has_output server then (
                    let data = Server.take server max_int in
                    (try Eio.Flow.copy_string data flow with Eio.Io _ -> ());
                    write ())
                  else if server.out_closed then
                    try Eio.Flow.shutdown flow `Send with Eio.Io _ -> ()
                  else (
                    Eio.Condition.await_no_mutex changed;
                    write ())
                in
                write ()));
        accept ()
      in
      accept ());
  l

(* A proxy for the tests, on 127.0.0.1: it reads a CONNECT request's head,
   connects to the port it names on 127.0.0.1, answers 200, and relays the
   bytes both ways, over two sockets. [requests] are the request heads it
   got, the last first; [deny] answers 407 to each. *)
type relay = {
  relay_port : int;
  mutable requests : string list;
  mutable deny : bool;
}

let relay ~sw ~net =
  let socket =
    Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> port
    | _ -> assert false
  in
  let r = { relay_port = port; requests = []; deny = false } in
  (* One byte at a time: nothing past the head is taken. *)
  let head flow =
    let b = Buffer.create 100 and c = Cstruct.create 1 in
    let rec go () =
      let n = Buffer.length b in
      if n >= 4 && Buffer.sub b (n - 4) 4 = "\r\n\r\n" then Buffer.contents b
      else (
        ignore (Eio.Flow.single_read flow c : int);
        Buffer.add_char b (Cstruct.get_char c 0);
        go ())
    in
    go ()
  in
  let copy src dst =
    (try Eio.Flow.copy src dst with Eio.Io _ | End_of_file -> ());
    try Eio.Flow.shutdown dst `Send with Eio.Io _ -> ()
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec accept () =
        Eio.Net.accept_fork ~sw socket ~on_error:ignore (fun flow _ ->
            let h = head flow in
            r.requests <- h :: r.requests;
            if r.deny then
              Eio.Flow.copy_string
                "HTTP/1.1 407 Proxy Authentication Required\r\n\
                 Proxy-Authenticate: Basic realm=\"test\"\r\n\
                 Content-Length: 4\r\n\
                 \r\n\
                 nope"
                flow
            else
              let target =
                match String.split_on_char ' ' h with
                | "CONNECT" :: t :: _ -> t
                | _ -> ""
              in
              let port =
                match String.rindex_opt target ':' with
                | Some i ->
                    int_of_string
                      (String.sub target (i + 1) (String.length target - i - 1))
                | None -> 0
              in
              Eio.Switch.run (fun sw ->
                  let up =
                    Eio.Net.connect ~sw net
                      (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
                  in
                  Eio.Flow.copy_string
                    "HTTP/1.1 200 Connection established\r\n\r\n" flow;
                  Eio.Fiber.both
                    (fun () -> copy flow up)
                    (fun () -> copy up flow)));
        accept ()
      in
      accept ());
  r
