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

let listening ~sw ~net =
  let socket =
    Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  match Eio.Net.listening_addr socket with
  | `Tcp (_, port) -> (socket, port)
  | _ -> assert false

let copy src dst =
  (try Eio.Flow.copy src dst with Eio.Io _ | End_of_file -> ());
  try Eio.Flow.shutdown dst `Send with Eio.Io _ -> ()

(* An https:// proxy for the tests, on 127.0.0.1: TLS with [tls] (the test
   server's, without a codec), then, as [relay], a tunnel for CONNECT; or,
   for a request in absolute form, that request alone, in origin form, to
   the port it names. [requests] are the heads it got, decrypted. *)
let tls_relay ~sw ~net tls =
  let socket, port = listening ~sw ~net in
  let r = { relay_port = port; requests = []; deny = false } in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec accept () =
        Eio.Net.accept_fork ~sw socket ~on_error:ignore (fun flow _ ->
            let head = Buffer.create 100 in
            let up = ref None in
            let server =
              Server.raw ~tls (fun d ->
                  match !up with
                  | Some u -> (
                      try Eio.Flow.copy_string d u with Eio.Io _ -> ())
                  | None -> Buffer.add_string head d)
            in
            let lock = Eio.Mutex.create () in
            let flush () =
              Eio.Mutex.use_rw ~protect:true lock (fun () ->
                  if Server.has_output server then
                    try Eio.Flow.copy_string (Server.take server max_int) flow
                    with Eio.Io _ -> ())
            in
            let buf = Cstruct.create 4096 in
            Eio.Switch.run (fun sw ->
                let start () =
                  let h = Buffer.contents head in
                  match
                    Str.search_forward (Str.regexp_string "\r\n\r\n") h 0
                  with
                  | exception Not_found -> ()
                  | i ->
                      let first = String.sub h 0 (i + 4)
                      and rest =
                        String.sub h (i + 4) (String.length h - i - 4)
                      in
                      r.requests <- first :: r.requests;
                      let line = String.sub first 0 (String.index first '\r') in
                      let connect =
                        String.length line > 8
                        && String.sub line 0 8 = "CONNECT "
                      in
                      let port =
                        let re = Str.regexp ":\\([0-9]+\\)[/ ]" in
                        ignore (Str.search_forward re line 0 : int);
                        int_of_string (Str.matched_group 1 line)
                      in
                      let u =
                        Eio.Net.connect ~sw net
                          (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
                      in
                      up := Some u;
                      if connect then (
                        Server.send server
                          "HTTP/1.1 200 Connection established\r\n\r\n";
                        flush ())
                      else
                        Eio.Flow.copy_string
                          (Str.replace_first
                             (Str.regexp "http://[^/]*")
                             "" first)
                          u;
                      if rest <> "" then Eio.Flow.copy_string rest u;
                      Eio.Fiber.fork ~sw (fun () ->
                          let b = Cstruct.create 4096 in
                          let rec back () =
                            match Eio.Flow.single_read u b with
                            | n ->
                                Server.send server (Cstruct.to_string ~len:n b);
                                flush ();
                                back ()
                            | exception (End_of_file | Eio.Io _) -> (
                                Server.close server;
                                flush ();
                                try Eio.Flow.shutdown flow `Send
                                with Eio.Io _ -> ())
                          in
                          back ())
                in
                let rec read () =
                  match Eio.Flow.single_read flow buf with
                  | n ->
                      Server.input server (Cstruct.to_string ~len:n buf);
                      flush ();
                      if !up = None then start ();
                      read ()
                  | exception (End_of_file | Eio.Io _) -> (
                      match !up with
                      | Some u -> (
                          try Eio.Flow.shutdown u `Send with Eio.Io _ -> ())
                      | None -> ())
                in
                read ()));
        accept ()
      in
      accept ());
  r

(* A SOCKS5 proxy for the tests, on 127.0.0.1: with [auth], it wants that
   user and password, else no authentication; it connects to the port that
   the client names on 127.0.0.1, whatever the host, and relays the bytes.
   [requests] are, for each connection, the address the client gave, and
   the user if any; [refuse] answers that reply code instead. *)
(* A loopback address, IPv4 or IPv6 (localhost may give either first),
   is shown as such. *)
let loopback a =
  match Ipaddr.scope a with
  | Ipaddr.Interface -> "a loopback address"
  | _ -> Ipaddr.to_string a

type socks = {
  socks_port : int;
  mutable socks_requests : string list;
  mutable refuse : int;
}

let socks_relay ?auth ~sw ~net () =
  let socket, port = listening ~sw ~net in
  let s = { socks_port = port; socks_requests = []; refuse = 0 } in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec accept () =
        Eio.Net.accept_fork ~sw socket ~on_error:ignore (fun flow _ ->
            let read n =
              let c = Cstruct.create n in
              Eio.Flow.read_exact flow c;
              Cstruct.to_string c
            in
            let byte () = Char.code (read 1).[0] in
            let _version = byte () in
            let methods = read (byte ()) in
            let user =
              match auth with
              | None ->
                  Eio.Flow.copy_string "\005\000" flow;
                  Ok ""
              | Some (user, password) ->
                  if not (String.contains methods '\002') then (
                    Eio.Flow.copy_string "\005\255" flow;
                    Error ())
                  else (
                    Eio.Flow.copy_string "\005\002" flow;
                    let _ = byte () in
                    let u = read (byte ()) in
                    let p = read (byte ()) in
                    if u = user && p = password then (
                      Eio.Flow.copy_string "\001\000" flow;
                      Ok (", user " ^ u))
                    else (
                      Eio.Flow.copy_string "\001\001" flow;
                      Error ()))
            in
            match user with
            | Error () -> ()
            | Ok user ->
                let head = read 4 in
                let address =
                  match head.[3] with
                  | '\001' ->
                      loopback (Ipaddr.V4 (Ipaddr.V4.of_octets_exn (read 4)))
                  | '\004' ->
                      loopback (Ipaddr.V6 (Ipaddr.V6.of_octets_exn (read 16)))
                  | _ -> "name " ^ read (byte ())
                in
                let p = read 2 in
                let port = (Char.code p.[0] lsl 8) lor Char.code p.[1] in
                s.socks_requests <- (address ^ user) :: s.socks_requests;
                if s.refuse <> 0 then
                  Eio.Flow.copy_string
                    (Printf.sprintf "\005%c\000\001\000\000\000\000\000\000"
                       (Char.chr s.refuse))
                    flow
                else
                  Eio.Switch.run (fun sw ->
                      let up =
                        Eio.Net.connect ~sw net
                          (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
                      in
                      Eio.Flow.copy_string
                        "\005\000\000\001\127\000\000\001\000\000" flow;
                      Eio.Fiber.both
                        (fun () -> copy flow up)
                        (fun () -> copy up flow)));
        accept ()
      in
      accept ());
  s
