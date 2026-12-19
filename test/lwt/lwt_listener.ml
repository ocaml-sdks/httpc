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

(* A SOCKS5 proxy for the tests, on 127.0.0.1, without authentication: it
   connects to the port that the client names on 127.0.0.1, whatever the
   host, and relays the bytes. [socks_requests] are the addresses the
   client gave, the last first. *)
(* A loopback address, IPv4 or IPv6 (localhost may give either first),
   is shown as such. *)
let loopback a =
  match Ipaddr.scope a with
  | Ipaddr.Interface -> "a loopback address"
  | _ -> Ipaddr.to_string a

type socks = { socks_port : int; mutable socks_requests : string list }

let socks_relay () =
  let sock = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.setsockopt sock Unix.SO_REUSEADDR true;
  let* () = Lwt_unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
  Lwt_unix.listen sock 16;
  let port =
    match Lwt_unix.getsockname sock with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> assert false
  in
  let s = { socks_port = port; socks_requests = [] } in
  let rec read_exact fd n =
    if n = 0 then Lwt.return ""
    else
      let b = Bytes.create n in
      let* k = Lwt_unix.read fd b 0 n in
      if k = 0 then Lwt.fail End_of_file
      else
        let* rest = read_exact fd (n - k) in
        Lwt.return (Bytes.sub_string b 0 k ^ rest)
  in
  let rec write_all fd str off =
    if off >= String.length str then Lwt.return ()
    else
      let* n = Lwt_unix.write_string fd str off (String.length str - off) in
      write_all fd str (off + n)
  in
  let rec copy src dst =
    let b = Bytes.create 4096 in
    let* n =
      Lwt.catch (fun () -> Lwt_unix.read src b 0 4096) (fun _ -> Lwt.return 0)
    in
    if n = 0 then (
      (try Lwt_unix.shutdown dst Unix.SHUTDOWN_SEND
       with Unix.Unix_error _ -> ());
      Lwt.return ())
    else
      let* () = write_all dst (Bytes.sub_string b 0 n) 0 in
      copy src dst
  in
  let serve fd =
    let byte () = Lwt.map (fun s -> Char.code s.[0]) (read_exact fd 1) in
    let* _version = byte () in
    let* n = byte () in
    let* _methods = read_exact fd n in
    let* () = write_all fd "\005\000" 0 in
    let* head = read_exact fd 4 in
    let* address =
      match head.[3] with
      | '\001' ->
          Lwt.map
            (fun a -> loopback (Ipaddr.V4 (Ipaddr.V4.of_octets_exn a)))
            (read_exact fd 4)
      | '\004' ->
          Lwt.map
            (fun a -> loopback (Ipaddr.V6 (Ipaddr.V6.of_octets_exn a)))
            (read_exact fd 16)
      | _ ->
          let* n = byte () in
          Lwt.map (fun a -> "name " ^ a) (read_exact fd n)
    in
    let* p = read_exact fd 2 in
    let port = (Char.code p.[0] lsl 8) lor Char.code p.[1] in
    s.socks_requests <- address :: s.socks_requests;
    let up = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    let* () =
      Lwt_unix.connect up (Unix.ADDR_INET (Unix.inet_addr_loopback, port))
    in
    let* () = write_all fd "\005\000\000\001\127\000\000\001\000\000" 0 in
    let* () = Lwt.join [ copy fd up; copy up fd ] in
    let* () =
      Lwt.catch (fun () -> Lwt_unix.close up) (fun _ -> Lwt.return ())
    in
    Lwt.catch (fun () -> Lwt_unix.close fd) (fun _ -> Lwt.return ())
  in
  let rec accept () =
    let* fd, _ = Lwt_unix.accept sock in
    Lwt.async (fun () ->
        Lwt.catch (fun () -> serve fd) (fun _ -> Lwt.return ()));
    accept ()
  in
  Lwt.async accept;
  Lwt.return s

(* A minimal HTTP CONNECT tunnel proxy on 127.0.0.1 (cleartext, or over
   ocaml-tls when [~tls] is given). *)
let connect_proxy ?tls () =
  let sock = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.setsockopt sock Unix.SO_REUSEADDR true;
  let* () = Lwt_unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
  Lwt_unix.listen sock 16;
  let port =
    match Lwt_unix.getsockname sock with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> assert false
  in
  let rec write_all fd s off =
    if off >= String.length s then Lwt.return ()
    else
      let* n = Lwt_unix.write_string fd s off (String.length s - off) in
      write_all fd s (off + n)
  in
  let serve_plain fd =
    let rec read_head buf =
      let s = Buffer.contents buf in
      let n = String.length s in
      let rec find i =
        if i + 4 > n then None
        else if String.sub s i 4 = "\r\n\r\n" then Some (i + 4)
        else find (i + 1)
      in
      match find 0 with
      | Some j -> Lwt.return (String.sub s 0 j, String.sub s j (n - j))
      | None ->
          let b = Bytes.create 1024 in
          let* k = Lwt_unix.read fd b 0 1024 in
          if k = 0 then Lwt.fail End_of_file
          else (
            Buffer.add_subbytes buf b 0 k;
            read_head buf)
    in
    let* head, rest = read_head (Buffer.create 128) in
    let first = List.hd (String.split_on_char '\r' head) in
    let target = List.nth (String.split_on_char ' ' first) 1 in
    let tport =
      let j = String.rindex target ':' in
      int_of_string (String.sub target (j + 1) (String.length target - j - 1))
    in
    let up = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    let* () =
      Lwt_unix.connect up (Unix.ADDR_INET (Unix.inet_addr_loopback, tport))
    in
    let* () = write_all fd "HTTP/1.1 200 Connection Established\r\n\r\n" 0 in
    let* () = if rest <> "" then write_all up rest 0 else Lwt.return () in
    let rec copy src dst =
      let b = Bytes.create 4096 in
      let* n =
        Lwt.catch (fun () -> Lwt_unix.read src b 0 4096) (fun _ -> Lwt.return 0)
      in
      if n = 0 then (
        (try Lwt_unix.shutdown dst Unix.SHUTDOWN_SEND
         with Unix.Unix_error _ -> ());
        Lwt.return ())
      else
        let* () = write_all dst (Bytes.sub_string b 0 n) 0 in
        copy src dst
    in
    let* () = Lwt.join [ copy fd up; copy up fd ] in
    let* () =
      Lwt.catch (fun () -> Lwt_unix.close up) (fun _ -> Lwt.return ())
    in
    Lwt.catch (fun () -> Lwt_unix.close fd) (fun _ -> Lwt.return ())
  in
  let serve_tls cfg fd =
    let st = ref (Tls.Engine.server cfg) in
    let send_tls plain =
      match Tls.Engine.send_application_data !st [ plain ] with
      | Some (s', out) ->
          st := s';
          write_all fd out 0
      | None -> Lwt.return ()
    in
    let read_tls () =
      let buf = Bytes.create 4096 in
      let rec loop () =
        let* n =
          Lwt.catch
            (fun () -> Lwt_unix.read fd buf 0 4096)
            (fun _ -> Lwt.return 0)
        in
        if n = 0 then Lwt.return None
        else
          match Tls.Engine.handle_tls !st (Bytes.sub_string buf 0 n) with
          | Ok (s', eof, `Response r, `Data d) -> (
              st := s';
              let* () =
                match r with
                | Some out -> write_all fd out 0
                | None -> Lwt.return ()
              in
              match d with
              | Some data when data <> "" -> Lwt.return (Some data)
              | _ -> if eof = Some `Eof then Lwt.return None else loop ())
          | Error _ -> Lwt.return None
      in
      loop ()
    in
    let rec read_head acc =
      let n = String.length acc in
      let rec find i =
        if i + 4 > n then None
        else if String.sub acc i 4 = "\r\n\r\n" then Some (i + 4)
        else find (i + 1)
      in
      match find 0 with
      | Some j -> Lwt.return (String.sub acc 0 j, String.sub acc j (n - j))
      | None -> (
          let* chunk = read_tls () in
          match chunk with
          | None -> Lwt.fail End_of_file
          | Some d -> read_head (acc ^ d))
    in
    let* head, rest = read_head "" in
    let first = List.hd (String.split_on_char '\r' head) in
    let target = List.nth (String.split_on_char ' ' first) 1 in
    let tport =
      let j = String.rindex target ':' in
      int_of_string (String.sub target (j + 1) (String.length target - j - 1))
    in
    let up = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    let* () =
      Lwt_unix.connect up (Unix.ADDR_INET (Unix.inet_addr_loopback, tport))
    in
    let* () = send_tls "HTTP/1.1 200 Connection Established\r\n\r\n" in
    let* () = if rest <> "" then write_all up rest 0 else Lwt.return () in
    let rec from_client () =
      let* chunk = read_tls () in
      match chunk with
      | None ->
          (try Lwt_unix.shutdown up Unix.SHUTDOWN_SEND
           with Unix.Unix_error _ -> ());
          Lwt.return ()
      | Some d ->
          let* () = write_all up d 0 in
          from_client ()
    and from_up () =
      let b = Bytes.create 4096 in
      let* n =
        Lwt.catch (fun () -> Lwt_unix.read up b 0 4096) (fun _ -> Lwt.return 0)
      in
      if n = 0 then (
        let s', out = Tls.Engine.send_close_notify !st in
        st := s';
        let* () =
          Lwt.catch (fun () -> write_all fd out 0) (fun _ -> Lwt.return ())
        in
        Lwt.return ())
      else
        let* () = send_tls (Bytes.sub_string b 0 n) in
        from_up ()
    in
    let* () = Lwt.join [ from_client (); from_up () ] in
    let* () =
      Lwt.catch (fun () -> Lwt_unix.close up) (fun _ -> Lwt.return ())
    in
    Lwt.catch (fun () -> Lwt_unix.close fd) (fun _ -> Lwt.return ())
  in
  let rec accept () =
    let* fd, _ = Lwt_unix.accept sock in
    Lwt.async (fun () ->
        Lwt.catch
          (fun () ->
            match tls with
            | None -> serve_plain fd
            | Some cfg -> serve_tls cfg fd)
          (fun _ -> Lwt.return ()));
    accept ()
  in
  Lwt.async accept;
  Lwt.return port
