(* Httpd_async on real sockets against Httpc_async: HTTP/1.1, HTTP/2
   cleartext, streaming, ocaml-tls HTTPS (HTTP/1.1 and HTTP/2), and close
   stopping listen. *)

open Httpc_test_support
module C = Httpc.Client
module Deferred = Async_kernel.Deferred
module Socket = Async_unix.Unix.Socket

let ( let* ) d f = Deferred.bind d ~f
let return = Deferred.return
let print fmt = Printf.printf (fmt ^^ "\n%!")
let proto_str = function `Http1 -> "http1" | `Http2 -> "http2"

let handler (req : Httpd_async.request) =
  let tag = Printf.sprintf "%s https=%b" (proto_str req.protocol) req.https in
  match req.target with
  | "/echo" -> (
      let* b = Httpd_async.Body.to_string req.body in
      match b with
      | Ok s -> return (Httpd_async.response 200 (String (tag ^ " " ^ s)))
      | Error e ->
          return
            (Httpd_async.response 500 (String (Httpd.Server.error_to_string e)))
      )
  | "/stream" ->
      let pieces = ref [ "one-"; "two-"; "three" ] in
      let next () =
        match !pieces with
        | [] -> return None
        | x :: rest ->
            pieces := rest;
            return (Some x)
      in
      return (Httpd_async.response 200 (Stream { length = None; next }))
  | target -> return (Httpd_async.response 200 (String (tag ^ " " ^ target)))

let fetch ?(meth = `GET) ?(body = Httpc_async.Empty) client url =
  let* r = Httpc_async.send client { meth; url; headers = []; body } in
  match r with
  | Error e ->
      print "err: %s" (C.error_to_string e);
      return ()
  | Ok resp -> (
      let* b = Httpc_async.Body.to_string resp.body in
      match b with
      | Ok s ->
          print "%d %s" resp.status s;
          return ()
      | Error e ->
          print "body err: %s" (C.error_to_string e);
          return ())

let with_server ?tls ?config f =
  let server = Httpd_async.create ?tls ?config handler in
  let sock =
    Socket.create Socket.Type.tcp |> fun s ->
    Socket.bind_inet s
      (Socket.Address.Inet.create Async_unix.Unix.Inet_addr.localhost ~port:0)
    |> Socket.listen ~backlog:16
  in
  let port = Socket.Address.Inet.port (Socket.getsockname sock) in
  let listening = Httpd_async.listen server sock in
  let* () = f ~port ~server in
  Httpd_async.close server;
  let* () = listening in
  let* () = Async_unix.Fd.close (Socket.fd sock) in
  print "listen stopped";
  return ()

let server_tls alpn =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:alpn ())

let main () =
  let authenticator =
    X509.Authenticator.chain_of_trust
      ~time:(fun () -> Some (Ptime_clock.now ()))
      [ Certs.ca ]
  in
  let client_tls = C.Ocaml_tls authenticator in
  print "== cleartext HTTP/1.1, POST, stream, and h2c";
  let* () =
    with_server (fun ~port ~server:_ ->
        let url p = Printf.sprintf "http://127.0.0.1:%d%s" port p in
        let c1 = Httpc_async.create () in
        let* () = fetch c1 (url "/hello") in
        let* () =
          fetch ~meth:`POST ~body:(Httpc_async.String "payload") c1
            (url "/echo")
        in
        let* () = fetch c1 (url "/stream") in
        Httpc_async.close c1;
        let c2 =
          Httpc_async.create
            ~config:{ C.default_config with protocols = [ `Http2_cleartext ] }
            ()
        in
        let* () = fetch c2 (url "/h2c") in
        let* () =
          fetch ~meth:`POST ~body:(Httpc_async.String "h2-body") c2
            (url "/echo")
        in
        Httpc_async.close c2;
        return ())
  in
  print "== ocaml-tls HTTPS HTTP/1.1";
  let* () =
    with_server ~tls:(server_tls [ "http/1.1" ]) (fun ~port ~server:_ ->
        let c = Httpc_async.create ~tls:client_tls () in
        let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/tls1" port) in
        Httpc_async.close c;
        return ())
  in
  print "== ocaml-tls HTTPS HTTP/2";
  with_server
    ~tls:(server_tls [ "h2"; "http/1.1" ])
    (fun ~port ~server:_ ->
      let c = Httpc_async.create ~tls:client_tls () in
      let* () = fetch c (Printf.sprintf "https://127.0.0.1:%d/tls2" port) in
      let* () =
        fetch ~meth:`POST ~body:(Httpc_async.String "sec") c
          (Printf.sprintf "https://127.0.0.1:%d/echo" port)
      in
      Httpc_async.close c;
      return ())

let () =
  Deferred.upon (main ()) (fun () -> Async_unix.Shutdown.shutdown 0);
  Core.never_returns (Async_unix.Scheduler.go ())
