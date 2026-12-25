(* Httpc_lwt with OpenSSL (ocaml-ssl, through lwt_ssl) as the runner's own
   TLS: Runner_tls. *)

let init =
  let state = Atomic.make 0 in
  fun () ->
    let rec loop () =
      match Atomic.get state with
      | 2 -> ()
      | 0 ->
          if Atomic.compare_and_set state 0 1 then (
            match Ssl.init () with
            | () -> Atomic.set state 2
            | exception e ->
                Atomic.set state 0;
                raise e)
          else loop ()
      | _ -> loop ()
    in
    loop ()

(* Drains OpenSSL's per-thread error queue and returns its earliest entry. *)
(* The end of the TCP connection without close_notify: OpenSSL 3 and later
   say "unexpected eof while reading" (library SSL, reason 294); before,
   and with nothing in the queue, it is a failed system call. *)
let unexpected_eof (e : Ssl.Error.t) =
  e.library_number = 20 && e.reason_code = 294

let drain_errors () =
  let first = Ssl.Error.get_error () in
  let rec loop n =
    if n < 64 then
      let e = Ssl.Error.get_error () in
      if e.library_number <> 0 || e.reason_code <> 0 then loop (n + 1)
  in
  if first.library_number <> 0 || first.reason_code <> 0 then loop 0;
  first

(* The client certificate: the first of the chain, its key, and the
   intermediates, which OpenSSL sends after it. OpenSSL's messages do not
   quote the key. *)
let use_certificate ctx (c : Httpc.Client.certificate) =
  let fail m = failwith ("Httpc_lwt_ssl: the client certificate: " ^ m) in
  match c.chain with
  | [] -> fail "no certificate"
  | first :: intermediates -> (
      match
        Ssl.use_certificate_from_string ctx
          (X509.Certificate.encode_pem first)
          (X509.Private_key.encode_pem c.key);
        List.iter
          (fun i ->
            Ssl.add_extra_chain_cert ctx (X509.Certificate.encode_pem i))
          intermediates
      with
      | () -> ()
      | exception Ssl.Certificate_error m -> fail m
      | exception Ssl.Private_key_error m -> fail m
      | exception Ssl.Unmatching_keys -> fail "the key is not the certificate's"
      )

let configure ?ca_file ctx =
  init ();
  Ssl.set_min_protocol_version ctx Ssl.TLSv1_2;
  (* Security level 2 whatever the system's configuration (RSA keys of
     2048 bits, no SHA-1), and ECDHE+AEAD only before TLS 1.3 (matching
     ocaml-tls and RFC 9113 §9.2.2). *)
  Ssl.set_cipher_list ctx "ECDHE+AESGCM:ECDHE+CHACHA20:@SECLEVEL=2";
  (match ca_file with
  | Some file -> Ssl.load_verify_locations ctx file ""
  | None ->
      if not (Ssl.set_default_verify_paths ctx) then
        failwith "Httpc_lwt_ssl: the system's CA certificates");
  Ssl.set_verify ctx [ Ssl.Verify_peer ] None

let context ?ca_file ?certificate () =
  init ();
  let ctx =
    Ssl.create_context (Ssl.SSLv23 [@alert "-deprecated"]) Ssl.Client_context
  in
  configure ?ca_file ctx;
  Option.iter (use_certificate ctx) certificate;
  ctx

(* After the handshake, whatever the context: a certificate from the
   server, which OpenSSL checked against the CA certificates and the name
   or address ([Ssl.set_host], [Ssl.set_ip]). OpenSSL checks it and keeps
   the result even when the context does not ask it to verify the peer:
   a context without CA certificates fails here. *)
let check_peer ssl =
  (match Ssl.get_certificate ssl with
  | _ -> ()
  | exception Ssl.Certificate_error _ ->
      failwith "the server sent no certificate");
  match Ssl.get_verify_result ssl with
  | 0 -> ()
  | n -> failwith ("the server's certificate: " ^ Ssl.get_verify_error_string n)

let message = function
  | Failure m | Invalid_argument m -> m
  | e -> Printexc.to_string e

(* With TLS 1.3, a server that refuses the client's certificate, or wants
   one and gets none, sends its alert after OpenSSL saw the handshake end:
   it comes in place of the first bytes read. OpenSSL's reason for an
   alert received is its number plus 1000 (SSL_AD_REASON_OFFSET), in its
   library SSL (20). *)
let refusal ssl ~heard (e : Ssl.Error.t) =
  if
    (not heard)
    && Ssl.version ssl = Ssl.TLSv1_3
    && e.library_number = 20 && e.reason_code > 1000
    && Httpc.Connection.handshake_alert (e.reason_code - 1000)
  then
    Some
      (Httpc.Client.Handshake_refused
         ("TLS: "
         ^ Option.value e.reason
             ~default:("alert " ^ string_of_int (e.reason_code - 1000))))
  else None

(* Lwt only changes the socket's mode when it next looks at it, which it does
   not do for the calls to OpenSSL made here: these would wait in a blocking
   socket, with the runtime lock. [Lwt_unix.blocking] makes the change now. *)
let set_nonblocking fd =
  Lwt_unix.set_blocking fd false;
  ignore (Lwt_unix.blocking fd : bool Lwt.t)

module Openssl = struct
  type config = { ctx : Ssl.context Lazy.t }

  let connect { ctx } ~host ~port:_ ~alpn fd =
    Lwt.catch
      (fun () ->
        set_nonblocking fd;
        let u = Lwt_ssl.embed_uninitialized_socket fd (Lazy.force ctx) in
        let ssl = Lwt_ssl.ssl_socket_of_uninitialized_socket u in
        (match Unix.inet_addr_of_string host with
        | _ -> Ssl.set_ip ssl host
        | exception Failure _ ->
            Ssl.set_client_SNI_hostname ssl host;
            Ssl.set_hostflags ssl [ Ssl.No_partial_wildcards ];
            Ssl.set_host ssl host);
        if alpn <> [] then Ssl.set_alpn_protos ssl alpn;
        ignore (drain_errors () : Ssl.Error.t);
        let fd_closed () = Lwt_unix.state fd = Lwt_unix.Closed in
        let rec handshake () =
          if fd_closed () then Lwt.fail (Failure "the connection closed")
          else
            match Ssl.Runtime_lock.connect ssl with
            | () -> Lwt.return ()
            | exception Ssl.Connection_error Ssl.Error_want_read ->
                Lwt.bind (Lwt_unix.wait_read fd) handshake
            | exception Ssl.Connection_error Ssl.Error_want_write ->
                Lwt.bind (Lwt_unix.wait_write fd) handshake
            | exception e ->
                ignore (drain_errors () : Ssl.Error.t);
                Lwt.fail e
        in
        Lwt.map
          (fun () ->
            check_peer ssl;
            let fatal = ref false in
            let wait_write_mid p k =
              Lwt.catch
                (fun () -> Lwt.bind p k)
                (function
                  | Lwt.Canceled as e ->
                      fatal := true;
                      Lwt.fail e
                  | e -> Lwt.fail e)
            in
            let rec write b off len =
              if len = 0 then Lwt.return ()
              else if !fatal || fd_closed () then
                Lwt.fail (Failure "the connection closed")
              else
                match Ssl.Runtime_lock.write ssl b off len with
                | n ->
                    if n = 0 then Lwt.fail (Failure "the connection closed")
                    else if n = len then Lwt.return ()
                    else write b (off + n) (len - n)
                | exception Ssl.Write_error Ssl.Error_want_write ->
                    wait_write_mid (Lwt_unix.wait_write fd) (fun () ->
                        write b off len)
                | exception Ssl.Write_error Ssl.Error_want_read ->
                    wait_write_mid (Lwt_unix.wait_read fd) (fun () ->
                        write b off len)
                | exception exn ->
                    fatal := true;
                    ignore (drain_errors () : Ssl.Error.t);
                    Lwt.fail exn
            in
            let rec write_bigstring b off len =
              if len = 0 then Lwt.return ()
              else if !fatal || fd_closed () then
                Lwt.fail (Failure "the connection closed")
              else
                match Ssl.Runtime_lock.write_bigarray ssl b off len with
                | n ->
                    if n = 0 then Lwt.fail (Failure "the connection closed")
                    else if n = len then Lwt.return ()
                    else write_bigstring b (off + n) (len - n)
                | exception Ssl.Write_error Ssl.Error_want_write ->
                    wait_write_mid (Lwt_unix.wait_write fd) (fun () ->
                        write_bigstring b off len)
                | exception Ssl.Write_error Ssl.Error_want_read ->
                    wait_write_mid (Lwt_unix.wait_read fd) (fun () ->
                        write_bigstring b off len)
                | exception exn ->
                    fatal := true;
                    ignore (drain_errors () : Ssl.Error.t);
                    Lwt.fail exn
            in
            (* Reads raise [Handshake_refused] for a refusal. *)
            let heard = ref false in
            (* What a read found after a full record, as it filled the
               buffer: the next read fails with it, so that the record is
               not lost. *)
            let later = ref None in
            let read buf ~off ~len =
              let rec drain_more total =
                if total >= len || !fatal || fd_closed () then total
                else
                  match
                    Ssl.Runtime_lock.read_into_bigarray ssl buf (off + total)
                      (len - total)
                  with
                  | n when n > 0 ->
                      let total = total + n in
                      if n >= 16384 && total < len then drain_more total
                      else total
                  | _ -> total
                  | exception
                      Ssl.Read_error
                        ( Ssl.Error_want_read | Ssl.Error_want_write
                        | Ssl.Error_zero_return ) ->
                      total
                  | exception Ssl.Read_error Ssl.Error_syscall ->
                      fatal := true;
                      ignore (drain_errors () : Ssl.Error.t);
                      later := Some Httpc.Client.Input_cut;
                      total
                  | exception exn ->
                      fatal := true;
                      let e = drain_errors () in
                      later :=
                        Some
                          (if unexpected_eof e then Httpc.Client.Input_cut
                           else exn);
                      total
              in
              let rec loop () =
                if len = 0 || fd_closed () then Lwt.return 0
                else if Option.is_some !later then Lwt.fail (Option.get !later)
                else if !fatal then Lwt.fail Httpc.Client.Input_cut
                else
                  match Ssl.Runtime_lock.read_into_bigarray ssl buf off len with
                  | n ->
                      if n > 0 then (
                        heard := true;
                        let total =
                          if n >= 16384 && n < len then drain_more n else n
                        in
                        Lwt.return total)
                      else Lwt.return 0
                  | exception Ssl.Read_error Ssl.Error_zero_return ->
                      Lwt.return 0
                  | exception Ssl.Read_error Ssl.Error_want_read ->
                      Lwt.bind (Lwt_unix.wait_read fd) loop
                  | exception Ssl.Read_error Ssl.Error_want_write ->
                      Lwt.bind (Lwt_unix.wait_write fd) loop
                  | exception (Ssl.Read_error Ssl.Error_ssl as exn) -> (
                      fatal := true;
                      let e = drain_errors () in
                      if unexpected_eof e then Lwt.fail Httpc.Client.Input_cut
                      else
                        match refusal ssl ~heard:!heard e with
                        | Some refused -> Lwt.fail refused
                        | None -> Lwt.fail exn)
                  | exception Ssl.Read_error Ssl.Error_syscall ->
                      fatal := true;
                      ignore (drain_errors () : Ssl.Error.t);
                      Lwt.fail Httpc.Client.Input_cut
                  | exception exn ->
                      fatal := true;
                      ignore (drain_errors () : Ssl.Error.t);
                      Lwt.fail exn
              in
              loop ()
            in
            ( {
                Httpc_lwt.read;
                write =
                  (fun str ->
                    write (Bytes.unsafe_of_string str) 0 (String.length str));
                write_bigstring = (fun b ~off ~len -> write_bigstring b off len);
                finish =
                  (fun () ->
                    (* All of close_notify, which a full socket holds back. *)
                    let rec notify () =
                      if !fatal || fd_closed () then Lwt.return ()
                      else
                        match Ssl.close_notify ssl with
                        | (_ : bool) -> Lwt.return ()
                        | exception Ssl.Connection_error Ssl.Error_want_write ->
                            Lwt.bind (Lwt_unix.wait_write fd) notify
                        | exception _ ->
                            fatal := true;
                            ignore (drain_errors ());
                            Lwt.return ()
                    in
                    notify ());
                shutdown =
                  (fun () ->
                    if (not !fatal) && not (fd_closed ()) then
                      try ignore (Ssl.close_notify ssl : bool)
                      with _ -> ignore (drain_errors () : Ssl.Error.t));
              },
              Ssl.get_negotiated_alpn_protocol ssl ))
          (handshake ()))
      (function
        | Lwt.Canceled as e -> Lwt.fail e
        | e ->
            ignore (drain_errors () : Ssl.Error.t);
            Lwt.fail (Failure ("TLS: " ^ message e)))
end

let openssl ctx = { Openssl.ctx = Lazy.from_val ctx }

module Runner = Httpc_lwt.Make_runner (Openssl)
include Httpc.Client.Make (Runner)

(* The context: the caller's, or one made once a connection needs it, or
   at once with the configuration's certificate, so that a certificate
   that OpenSSL does not take fails here. *)
let make_context ~tls ~certificate ctx =
  match (ctx, certificate, (tls : Httpc.Client.tls)) with
  | Some _, Some _, Runner_tls ->
      invalid_arg
        "Httpc_lwt_ssl.create: a client certificate and a context: give the \
         certificate to the context ([context ~certificate])"
  | Some c, _, _ -> Lazy.from_val c
  | None, Some certificate, Runner_tls ->
      Lazy.from_val (context ~certificate ())
  | None, _, _ -> lazy (context ())

let create ?(tls = Httpc.Client.Runner_tls) ?certificate ?config ?on_error
    ?on_event ?context:ctx () =
  Httpc_lwt.ignore_sigpipe ();
  (match tls with
  | Ocaml_tls _ | Ocaml_tls_deferred _ -> Httpc_lwt.seed_rng ()
  | _ -> ());
  create ~tls ?certificate ?config ?on_error ?on_event
    { Runner.tls = { ctx = make_context ~tls ~certificate ctx } }
