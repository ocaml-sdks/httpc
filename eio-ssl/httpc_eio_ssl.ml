(* Httpc_eio with OpenSSL (ocaml-ssl, through eio-ssl) as the runner's own
   TLS: Runner_tls. *)

let init =
  let mutex = Mutex.create () and done_ = ref false in
  fun () ->
    if not !done_ then
      Mutex.protect mutex (fun () ->
          if not !done_ then (
            Ssl.init ();
            done_ := true))

(* The client certificate: the first of the chain, its key, and the
   intermediates, which OpenSSL sends after it. OpenSSL's messages do not
   quote the key. *)
let use_certificate ctx (c : Httpc.Client.certificate) =
  let fail m = failwith ("Httpc_eio_ssl: the client certificate: " ^ m) in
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
        failwith "Httpc_eio_ssl: the system's CA certificates");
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
  | Failure m -> m
  | Invalid_argument m -> m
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

(* Drains OpenSSL's per-thread error queue and returns its earliest entry. *)
let drain_errors () =
  let first = Ssl.Error.get_error () in
  let rec loop n =
    if n < 64 then
      let e = Ssl.Error.get_error () in
      if e.library_number <> 0 || e.reason_code <> 0 then loop (n + 1)
  in
  if first.library_number <> 0 || first.reason_code <> 0 then loop 0;
  first

(* At the end of the input, whether the server has sent close_notify: eio-ssl
   gives the same end without it. OpenSSL then answers another read at once,
   without the socket: with close_notify's end again, or with an error, as the
   connection has failed. The error must not stay in OpenSSL's queue, which
   all the connections share. *)
let ended_properly ssl =
  match
    Ssl.Runtime_lock.read_into_bigarray ssl
      (Bigarray.Array1.create Char C_layout 1)
      0 1
  with
  | _ -> false
  | exception Ssl.Read_error Ssl.Error_zero_return -> true
  | exception _ ->
      ignore (drain_errors () : Ssl.Error.t);
      false

(* eio-ssl gives up on a call that waited 64 times for the socket, as one
   record that comes in many segments, or leaves in many, makes it do.
   Nothing is lost then: OpenSSL goes on from there when it is called again,
   for a write with the same bytes. *)
let rec patiently f =
  match f () with v -> v | exception Eio_ssl.Exn.Too_many_polls -> patiently f

(* At most a record at a time: past one, eio-ssl would not say which bytes are
   already written. *)
let write_record flow bufs =
  match List.find_opt (fun b -> Cstruct.length b > 0) bufs with
  | None -> 0
  | Some b ->
      let b = Cstruct.sub b 0 (min (Cstruct.length b) 16384) in
      patiently (fun () -> Eio.Flow.single_write flow [ b ])

(* Direct non-blocking SSL_write via ocaml-ssl: returns exact partial byte
   counts without eio-ssl's Too_many_polls retry loop, drains OpenSSL's
   per-thread error queue on failure, and marks the connection fatal on
   SSL_ERROR_SSL / SSL_ERROR_SYSCALL so no further SSL I/O or SSL_shutdown
   occurs on the broken SSL*. *)
let ssl_write_cstruct ~is_fatal ~mark_fatal fd ssl bufs =
  match List.find_opt (fun b -> Cstruct.length b > 0) bufs with
  | None -> 0
  | Some b ->
      let off = b.Cstruct.off and len = min (Cstruct.length b) 16384 in
      (* OpenSSL holds a record not all written: if the wait is cancelled, or
         fails, SSL_shutdown must not be called. *)
      let await ready =
        try Eio_unix.Fd.use_exn "ssl_write" fd ready
        with e ->
          mark_fatal ();
          raise e
      in
      let rec loop () =
        if is_fatal () then failwith "TLS connection failed";
        match Ssl.Runtime_lock.write_bigarray ssl b.Cstruct.buffer off len with
        | n -> n
        | exception Ssl.Write_error Ssl.Error_want_write ->
            await Eio_unix.await_writable;
            loop ()
        | exception Ssl.Write_error Ssl.Error_want_read ->
            await Eio_unix.await_readable;
            loop ()
        | exception (Ssl.Write_error (Ssl.Error_ssl | Ssl.Error_syscall) as e)
          ->
            mark_fatal ();
            let err = drain_errors () in
            if err.library_number <> 0 || err.reason_code <> 0 then
              raise (Eio_ssl.Exn.Ssl_exception err)
            else raise e
        | exception e ->
            mark_fatal ();
            ignore (drain_errors () : Ssl.Error.t);
            raise e
      in
      loop ()

(* The secured flow, whose reads raise [Handshake_refused] for such an
   alert, and [Input_cut] at an end without close_notify. Once both sides have sent close_notify, eio-ssl reads the TCP
   socket itself, whose bytes are not TLS's: the end, once read, stays. *)
module Checked = struct
  type t = {
    flow : Eio.Flow.two_way_ty Eio.Resource.t;
    ssl : Ssl.socket;
    fd : Eio_unix.Fd.t;
    mutable heard : bool;
    mutable ended : bool;
    mutable fatal : bool;
  }

  let read_methods = []

  let single_read t buf =
    if t.ended then raise End_of_file;
    if t.fatal then raise Httpc.Client.Input_cut;
    match patiently (fun () -> Eio.Flow.single_read t.flow buf) with
    | n ->
        if n > 0 then t.heard <- true;
        n
    | exception End_of_file ->
        t.ended <- true;
        if ended_properly t.ssl then raise End_of_file
        else (
          t.fatal <- true;
          raise Httpc.Client.Input_cut)
    | exception
        Eio_ssl.Exn.Ssl_exception { library_number = 0; reason_code = 0; _ } ->
        (* The socket's error, such as a reset, and not OpenSSL's. *)
        ignore (drain_errors () : Ssl.Error.t);
        t.fatal <- true;
        t.ended <- true;
        raise Httpc.Client.Input_cut
    | exception (Eio_ssl.Exn.Ssl_exception e as exn) -> (
        ignore (drain_errors () : Ssl.Error.t);
        t.fatal <- true;
        match refusal t.ssl ~heard:t.heard e with
        | Some refused -> raise refused
        | None -> raise exn)
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e ->
        ignore (drain_errors () : Ssl.Error.t);
        t.fatal <- true;
        raise e

  let single_write t bufs =
    ssl_write_cstruct
      ~is_fatal:(fun () -> t.fatal)
      ~mark_fatal:(fun () -> t.fatal <- true)
      t.fd t.ssl bufs

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src

  (* [`Send] sends close_notify whole, which a full socket holds back;
     [`All], for closing, tries once. Never invoke SSL_shutdown after a fatal
     SSL error. *)
  let rec shutdown t cmd =
    if t.fatal then ()
    else
      match Eio.Flow.shutdown t.flow cmd with
      | () -> ()
      | exception Ssl.Connection_error Ssl.Error_want_write when cmd = `Send ->
          (* Not [Ssl.file_descr_of_socket]'s, which is no descriptor on
             Windows. *)
          (try Eio_unix.Fd.use_exn "close_notify" t.fd Eio_unix.await_writable
           with e ->
             t.fatal <- true;
             raise e);
          shutdown t cmd
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e ->
          t.fatal <- true;
          ignore (drain_errors () : Ssl.Error.t);
          raise e
end

let checked =
  let handler = Eio.Flow.Pi.two_way (module Checked) in
  fun ~fd flow ssl : Eio.Flow.two_way_ty Eio.Resource.t ->
    Eio.Resource.T
      ( { Checked.flow; ssl; fd; heard = false; ended = false; fatal = false },
        handler )

module Openssl = struct
  type tag = [ `Generic | `Unix ]
  type config = { ctx : Ssl.context Lazy.t }

  let connect { ctx } ~host ~port:_ ~alpn socket =
    match
      ignore (drain_errors () : Ssl.Error.t);
      let c = Eio_ssl.Context.create ~ctx:(Lazy.force ctx) socket in
      let ssl = Eio_ssl.Context.ssl_socket c in
      (match Unix.inet_addr_of_string host with
      | _ -> Ssl.set_ip ssl host
      | exception Failure _ ->
          Ssl.set_client_SNI_hostname ssl host;
          Ssl.set_hostflags ssl [ Ssl.No_partial_wildcards ];
          Ssl.set_host ssl host);
      if alpn <> [] then Ssl.set_alpn_protos ssl alpn;
      let flow = patiently (fun () -> Eio_ssl.connect c) in
      check_peer ssl;
      ( checked ~fd:(Eio_unix.Net.fd socket)
          (flow :> Eio.Flow.two_way_ty Eio.Resource.t)
          ssl,
        Ssl.get_negotiated_alpn_protocol ssl )
    with
    | res -> res
    | exception (Eio.Cancel.Cancelled _ as e) ->
        ignore (drain_errors () : Ssl.Error.t);
        raise e
    | exception e ->
        ignore (drain_errors () : Ssl.Error.t);
        failwith ("TLS: " ^ message e)
end

let openssl ctx = { Openssl.ctx = Lazy.from_val ctx }

module Runner = Httpc_eio.Make_runner (Openssl)
include Httpc.Client.Make (Runner)

(* The context: the caller's, or one made once a connection needs it, or
   at once with the configuration's certificate, so that a certificate
   that OpenSSL does not take fails here. *)
let make_context ~tls ~certificate ctx =
  match (ctx, certificate, (tls : Httpc.Client.tls)) with
  | Some _, Some _, Runner_tls ->
      invalid_arg
        "Httpc_eio_ssl.create: a client certificate and a context: give the \
         certificate to the context ([context ~certificate])"
  | Some c, _, _ -> Lazy.from_val c
  | None, Some certificate, Runner_tls ->
      Lazy.from_val (context ~certificate ())
  | None, _, _ -> lazy (context ())

let create ?(tls = Httpc.Client.Runner_tls) ?certificate ?config ?on_error
    ?on_event ?context:ctx ~sw ~net ~clock () =
  (match tls with
  | Ocaml_tls _ | Ocaml_tls_deferred _ -> Httpc_eio.seed_rng ()
  | _ -> ());
  (* The switch does not keep a client that the program has closed. *)
  let forget = ref ignore in
  let tasks = Navette_eio_tasks.create sw in
  let c =
    create ~tls ?certificate ?config ?on_error ?on_event
      ~on_close:(fun () -> !forget ())
      ~alive:(fun () -> Navette_eio_tasks.try_fork tasks ignore)
      {
        Runner.tasks;
        net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t;
        clock :> float Eio.Time.clock_ty Eio.Resource.t;
        tls = { ctx = make_context ~tls ~certificate ctx };
      }
  in
  let hook = Eio.Switch.on_release_cancellable sw (fun () -> close c) in
  (forget := fun () -> Eio.Switch.remove_hook hook);
  c
