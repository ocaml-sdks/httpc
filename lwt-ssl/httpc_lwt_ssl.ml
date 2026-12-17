(* httpc-lwt with OpenSSL (ocaml-ssl, through lwt_ssl) as the runner's own
   TLS: Runner_tls. *)

let init = lazy (Ssl.init ())

(* The client certificate: the first of the chain, its key, and the
   intermediates, which OpenSSL sends after it. OpenSSL's messages do not
   quote the key. *)
let use_certificate ctx (c : Httpc.Client.certificate) =
  let fail m = failwith ("httpc-lwt-ssl: the client certificate: " ^ m) in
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

let context ?ca_file ?certificate () =
  Lazy.force init;
  let ctx =
    Ssl.create_context (Ssl.SSLv23 [@alert "-deprecated"]) Ssl.Client_context
  in
  Ssl.set_min_protocol_version ctx Ssl.TLSv1_2;
  (* Security level 2 whatever the system's configuration (RSA keys of
     2048 bits, no SHA-1), and no finite-field Diffie-Hellman before TLS
     1.3, where the server chooses the group: as httpc does with
     ocaml-tls. *)
  Ssl.set_cipher_list ctx "DEFAULT:!kDHE:@SECLEVEL=2";
  (* OpenSSL reads a record's header and its body in two system calls;
     with read-ahead, it reads as much as the socket has. The driver calls
     SSL_read before it waits for the socket, so no byte that OpenSSL
     has read ahead waits for more to come. *)
  Ssl.set_read_ahead ctx true;
  (match ca_file with
  | Some file -> Ssl.load_verify_locations ctx file ""
  | None ->
      if not (Ssl.set_default_verify_paths ctx) then
        failwith "httpc-lwt-ssl: the system's CA certificates");
  Ssl.set_verify ctx [ Ssl.Verify_peer ] None;
  Option.iter (use_certificate ctx) certificate;
  ctx

let message = function
  | Failure m | Invalid_argument m -> m
  | e -> Printexc.to_string e

(* Sessions to resume, by host and port, the newest last: each is offered
   to one connection only, as a TLS 1.3 ticket should be. *)
module Sessions = struct
  type t = (string, Ssl.session list) Hashtbl.t

  let create () : t = Hashtbl.create 16
  let most = 4
  let key ~host ~port = host ^ ":" ^ string_of_int port

  let take t k =
    match List.rev (Option.value (Hashtbl.find_opt t k) ~default:[]) with
    | [] -> None
    | s :: older ->
        Hashtbl.replace t k (List.rev older);
        Some s

  let add t k s =
    let l = Option.value (Hashtbl.find_opt t k) ~default:[] @ [ s ] in
    Hashtbl.replace t k (if List.length l > most then List.tl l else l)

  (* Before the handshake: the socket gives its new sessions as they come,
     each ticket of a TLS 1.3 server included, and offers the newest session
     still resumable, if any. OpenSSL marks a session as no longer resumable
     when its connection ends badly, and refuses one made with another
     protocol version. The function does not hold the socket, which would
     then never be freed. *)
  let prepare t k ssl =
    Ssl.set_session_callback ssl (fun s -> add t k s);
    let rec offer () =
      match take t k with
      | Some s when Ssl.session_is_resumable s -> (
          try
            Ssl.set_session ssl s;
            Some s
          with Invalid_argument _ -> offer ())
      | Some _ -> offer ()
      | None -> None
    in
    offer ()

  (* After the handshake: a TLS 1.2 session that was resumed may be resumed
     again, and no new session comes then. A TLS 1.3 session is offered
     once: the server's new tickets, if any, take its place. *)
  let resumed t k ssl offered =
    if Ssl.session_reused ssl && Ssl.version ssl <> Ssl.TLSv1_3 then
      Option.iter (add t k) offered
end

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

module Openssl = struct
  type config = { ctx : Ssl.context Lazy.t; sessions : Sessions.t }

  let connect { ctx; sessions } ~host ~port ~alpn fd =
    Lwt.catch
      (fun () ->
        let u = Lwt_ssl.embed_uninitialized_socket fd (Lazy.force ctx) in
        let ssl = Lwt_ssl.ssl_socket_of_uninitialized_socket u in
        let k = Sessions.key ~host ~port in
        let offered = Sessions.prepare sessions k ssl in
        (match Unix.inet_addr_of_string host with
        | _ -> Ssl.set_ip ssl host
        | exception Failure _ ->
            Ssl.set_client_SNI_hostname ssl host;
            Ssl.set_host ssl host);
        if alpn <> [] then Ssl.set_alpn_protos ssl alpn;
        Lwt.map
          (fun s ->
            Sessions.resumed sessions k ssl offered;
            let rec write b off len =
              if len = 0 then Lwt.return ()
              else
                Lwt.bind (Lwt_ssl.write s b off len) (fun n ->
                    write b (off + n) (len - n))
            in
            (* Reads raise [Handshake_refused] for a refusal. *)
            let heard = ref false in
            let read buf ~off ~len =
              Lwt.catch
                (fun () ->
                  Lwt.map
                    (fun n ->
                      heard := true;
                      n)
                    (Lwt_ssl.read_bytes s buf off len))
                (function
                  | Ssl.Read_error Ssl.Error_ssl as exn -> (
                      match
                        refusal ssl ~heard:!heard (Ssl.Error.get_error ())
                      with
                      | Some refused -> Lwt.fail refused
                      | None -> Lwt.fail exn)
                  | exn -> Lwt.fail exn)
            in
            ( {
                Httpc_lwt.read;
                write =
                  (fun str ->
                    write (Bytes.unsafe_of_string str) 0 (String.length str));
                shutdown =
                  (fun () ->
                    try ignore (Ssl.close_notify ssl : bool) with _ -> ());
              },
              Ssl.get_negotiated_alpn_protocol ssl ))
          (Lwt_ssl.ssl_perform_handshake u))
      (function
        | Lwt.Canceled as e -> Lwt.fail e
        | e -> Lwt.fail (Failure ("TLS: " ^ message e)))
end

module Runner = Httpc_lwt.Make_runner (Openssl)
include Httpc.Client.Make (Runner)

let default_config = { Httpc.Client.default_config with tls = Runner_tls }

(* The context: the caller's, or one made once a connection needs it, or
   at once with the configuration's certificate, so that a certificate
   that OpenSSL does not take fails here. *)
let make_context (config : Httpc.Client.config) ctx =
  match (ctx, config.certificate, config.tls) with
  | Some _, Some _, Runner_tls ->
      invalid_arg
        "Httpc_lwt_ssl.create: a client certificate in the configuration, and \
         a context: give the certificate to the context ([context \
         ~certificate])"
  | Some c, _, _ -> Lazy.from_val c
  | None, Some certificate, Runner_tls ->
      Lazy.from_val (context ~certificate ())
  | None, _, _ -> lazy (context ())

let create ?(config = default_config) ?context:ctx () =
  Httpc_lwt.ignore_sigpipe ();
  (match config.tls with Ocaml_tls _ -> Httpc_lwt.seed_rng () | _ -> ());
  create ~config
    {
      Runner.tls =
        { ctx = make_context config ctx; sessions = Sessions.create () };
    }
