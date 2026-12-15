(* httpc-lwt with OpenSSL (ocaml-ssl, through lwt_ssl) as the runner's own
   TLS: Runner_tls. *)

let init = lazy (Ssl.init ())

let context ?ca_file () =
  Lazy.force init;
  let ctx =
    Ssl.create_context (Ssl.SSLv23 [@alert "-deprecated"]) Ssl.Client_context
  in
  Ssl.set_min_protocol_version ctx Ssl.TLSv1_2;
  (match ca_file with
  | Some file -> Ssl.load_verify_locations ctx file ""
  | None ->
      if not (Ssl.set_default_verify_paths ctx) then
        failwith "httpc-lwt-ssl: the system's CA certificates");
  Ssl.set_verify ctx [ Ssl.Verify_peer ] None;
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
            ( {
                Httpc_lwt.read =
                  (fun buf ~off ~len -> Lwt_ssl.read_bytes s buf off len);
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

let create ?(config = default_config) ?context:ctx () =
  Httpc_lwt.ignore_sigpipe ();
  (match config.tls with Ocaml_tls _ -> Httpc_lwt.seed_rng () | _ -> ());
  create ~config
    {
      Runner.tls =
        {
          ctx =
            (match ctx with
            | Some c -> Lazy.from_val c
            | None -> lazy (context ()));
          sessions = Sessions.create ();
        };
    }
