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

module Openssl = struct
  type config = Ssl.context Lazy.t

  let connect ctx ~host ~alpn fd =
    Lwt.catch
      (fun () ->
        let u = Lwt_ssl.embed_uninitialized_socket fd (Lazy.force ctx) in
        let ssl = Lwt_ssl.ssl_socket_of_uninitialized_socket u in
        (match Unix.inet_addr_of_string host with
        | _ -> Ssl.set_ip ssl host
        | exception Failure _ ->
            Ssl.set_client_SNI_hostname ssl host;
            Ssl.set_host ssl host);
        if alpn <> [] then Ssl.set_alpn_protos ssl alpn;
        Lwt.map
          (fun s ->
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
        (match ctx with Some c -> Lazy.from_val c | None -> lazy (context ()));
    }
