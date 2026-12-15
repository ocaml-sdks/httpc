(* httpc-eio with OpenSSL (ocaml-ssl, through eio-ssl) as the runner's own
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
        failwith "httpc-eio-ssl: the system's CA certificates");
  Ssl.set_verify ctx [ Ssl.Verify_peer ] None;
  ctx

let message = function
  | Failure m -> m
  | Invalid_argument m -> m
  | e -> Printexc.to_string e

module Openssl = struct
  type tag = [ `Generic | `Unix ]
  type config = Ssl.context Lazy.t

  let connect ctx ~host ~alpn socket =
    let c = Eio_ssl.Context.create ~ctx:(Lazy.force ctx) socket in
    let ssl = Eio_ssl.Context.ssl_socket c in
    (match Unix.inet_addr_of_string host with
    | _ -> Ssl.set_ip ssl host
    | exception Failure _ ->
        Ssl.set_client_SNI_hostname ssl host;
        Ssl.set_host ssl host);
    if alpn <> [] then Ssl.set_alpn_protos ssl alpn;
    match Eio_ssl.connect c with
    | flow ->
        ( (flow :> Eio.Flow.two_way_ty Eio.Resource.t),
          Ssl.get_negotiated_alpn_protocol ssl )
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e -> failwith ("TLS: " ^ message e)
end

module Runner = Httpc_eio.Make_runner (Openssl)
include Httpc.Client.Make (Runner)

let default_config = { Httpc.Client.default_config with tls = Runner_tls }

let create ?(config = default_config) ?context:ctx ~sw ~net ~clock () =
  (match config.tls with Ocaml_tls _ -> Httpc_eio.seed_rng () | _ -> ());
  create ~config
    {
      Runner.sw;
      net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t;
      clock :> float Eio.Time.clock_ty Eio.Resource.t;
      tls =
        (match ctx with Some c -> Lazy.from_val c | None -> lazy (context ()));
    }
