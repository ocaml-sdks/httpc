(** httpc with Eio: {!Httpc.Client.S} over Eio's sockets, timers and
    fibres.

    {[
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let client =
        Httpc_eio.create ~sw ~net:(Eio.Stdenv.net env)
          ~clock:(Eio.Stdenv.clock env) ()
      in
      match
        Httpc_eio.send client
          { meth = "GET"; url = "https://example.com/"; headers = [];
            body = Empty }
      with
      | Ok resp -> ignore (Httpc_eio.Body.to_string resp.body)
      | Error e -> prerr_endline (Httpc.Client.error_to_string e)
    ]}

    The connections belong to the switch: they close when it ends, and
    they do not keep it open. A request is cancelled with its fibre. *)

module Runner :
  Httpc.Client.RUNNER
    with type 'a io = 'a
     and type scope =
      Eio.Switch.t
      * [ `Generic ] Eio.Net.ty Eio.Resource.t
      * float Eio.Time.clock_ty Eio.Resource.t

include Httpc.Client.S with type 'a io = 'a and type scope = Runner.scope

val default_config : unit -> Httpc.Client.config
(** {!Httpc.Client.default_config} with ocaml-tls, which checks server
    certificates against the system's CA certificates. *)

val create :
  ?config:Httpc.Client.config ->
  sw:Eio.Switch.t ->
  net:_ Eio.Net.t ->
  clock:_ Eio.Time.clock ->
  unit ->
  t
(** A client, by default with {!default_config}. *)
