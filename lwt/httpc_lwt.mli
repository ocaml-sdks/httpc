(** httpc with Lwt: {!Httpc.Client.S} over Lwt_unix's sockets and timers.
    {[
      let main () =
        let client = Httpc_lwt.create () in
        Lwt.bind
          (Httpc_lwt.with_response client
             { meth = `GET; url = "https://example.com/"; headers = [];
               body = Empty }
             (fun resp -> Httpc_lwt.Body.to_string resp.body))
          (function
            | Ok (Ok body) -> Lwt_io.print body
            | Ok (Error e) | Error e ->
                prerr_endline (Httpc.Client.error_to_string e);
                Lwt.return ())
    ]}
    A request is cancelled with its promise ([Lwt.cancel]). *)

type flow = {
  read : Bigstringaf.t -> off:int -> len:int -> int Lwt.t;  (** 0 at the end. *)
  write : string -> unit Lwt.t;  (** All of it. *)
  shutdown : unit -> unit;  (** Starts closing, such as TLS's close_notify. *)
}
(** A secured connection, as a TLS of the runner's own gives it. *)

(**/**)

(* The runner, for the OpenSSL drivers and the tests: not for programs, and
   it may change in any version. *)

(** A TLS for the runner: what [Runner_tls] uses ({!Httpc.Client.type-tls}). *)
module type TLS = sig
  type config
  (** What the TLS needs from each client, such as a context. *)

  val connect :
    config ->
    host:string ->
    port:int ->
    alpn:string list ->
    Lwt_unix.file_descr ->
    (flow * string option) Lwt.t
  (** [connect config ~host ~port ~alpn fd] secures a socket connected to
      [host] and [port], or to a proxy's tunnel to them, checking the server's certificate against [host],
      and offering [alpn]. It
      returns the secured flow, and the protocol ALPN chose. It fails with
      [Failure] and a message, or the TLS library's exception. *)
end

module Make_runner (T : TLS) : sig
  type scope = { tls : T.config }

  include Httpc.Client.RUNNER with type 'a io = 'a Lwt.t and type scope := scope
end

module No_tls : TLS with type config = unit

module Runner : module type of Make_runner (No_tls)
(** Without a TLS of its own: [Runner_tls] fails. *)

(**/**)

include Httpc.Client.S with type 'a io = 'a Lwt.t and type scope = Runner.scope

val ignore_sigpipe : unit -> unit
(** Ignores the signal [SIGPIPE], except on Windows, so that a write to a
    connection that the server closed fails instead of killing the
    program. {!create} calls it. *)

val seed_rng : unit -> unit
(** Seeds Mirage_crypto_rng's generator, which ocaml-tls needs, from the
    system, unless it is seeded already. {!create} calls it. *)

val create :
  ?tls:Httpc.Client.tls ->
  ?certificate:Httpc.Client.certificate ->
  ?config:Httpc.Client.config ->
  unit ->
  t
(** A client. [tls] secures https connections: by default ocaml-tls, which checks
    server certificates against the system's CA certificates (raises
    [Failure] if they cannot be read). [certificate] is the client
    certificate shown to servers that ask for one
    ({!Httpc.Client.certificate}). [config] is
    {!Httpc.Client.default_config} by default.

    It ignores [SIGPIPE] ({!ignore_sigpipe}). *)
