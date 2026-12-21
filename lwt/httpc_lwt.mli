(** httpc with Lwt.

    This program fetches a page and prints it:

    {[
      open Lwt.Syntax

      let main () =
        let client = Httpc_lwt.create () in
        let* result =
          Httpc_lwt.with_response client
            { meth = `GET; url = "https://example.com/"; headers = [];
              body = Empty }
            (fun resp -> Httpc_lwt.Body.to_string resp.body)
        in
        match result with
        | Ok (Ok body) -> Lwt_io.print body
        | Ok (Error e) | Error e ->
            Lwt_io.eprintl (Httpc.Client.error_to_string e)

      let () = Lwt_main.run (main ())
    ]}

    The result has two layers. {!with_response} returns [Error] if the
    request fails, and otherwise [Ok] with what the function returned.
    Here the function returns {!Body.to_string}'s result, which is
    [Error] if the body fails to arrive. Hence [Ok (Ok body)].

    {1 Sending a body}

    A body given as a string:

    {[
      let post client json =
        Httpc_lwt.with_response client
          { meth = `POST; url = "https://example.com/items";
            headers = [ ("Content-Type", "application/json") ];
            body = String json }
          (fun resp -> Httpc_lwt.Body.to_string resp.body)
    ]}

    A large body can be sent as it is read, here from a file. With its
    length, it goes with a [Content-Length]; without one, it is sent in
    chunks.

    {[
      let upload client path =
        Lwt_io.with_file ~mode:Input path @@ fun file ->
        let* length = Lwt_io.length file in
        let next () =
          let+ chunk = Lwt_io.read ~count:65536 file in
          if chunk = "" then None else Some chunk
        in
        Httpc_lwt.with_response client
          { meth = `PUT; url = "https://example.com/files/data";
            headers = []; body = Stream { length = Some length; next } }
          (fun resp -> Lwt.return resp.status)
    ]}

    {1 Cancellation}

    To cancel a request, cancel its promise with [Lwt.cancel]. *)

(**/**)

(* The runner, for the OpenSSL drivers and the tests: not for programs, and
   it may change in any version. *)

type flow = {
  read : Bigstringaf.t -> off:int -> len:int -> int Lwt.t;  (** 0 at the end. *)
  write : string -> unit Lwt.t;  (** All of it. *)
  write_bigstring : Bigstringaf.t -> off:int -> len:int -> unit Lwt.t;
      (** All of it. *)
  finish : unit -> unit Lwt.t;
      (** Ends the output, before the socket's own is shut down: sends all of
          TLS's close_notify. *)
  shutdown : unit -> unit;  (** Starts closing, such as TLS's close_notify. *)
}
(** A secured connection, as a TLS of the runner's own gives it. *)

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
      [host] and [port], or to a proxy's tunnel to them, checking the
      server's certificate against [host], and offering [alpn]. It returns
      the secured flow, and the protocol ALPN chose. It fails with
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

type t
(** A client: a pool of connections and its configuration, shared by any
    number of requests. A client is not safe to use from several domains
    at once: make one in each domain. *)

val create :
  ?tls:Httpc.Client.tls ->
  ?certificate:Httpc.Client.certificate ->
  ?config:Httpc.Client.config ->
  unit ->
  t
(** [create ()] makes a client.

    - [tls] secures https connections. By default, ocaml-tls checks the
      servers' certificates against the system's CA certificates, and
      [create] raises [Failure] if it cannot read them.
    - [certificate] is the client certificate, for the servers that ask for
      one.
    - [config] defaults to {!Httpc.Client.default_config}.

    It also makes the program ignore [SIGPIPE] ({!ignore_sigpipe}). *)

include Httpc.Client.S with type 'a io = 'a Lwt.t and type t := t

val ignore_sigpipe : unit -> unit
(** Ignores the signal [SIGPIPE], except on Windows, so that a write to a
    connection that the server closed fails instead of killing the
    program. {!create} calls it. *)

val seed_rng : unit -> unit
(** Seeds the random number generator that ocaml-tls needs
    (Mirage_crypto_rng), from the system, unless it is seeded already.
    {!create} calls it. *)
