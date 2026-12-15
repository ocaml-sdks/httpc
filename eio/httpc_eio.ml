module Runner = struct
  type 'a io = 'a

  let return x = x
  let bind x f = f x
  let fail = raise

  let catch f h =
    match f () with
    | v -> v
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e -> h e

  let wait register =
    let p, r = Eio.Promise.create () in
    let undo =
      register (fun v -> ignore (Eio.Promise.try_resolve r v : bool))
    in
    match Eio.Promise.await p with
    | v -> v
    | exception (Eio.Cancel.Cancelled _ as e) ->
        undo ();
        raise e

  type scope =
    Eio.Switch.t
    * [ `Generic ] Eio.Net.ty Eio.Resource.t
    * float Eio.Time.clock_ty Eio.Resource.t

  let now = Unix.gettimeofday

  let spawn ((sw, _, _) : scope) f =
    Eio.Fiber.fork_daemon ~sw (fun () ->
        f ();
        `Stop_daemon)

  let timer ((sw, _, clock) : scope) d f =
    let cancelled = ref false in
    let context = ref None in
    Eio.Fiber.fork_daemon ~sw (fun () ->
        (try
           Eio.Cancel.sub (fun c ->
               context := Some c;
               if not !cancelled then (
                 Eio.Time.sleep clock d;
                 if not !cancelled then f ()))
         with Eio.Cancel.Cancelled _ when !cancelled -> ());
        `Stop_daemon);
    fun () ->
      if not !cancelled then (
        cancelled := true;
        Option.iter (fun c -> Eio.Cancel.cancel c Exit) !context)

  type socket = {
    flow : [ `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t;
    release : unit Eio.Promise.u;
    mutable closed : bool;
  }

  let message = function
    | Failure m -> m
    | Eio.Io _ as e -> Fmt.str "%a" Eio.Exn.pp e
    | e -> Printexc.to_string e

  (* The socket belongs to a switch of its own, in a fibre of the scope's
     switch, released when the socket is closed or the scope's switch
     ends. *)
  let connect_one (sw, net, _) addr =
    let ready, set_ready = Eio.Promise.create () in
    let released, release = Eio.Promise.create () in
    Eio.Fiber.fork_daemon ~sw (fun () ->
        (try
           Eio.Switch.run (fun sw ->
               match Eio.Net.connect ~sw net addr with
               | flow ->
                   Eio.Promise.resolve set_ready (Ok flow);
                   Eio.Promise.await released
               | exception (Eio.Cancel.Cancelled _ as e) -> raise e
               | exception e -> Eio.Promise.resolve set_ready (Error e))
         with
        | Eio.Cancel.Cancelled _ as e ->
            ignore (Eio.Promise.try_resolve set_ready (Error e) : bool);
            raise e
        | e -> ignore (Eio.Promise.try_resolve set_ready (Error e) : bool));
        `Stop_daemon);
    match Eio.Promise.await ready with
    | Ok flow -> { flow; release; closed = false }
    | Error (Eio.Cancel.Cancelled _ as e) -> raise e
    | Error e -> failwith (message e)

  (* The addresses in order, until one connects. *)
  let connect ((_, net, _) as scope) ~host ~port =
    let addresses =
      match
        Eio.Net.getaddrinfo_stream ~service:(string_of_int port) net host
      with
      | l -> l
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e -> failwith (host ^ ": " ^ message e)
    in
    let rec any = function
      | [] -> failwith (host ^ ": no address")
      | [ addr ] -> connect_one scope addr
      | addr :: rest -> (
          match connect_one scope addr with
          | s -> s
          | exception (Eio.Cancel.Cancelled _ as e) -> raise e
          | exception _ -> any rest)
    in
    any addresses

  let connect_tls _ ~host:_ ~port:_ ~alpn:_ =
    failwith "httpc-eio has no TLS of its own: use Ocaml_tls"

  let read s buf ~off ~len =
    if s.closed then 0
    else
      match Eio.Flow.single_read s.flow (Cstruct.of_bigarray buf ~off ~len) with
      | n -> n
      | exception End_of_file -> 0
      | exception Eio.Io _ when s.closed -> 0
      | exception (Eio.Io _ as e) -> failwith (message e)

  let write s strings =
    match Eio.Flow.write s.flow (List.map Cstruct.of_string strings) with
    | () -> ()
    | exception (Eio.Io _ as e) -> failwith (message e)

  let close s =
    if not s.closed then (
      s.closed <- true;
      (* The socket's switch may have ended already. *)
      (try Eio.Flow.shutdown s.flow `All
       with Eio.Io _ | Invalid_argument _ -> ());
      ignore (Eio.Promise.try_resolve s.release () : bool))
end

include Httpc.Client.Make (Runner)

(* ocaml-tls needs Mirage_crypto_rng's generator. *)
let seed_rng =
  let seeded = ref false in
  fun () ->
    if not !seeded then (
      seeded := true;
      match Mirage_crypto_rng.generate 1 with
      | _ -> ()
      | exception _ -> Mirage_crypto_rng_unix.use_default ())

let default_config () =
  match Ca_certs.authenticator () with
  | Ok a -> { Httpc.Client.default_config with tls = Ocaml_tls a }
  | Error (`Msg m) -> failwith ("httpc-eio: the system's CA certificates: " ^ m)

let create ?config ~sw ~net ~clock () =
  seed_rng ();
  let config = match config with Some c -> c | None -> default_config () in
  create ~config
    ( sw,
      (net :> [ `Generic ] Eio.Net.ty Eio.Resource.t),
      (clock :> float Eio.Time.clock_ty Eio.Resource.t) )
