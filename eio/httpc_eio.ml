module type TLS = sig
  type tag = private [> `Generic ]
  type config

  val connect :
    config ->
    host:string ->
    port:int ->
    alpn:string list ->
    tag Eio.Net.stream_socket_ty Eio.Resource.t ->
    Eio.Flow.two_way_ty Eio.Resource.t * string option * (unit -> unit)
end

module No_tls = struct
  type tag = [ `Generic ]
  type config = unit

  let connect () ~host:_ ~port:_ ~alpn:_ _ =
    failwith "httpc-eio has no TLS of its own: use Ocaml_tls"
end

module Make_runner (T : TLS) = struct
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

  type scope = {
    sw : Eio.Switch.t;
    net : T.tag Eio.Net.ty Eio.Resource.t;
    clock : float Eio.Time.clock_ty Eio.Resource.t;
    tls : T.config;
  }

  let now = Unix.gettimeofday

  let spawn { sw; _ } f =
    Eio.Fiber.fork_daemon ~sw (fun () ->
        f ();
        `Stop_daemon)

  let timer { sw; clock; _ } d f =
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
    flow : Eio.Flow.two_way_ty Eio.Resource.t;
    tcp : Eio.Flow.two_way_ty Eio.Resource.t;
        (* The TCP socket, under the TLS that [flow] may add. *)
    release : unit Eio.Promise.u;
    after_read : unit -> unit;
    mutable closed : bool;
  }

  let message = function
    | Failure m -> m
    | End_of_file -> "the connection closed"
    | Eio.Io _ as e -> Fmt.str "%a" Eio.Exn.pp e
    | e -> Printexc.to_string e

  (* The socket belongs to a switch of its own, in a fibre of the scope's
     switch, released when the socket is closed or the scope's switch
     ends. The function given to [on_cancel] stops the connection while it
     is being made. *)
  let connect_one { sw; net; _ } addr ~on_cancel =
    let ready, set_ready = Eio.Promise.create () in
    let released, release = Eio.Promise.create () in
    let stopped = ref false and context = ref None in
    on_cancel (fun () ->
        if not !stopped then (
          stopped := true;
          Option.iter (fun c -> Eio.Cancel.cancel c Exit) !context));
    Eio.Fiber.fork_daemon ~sw (fun () ->
        (try
           Eio.Switch.run (fun sw ->
               match
                 Eio.Cancel.sub (fun c ->
                     context := Some c;
                     if !stopped then failwith "cancelled";
                     Eio.Net.connect ~sw net addr)
               with
               | exception Eio.Cancel.Cancelled _ when !stopped ->
                   Eio.Promise.resolve set_ready (Error (Failure "cancelled"))
               | flow ->
                   context := None;
                   (* Requests are written whole: Nagle's algorithm would
                      only hold back the next one, or an HTTP/2 frame,
                      until the server acknowledges the last. *)
                   (match Eio_unix.Resource.fd_opt flow with
                   | Some fd -> (
                       try
                         Eio_unix.Fd.use_exn "TCP_NODELAY" fd (fun fd ->
                             Unix.setsockopt fd Unix.TCP_NODELAY true)
                       with Unix.Unix_error _ -> ())
                   | None -> ());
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
    | Ok flow -> (flow, release)
    | Error (Eio.Cancel.Cancelled _ as e) -> raise e
    | Error e -> failwith (message e)

  module Race = Httpc.Happy_eyeballs.Make (struct
    type nonrec 'a io = 'a io
    type nonrec scope = scope

    let return = return
    let bind = bind
    let catch = catch
    let wait = wait
    let spawn = spawn
    let timer = timer
  end)

  let is_ipv6 = function
    | `Tcp (ip, _) ->
        Eio.Net.Ipaddr.fold ~v4:(fun _ -> false) ~v6:(fun _ -> true) ip
    | `Unix _ -> false

  (* The host's addresses, IPv6 and IPv4 in turn, a short delay apart,
     until one connects (RFC 8305). *)
  let connect_raw ({ net; _ } as scope) ~host ~port =
    let addresses =
      match
        Eio.Net.getaddrinfo_stream ~service:(string_of_int port) net host
      with
      | l -> Httpc.Happy_eyeballs.interleave ~is_ipv6 l
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e -> failwith (host ^ ": " ^ message e)
    in
    match
      Race.connect scope ~attempt:(connect_one scope)
        ~close:(fun (_, release) ->
          ignore (Eio.Promise.try_resolve release () : bool))
        addresses
    with
    | Ok s -> s
    | Error [] -> failwith (host ^ ": no address")
    | Error errors ->
        (* The last failure. *)
        failwith (message (List.nth errors (List.length errors - 1)))

  let connect scope ~host ~port =
    let flow, release = connect_raw scope ~host ~port in
    let flow = (flow :> Eio.Flow.two_way_ty Eio.Resource.t) in
    { flow; tcp = flow; release; after_read = ignore; closed = false }

  (* TLS on the socket, by [T]: the socket is closed if it fails. *)
  let connect_tls scope ~host ~port ~alpn =
    let flow, release = connect_raw scope ~host ~port in
    match T.connect scope.tls ~host ~port ~alpn flow with
    | tls, chosen, after_read ->
        ( {
            flow = tls;
            tcp = (flow :> Eio.Flow.two_way_ty Eio.Resource.t);
            release;
            after_read;
            closed = false;
          },
          chosen )
    | exception e ->
        ignore (Eio.Promise.try_resolve release () : bool);
        raise e

  let read s buf ~off ~len =
    if s.closed then 0
    else
      match Eio.Flow.single_read s.flow (Cstruct.of_bigarray buf ~off ~len) with
      | n ->
          s.after_read ();
          n
      | exception End_of_file -> 0
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception _ when s.closed -> 0
      | exception e -> failwith (message e)

  (* Small writes go as one: a TLS of the runner's own, such as eio-ssl,
     makes a record of each buffer. *)
  let write s strings =
    let buffers =
      match strings with
      | [ _ ] | [] -> List.map Cstruct.of_string strings
      | _ ->
          let length =
            List.fold_left (fun n s -> n + String.length s) 0 strings
          in
          if length <= 65536 then
            [ Cstruct.of_string (String.concat "" strings) ]
          else List.map Cstruct.of_string strings
    in
    match Eio.Flow.write s.flow buffers with
    | () -> ()
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e -> failwith (message e)

  (* TLS's close, then TCP's, which also wakes a read in progress. The
     socket's switch may have ended already. *)
  let close s =
    if not s.closed then (
      s.closed <- true;
      let shutdown flow =
        try Eio.Flow.shutdown flow `All with
        | Eio.Cancel.Cancelled _ as e -> raise e
        | _ -> ()
      in
      shutdown s.flow;
      if s.tcp != s.flow then shutdown s.tcp;
      ignore (Eio.Promise.try_resolve s.release () : bool))
end

module Runner = Make_runner (No_tls)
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
    {
      Runner.sw;
      net :> [ `Generic ] Eio.Net.ty Eio.Resource.t;
      clock :> float Eio.Time.clock_ty Eio.Resource.t;
      tls = ();
    }
