module type RUNNER = Runner.S

type protocol = [ `Http1 | `Http2 ]
type tls_proxy = No_tls_proxy | Https_only | Proto_header of string

type config = {
  protocols : protocol list;
  max_concurrent_streams : int;
  max_resets : int;
  stream_window : int;
  connection_window : int;
  max_connections : int;
  max_target : int;
  max_headers : int;
  header_timeout : float;
  idle_timeout : float;
  read_timeout : float;
  write_timeout : float;
  min_data_rate : int;
  tls_proxy : tls_proxy;
  tls_tracing : bool;
}

let default_config =
  {
    protocols = [ `Http1; `Http2 ];
    max_concurrent_streams = 100;
    max_resets = 1000;
    stream_window = 1024 * 1024;
    connection_window = 4 * 1024 * 1024;
    max_connections = 1024;
    max_target = Connection.default_max_target;
    max_headers = Connection.default_max_headers;
    header_timeout = 10.;
    idle_timeout = 60.;
    read_timeout = 30.;
    write_timeout = 30.;
    min_data_rate = 0;
    tls_proxy = No_tls_proxy;
    tls_tracing = false;
  }

(* Whether a client's request came over TLS, given whether the connection is.
   A proxy may add its value to one that the client sent: every value must
   then be https, so that the client's cannot pass for the proxy's. Some
   proxies write wss for a WebSocket handshake. *)
let request_https tls_proxy ~https headers =
  match tls_proxy with
  | No_tls_proxy -> https
  | Https_only -> true
  | Proto_header name -> (
      match
        Navette_kit.Headers.get_all headers name
        |> List.concat_map (String.split_on_char ',')
      with
      | [] -> false
      | values ->
          List.for_all
            (fun v ->
              match String.lowercase_ascii (String.trim v) with
              | "https" | "wss" -> true
              | _ -> false)
            values)

type error = [ `Timeout | `Closed of string | `Too_large of int ]

type encoder_stream = Compress.encoder_stream = {
  feed : string -> string option;
  finish : unit -> string option;
  close : unit -> unit;
}

type encoder = Compress.encoder = {
  encoding : string;
  compress_string : string -> string;
  create_stream : unit -> encoder_stream;
}

type refusal = Connection.refusal =
  | Refused_request of {
      status : int;
      meth : string option;
      target : string option;
    }
  | Refused_connection of string
  | Slow_client of {
      during : [ `Handshake | `Headers | `Body | `Response ];
      meth : string option;
      target : string option;
    }

type refused_request = {
  peer : Unix.sockaddr option;
  status : int;
  meth : string option;
  target : string option;
}

type sent = { status : int; bytes : int; complete : bool }

let error_to_string = function
  | `Timeout -> "timeout: the client was too slow"
  | `Closed m -> m
  | `Too_large max ->
      Printf.sprintf "the request's body is larger than %d bytes" max

(* Values of any types, each under a key of its type. *)
module Context = struct
  type _ id = ..

  module type KEY = sig
    type a
    type _ id += Id : a id
  end

  type 'a key = (module KEY with type a = 'a)
  type binding = Binding : 'a key * 'a -> binding
  type t = binding list

  let key (type v) () : v key =
    (module struct
      type a = v
      type _ id += Id : a id
    end)

  let value (type a) ((module K) : a key) (Binding ((module L), v)) : a option =
    match L.Id with K.Id -> Some v | _ -> None

  let empty = []
  let find k t = List.find_map (value k) t

  (* The values of [t], then those of [under] that it does not have. *)
  let over ~under t = if under = [] then t else t @ under

  let add k v t =
    Binding (k, v) :: List.filter (fun b -> Option.is_none (value k b)) t
end

type admission =
  | Refuse
  | Admit of { context : Context.t; on_close : unit -> unit }

let admit ?(context = Context.empty) ?(on_close = ignore) () =
  Admit { context; on_close }

(* The connections that share a limit, and making room, once it is reached. A
   driver holds the next connection, which it has accepted, until one closes,
   and accepts no other meanwhile: they wait in the system's queue. As long as
   one is held, the pool closes a connection that waits for a request, the one
   that has waited the longest, but not in its first second: a client that has
   just connected, or got its response, may be about to send a request. *)
module Pool = struct
  type entry = {
    id : int;
    mutable unused_since : unit -> float option;
    mutable make_way : unit -> unit;
    mutable leaving : bool; (* [make_way] was called *)
  }

  type waiter = {
    go : unit -> unit;
    over : unit -> bool; (* its server takes no more connections *)
    now : unit -> float;
    timer : float -> (unit -> unit) -> unit -> unit;
  }

  type t = {
    mutable max : int;
    entries : (int, entry) Hashtbl.t;
    mutable leaving : int; (* the entries that are *)
    mutable next_id : int;
    mutable waiters : waiter list; (* the first to come first *)
    mutable stop_timer : (unit -> unit) option;
  }

  let grace = 1.

  let create ~max_connections () =
    if max_connections < 1 then
      invalid_arg "Httpd.Server.Pool.create: max_connections must be >= 1";
    {
      max = max_connections;
      entries = Hashtbl.create 64;
      leaving = 0;
      next_id = 0;
      waiters = [];
      stop_timer = None;
    }

  let connections p = Hashtbl.length p.entries
  let has_room p = connections p < p.max
  let has_waiters p = p.waiters <> []

  let stop_timer p =
    Option.iter (fun stop -> stop ()) p.stop_timer;
    p.stop_timer <- None

  (* Closes unused connections, if it takes that to let in those that wait. *)
  let rec make_room p =
    match p.waiters with
    | { now; timer; _ } :: _
      when p.stop_timer = None
           && (not (has_room p))
           && connections p - p.leaving + List.length p.waiters > p.max -> (
        let oldest =
          Hashtbl.fold
            (fun _ (e : entry) oldest ->
              match if e.leaving then None else e.unused_since () with
              | None -> oldest
              | Some since -> (
                  match oldest with
                  | Some (since', (e' : entry))
                    when since' < since || (since' = since && e'.id < e.id) ->
                      oldest
                  | _ -> Some (since, e)))
            p.entries None
        in
        match oldest with
        | None -> ()
        | Some (since, e) ->
            let left = grace -. (now () -. since) in
            if left <= 0. then (
              e.leaving <- true;
              p.leaving <- p.leaving + 1;
              e.make_way ();
              make_room p)
            else
              p.stop_timer <-
                Some
                  (timer (Float.max 0.001 left) (fun () ->
                       p.stop_timer <- None;
                       make_room p)))
    | _ -> ()

  (* To call once there may be room: as many go on as there is room for. They
     look again, as another may have come first. *)
  let changed p =
    if p.waiters <> [] then (
      let over, waiters = List.partition (fun w -> w.over ()) p.waiters in
      let rec split n = function
        | w :: l when n > 0 ->
            let go, stay = split (n - 1) l in
            (w :: go, stay)
        | l -> ([], l)
      in
      let go, stay = split (p.max - connections p) waiters in
      p.waiters <- stay;
      (* The timer may be that of a server that stops. *)
      stop_timer p;
      List.iter (fun w -> w.go ()) over;
      List.iter (fun w -> w.go ()) go;
      make_room p)

  let set_max_connections p max =
    if max < 1 then
      invalid_arg
        "Httpd.Server.Pool.set_max_connections: max_connections must be >= 1";
    p.max <- max;
    changed p

  let add_waiter p w =
    p.waiters <- p.waiters @ [ w ];
    make_room p

  let remove_waiter p w =
    p.waiters <- List.filter (fun w' -> w' != w) p.waiters;
    stop_timer p;
    make_room p

  let add p ~unused_since ~make_way =
    let id = p.next_id in
    p.next_id <- id + 1;
    let e = { id; unused_since; make_way; leaving = false } in
    Hashtbl.replace p.entries id e;
    e

  let remove p (e : entry) =
    if Hashtbl.mem p.entries e.id then (
      Hashtbl.remove p.entries e.id;
      if e.leaving then p.leaving <- p.leaving - 1;
      changed p)
end

type ticket_entry = {
  id : string;
  psk : Tls.Core.psk13;
  epoch : Tls.Core.epoch_data;
  exp : float;
  mutable prev : ticket_entry option;
  mutable next : ticket_entry option;
}

let ticket_cache ?(max_tickets = 1024) ?(lifetime = 3600l) ~now () =
  if max_tickets < 1 then
    invalid_arg "Httpd.Server.ticket_cache: max_tickets must be positive";
  if lifetime <= 0l || lifetime > 604800l then
    invalid_arg
      "Httpd.Server.ticket_cache: lifetime must be between 1 and 604800 seconds";
  let table : (string, ticket_entry) Hashtbl.t =
    Hashtbl.create (min max_tickets 64)
  in
  let head = ref None in
  let tail = ref None in
  let lifetime_f = Int32.to_float lifetime in
  let unlink e =
    (match e.prev with None -> head := e.next | Some p -> p.next <- e.next);
    (match e.next with None -> tail := e.prev | Some n -> n.prev <- e.prev);
    e.prev <- None;
    e.next <- None
  in
  let push_back e =
    e.prev <- !tail;
    e.next <- None;
    (match !tail with None -> head := Some e | Some t -> t.next <- Some e);
    tail := Some e
  in
  let rec evict_expired now_t =
    match !head with
    | Some e when e.exp <= now_t ->
        unlink e;
        Hashtbl.remove table e.id;
        evict_expired now_t
    | _ -> ()
  in
  let timestamp () =
    Option.value (Ptime.of_float_s (now ())) ~default:Ptime.epoch
  in
  (* ocaml-tls calls [lookup] twice synchronously while processing a single
     ClientHello (once to filter candidate PSKs, then again to fetch the chosen
     one, asserting [Some]). Keeping [lookup] pure ensures both calls agree
     even on a clock boundary; ocaml-tls checks [lifetime] against
     [timestamp ()], and [ticket_granted] prunes expired entries and enforces
     [max_tickets]. *)
  let lookup id =
    match Hashtbl.find_opt table id with
    | None -> None
    | Some e -> Some (e.psk, e.epoch)
  in
  let ticket_granted (psk : Tls.Core.psk13) epoch =
    let now_t = now () in
    let exp = now_t +. lifetime_f in
    evict_expired now_t;
    (match Hashtbl.find_opt table psk.identifier with
    | Some old ->
        unlink old;
        Hashtbl.remove table psk.identifier
    | None -> ());
    let rec evict_overflow () =
      if Hashtbl.length table >= max_tickets then
        match !head with
        | None -> ()
        | Some oldest ->
            unlink oldest;
            Hashtbl.remove table oldest.id;
            evict_overflow ()
    in
    evict_overflow ();
    let entry =
      { id = psk.identifier; psk; epoch; exp; prev = None; next = None }
    in
    push_back entry;
    Hashtbl.replace table psk.identifier entry
  in
  { Tls.Config.lookup; ticket_granted; lifetime; timestamp }

(* The server's TLS: with a ticket cache if it has none, and without the ALPN
   names of the protocols that the server does not speak, which a client would
   choose, for its connection to fail. *)
let complete_tls ~now ~protocols tls =
  let c = Tls.Config.of_server tls in
  let alpn_protocols =
    List.filter
      (function
        | "h2" -> List.mem `Http2 protocols
        | "http/1.1" -> List.mem `Http1 protocols
        | _ -> true)
      (match c.alpn_protocols with [] -> [ "h2"; "http/1.1" ] | l -> l)
  in
  match c.ticket_cache with
  | Some _ when alpn_protocols = c.alpn_protocols -> tls
  | cache -> (
      let tc =
        match cache with Some tc -> tc | None -> ticket_cache ~now ()
      in
      match
        Tls.Config.server ~ciphers:c.ciphers ~version:c.protocol_versions
          ~signature_algorithms:c.signature_algorithms ~reneg:c.use_reneg
          ~certificates:c.own_certificates ~acceptable_cas:c.acceptable_cas
          ?authenticator:c.authenticator ~session_cache:c.session_cache
          ~ticket_cache:tc ~alpn_protocols ~groups:c.groups ~zero_rtt:c.zero_rtt
          ?ip:c.ip ()
      with
      | Ok tls' -> tls'
      | Error _ -> tls)

(* Zero-allocation ASCII case-insensitive comparison against a lowercase
   literal. *)
let equal_lower s lower =
  let n = String.length s in
  n = String.length lower
  &&
  let rec go i =
    if i = n then true
    else
      let c = String.unsafe_get s i in
      let c =
        if c >= 'A' && c <= 'Z' then Char.unsafe_chr (Char.code c + 32) else c
      in
      c = String.unsafe_get lower i && go (i + 1)
  in
  go 0

(* The headers that give a body's length, which the server computes. *)
let is_framing name =
  equal_lower name "content-length" || equal_lower name "transfer-encoding"

(* RFC 9110 §7.8: protocol = protocol-name ["/" protocol-version], where both
   parts are tokens. *)
let is_protocol s =
  match String.split_on_char '/' s with
  | [ name ] -> Navette_kit.Headers.is_name name
  | [ name; version ] ->
      Navette_kit.Headers.is_name name && Navette_kit.Headers.is_name version
  | _ -> false

module type S = sig
  type 'a io
  type t

  module Body : sig
    type t
    type slice = { buf : Bigstringaf.t; off : int; len : int }

    val empty : t
    val of_string : string -> t

    val of_stream :
      ?abort:(unit -> unit) ->
      ?trailers:(unit -> (string * string) list) ->
      (unit -> (string option, error) result io) ->
      t

    val is_empty : t -> bool
    val next : t -> (string option, error) result io
    val next_slice : t -> (slice option, error) result io
    val abort : t -> unit
    val fold : t -> init:'a -> ('a -> string -> 'a io) -> ('a, error) result io
    val iter : t -> (string -> unit io) -> (unit, error) result io
    val to_string : ?max:int -> t -> (string, error) result io
    val set_limit : t -> int -> unit
    val trailers : t -> (string * string) list
  end

  module Upgraded : sig
    type t

    val read : t -> (string option, error) result io
    val read_slice : t -> (Body.slice option, error) result io
    val write : t -> string -> (unit, error) result io
    val close : t -> unit

    val with_timeout :
      t -> float -> (unit -> 'a io) -> [ `Ok of 'a | `Timeout ] io

    val timer : t -> float -> (unit -> unit) -> unit -> unit
    val spawn : t -> (unit -> unit io) -> unit
  end

  type body =
    | Empty
    | String of string
    | Stream of {
        length : int64 option;
        next : unit -> string option io;
        release : unit -> unit;
      }
    | Upgrade of (Upgraded.t -> unit io)

  type request = {
    meth : Navette_kit.Method.t;
    target : string;
    headers : (string * string) list;
    body : Body.t;
    protocol : protocol;
    version : int * int;
    https : bool;
    peer : Unix.sockaddr option;
    client_certificate : X509.Certificate.t option;
    context : Context.t;
  }

  val request :
    ?headers:(string * string) list ->
    ?body:Body.t ->
    ?protocol:protocol ->
    ?version:int * int ->
    ?https:bool ->
    ?peer:Unix.sockaddr ->
    ?client_certificate:X509.Certificate.t ->
    ?context:Context.t ->
    ?server:t ->
    Navette_kit.Method.t ->
    string ->
    request

  type response = {
    status : int;
    headers : (string * string) list;
    body : body;
    trailers : unit -> (string * string) list io;
    on_sent : (sent -> unit) option;
  }

  val response :
    ?headers:(string * string) list ->
    ?trailers:(unit -> (string * string) list io) ->
    ?on_sent:(sent -> unit) ->
    int ->
    body ->
    response

  val stream :
    ?length:int64 ->
    ?release:(unit -> unit) ->
    (unit -> string option io) ->
    body

  val push_stream :
    ?length:int64 ->
    ?release:(unit -> unit) ->
    request ->
    ((string -> (unit, error) result io) -> unit io) ->
    body

  val upgrade :
    ?headers:(string * string) list ->
    protocol:string ->
    (Upgraded.t -> unit io) ->
    response

  val watch_client :
    request -> ([ `Stopped_sending | `Gone of error ] -> unit) -> unit -> unit

  type handler = request -> response io

  val compress_response :
    ?level:int ->
    ?min_size:int ->
    ?encoders:encoder list ->
    request ->
    response ->
    response

  val compress :
    ?level:int -> ?min_size:int -> ?encoders:encoder list -> handler -> handler

  val default_on_error : request option -> exn -> Printexc.raw_backtrace -> unit
  val connections : t -> int
  val config : t -> config
  val set_config : t -> config -> unit
  val drain : ?timeout:float -> t -> unit io
  val close : t -> unit

  module Io : sig
    val return : 'a -> 'a io
    val bind : 'a io -> ('a -> 'b io) -> 'b io
    val map : ('a -> 'b) -> 'a io -> 'b io
    val fail : exn -> 'a io
    val catch : (unit -> 'a io) -> (exn -> 'a io) -> 'a io
    val protect : (unit -> 'a io) -> finally:(unit -> unit) -> 'a io
    val now : unit -> float
    val sleep : request -> float -> unit io

    val with_timeout :
      request -> float -> (unit -> 'a io) -> [ `Ok of 'a | `Timeout ] io
  end
end

module Make (R : RUNNER) = struct
  type 'a io = 'a R.io

  let return = R.return
  let ( let* ) = R.bind

  module Body = struct
    type slice = { buf : Bigstringaf.t; off : int; len : int }

    type source =
      | Wire of Connection.request
      | Pieces of {
          next_piece : unit -> (string option, error) result io;
          on_abort : unit -> unit;
          at_end : unit -> (string * string) list;
        }

    type t = {
      source : source;
      start_timer : (unit -> unit) -> unit -> unit;
      read_timeout : float;
      pace : Connection.Pace.t option;
      mutable asked : float; (* with [pace]: when the read started *)
      mutable eof : bool;
      mutable reading : bool;
      mutable stash : slice option;
      mutable final : (slice option, error) result option;
      mutable waiter : ((slice option, error) result -> unit) option;
      mutable cancel_timer : unit -> unit;
      mutable limit : int option;
      mutable read : int;
    }

    let of_pieces ?final ~abort ~trailers next_piece =
      {
        source = Pieces { next_piece; on_abort = abort; at_end = trailers };
        start_timer = (fun _ -> ignore);
        read_timeout = infinity;
        pace = None;
        asked = 0.;
        eof = false;
        reading = false;
        stash = None;
        final;
        waiter = None;
        cancel_timer = ignore;
        limit = None;
        read = 0;
      }

    let of_stream ?(abort = ignore) ?(trailers = fun () -> []) next =
      of_pieces ~abort ~trailers next

    (* It has ended already, so nothing changes it: it can be shared. *)
    let empty =
      of_pieces ~final:(Ok None) ~abort:ignore
        ~trailers:(fun () -> [])
        (fun () -> return (Ok None))

    let is_empty b =
      match b.source with
      | Wire r -> not (Connection.has_body r)
      | Pieces _ -> b == empty

    let of_string s =
      if s = "" then empty
      else
        let left = ref (Some s) in
        of_stream (fun () ->
            let piece = !left in
            left := None;
            return (Ok piece))

    let abort b =
      b.stash <- None;
      match b.source with
      | Wire r -> Connection.abort r
      | Pieces { on_abort; _ } ->
          if b.final = None then (
            b.final <- Some (Error (`Closed "aborted"));
            on_abort ())

    let set_limit b max =
      if max < 0 then
        invalid_arg "Httpd.Server.Body.set_limit: limit must be >= 0";
      b.limit <-
        Some (match b.limit with None -> max | Some cur -> Int.min cur max)

    let check b len v =
      match b.limit with
      | Some m when b.read > m || len > m - b.read ->
          b.final <- Some (Error (`Too_large m));
          Error (`Too_large m)
      | _ ->
          b.read <- b.read + len;
          Ok (Some v)

    let check_slice b s = check b s.len s

    (* The next piece of a body that does not come from a connection. *)
    let next_piece b next =
      match b.final with
      | Some (Error e) -> return (Error e)
      | Some (Ok _) -> return (Ok None)
      | None -> (
          let* piece = next () in
          match (b.final, piece) with
          | Some (Error e), _ -> return (Error e) (* aborted meanwhile *)
          | _, Ok (Some s) -> return (check b (String.length s) s)
          | _, Ok None ->
              b.final <- Some (Ok None);
              return (Ok None)
          | _, Error e ->
              b.final <- Some (Error e);
              return (Error e))

    let wire_slice b r =
      match (b.stash, b.final) with
      | Some s, _ ->
          b.stash <- None;
          return (check_slice b s)
      | None, Some v -> return v
      | None, None when b.eof -> return (Ok None)
      | None, None -> (
          match b.limit with
          | Some m when b.read > m ->
              b.final <- Some (Error (`Too_large m));
              return (Error (`Too_large m))
          | _ ->
              if b.waiter <> None then
                invalid_arg "Httpd.Server.Body.next_slice: already reading";
              R.wait (fun k ->
                  let active = ref true in
                  let clear_timer () =
                    b.cancel_timer ();
                    b.cancel_timer <- ignore
                  in
                  b.waiter <- Some k;
                  let ask () = if b.pace <> None then b.asked <- R.now () in
                  ask ();
                  (* The time that a chunk took counts if a read waited for
                     it. *)
                  let keeps_up len =
                    match b.pace with
                    | Some pace when b.waiter <> None ->
                        Connection.Pace.account pace
                          ~waited:(R.now () -. b.asked)
                          ~bytes:len
                    | _ -> true
                  in
                  let give v =
                    clear_timer ();
                    match b.waiter with
                    | Some k ->
                        b.waiter <- None;
                        let v =
                          match v with Ok (Some s) -> check_slice b s | _ -> v
                        in
                        k v
                    | None -> (
                        match v with
                        | Ok (Some s) -> b.stash <- Some s
                        | _ -> ())
                  in
                  if not b.reading then (
                    b.reading <- true;
                    Connection.read_body r
                      ~on_chunk:(fun buf ~off ~len ->
                        b.reading <- false;
                        if keeps_up len then give (Ok (Some { buf; off; len }))
                        else (
                          Connection.too_slow r `Body;
                          let v = Error `Timeout in
                          b.final <- Some v;
                          give v))
                      ~on_eof:(fun () ->
                        b.reading <- false;
                        b.eof <- true;
                        let v =
                          match Connection.ended r with
                          | None -> Ok None
                          | Some why -> Error (why :> error)
                        in
                        b.final <- Some v;
                        give v));
                  if b.waiter <> None then (
                    clear_timer ();
                    (* Over HTTP/2, the wait may be for the connection's
                       window, held by bodies that nobody reads: once these
                       end, it gets its time again. *)
                    let rec on_timeout () =
                      if !active then
                        if
                          b.waiter <> None
                          && Connection.free_window r ~idle:b.read_timeout
                        then (
                          ask ();
                          b.cancel_timer <- b.start_timer on_timeout)
                        else (
                          active := false;
                          b.cancel_timer <- ignore;
                          if b.waiter <> None then Connection.too_slow r `Body)
                    in
                    b.cancel_timer <- b.start_timer on_timeout);
                  fun () ->
                    active := false;
                    clear_timer ();
                    b.waiter <- None))

    let next_slice b =
      match b.source with
      | Wire r -> wire_slice b r
      | Pieces { next_piece = next; _ } ->
          let* s = next_piece b next in
          return
            (Result.map
               (Option.map (fun s ->
                    let len = String.length s in
                    { buf = Bigstringaf.of_string s ~off:0 ~len; off = 0; len }))
               s)

    let next b =
      match b.source with
      | Pieces { next_piece = next; _ } -> next_piece b next
      | Wire r ->
          let* s = wire_slice b r in
          return
            (Result.map
               (Option.map (fun { buf; off; len } ->
                    Bigstringaf.substring buf ~off ~len))
               s)

    let rec fold b ~init f =
      let* piece = next b in
      match piece with
      | Ok (Some s) ->
          let* init = f init s in
          fold b ~init f
      | Ok None -> return (Ok init)
      | Error e -> return (Error e)

    let iter b f = fold b ~init:() (fun () s -> f s)

    let grow_bytes dst pos needed =
      let cap = Bytes.length dst in
      let want = pos + needed in
      if want <= cap then dst
      else
        let rec next_cap c =
          if c >= want then c
          else if c >= Sys.max_string_length / 2 then want
          else next_cap (c * 2)
        in
        let dst' = Bytes.create (next_cap (max 1024 cap)) in
        Bytes.blit dst 0 dst' 0 pos;
        dst'

    let to_string ?max b =
      match max with
      | Some m when m < 0 -> return (Error (`Too_large m))
      | _ ->
          let dst =
            ref
              (Bytes.create
                 (match max with Some m -> min m 1024 | None -> 1024))
          in
          let pos = ref 0 in
          let rec loop () =
            let* s = next_slice b in
            match s with
            | Error e -> return (Error e)
            | Ok None ->
                let n = !pos in
                let d = !dst in
                return
                  (Ok
                     (if n = 0 then ""
                      else if n = Bytes.length d then Bytes.unsafe_to_string d
                      else Bytes.sub_string d 0 n))
            | Ok (Some { buf = bs; off; len }) -> (
                match max with
                | Some m when len > m - !pos -> return (Error (`Too_large m))
                | _ ->
                    if len > 0 then (
                      let d = grow_bytes !dst !pos len in
                      dst := d;
                      Bigstringaf.blit_to_bytes bs ~src_off:off d ~dst_off:!pos
                        ~len;
                      pos := !pos + len);
                    loop ())
          in
          loop ()

    let trailers b =
      match (b.source, b.final) with
      | Wire r, _ -> Connection.trailers r
      | Pieces { at_end; _ }, Some (Ok None) -> at_end ()
      | Pieces _, _ -> []
  end

  module Upgraded = struct
    type t = {
      r : Connection.request;
      scope : R.scope;
      mutable closed : bool;
      mutable eof : bool;
      mutable reading : bool;
      mutable stash : Body.slice option;
      mutable final : (Body.slice option, error) result option;
      mutable waiter : ((Body.slice option, error) result -> unit) option;
    }

    let close u =
      if not u.closed then (
        u.closed <- true;
        u.stash <- None;
        Connection.close_upgraded u.r)

    let read_slice u =
      if u.closed then return (Ok None)
      else
        match (u.stash, u.final) with
        | Some s, _ ->
            u.stash <- None;
            return (Ok (Some s))
        | None, Some v -> return v
        | None, None when u.eof || u.closed -> return (Ok None)
        | None, None ->
            if u.waiter <> None then
              invalid_arg "Httpd.Server.Upgraded.read: already reading";
            R.wait (fun k ->
                u.waiter <- Some k;
                let give v =
                  match u.waiter with
                  | Some k ->
                      u.waiter <- None;
                      k v
                  | None -> (
                      match v with
                      | Ok (Some s) when not u.closed -> u.stash <- Some s
                      | _ -> ())
                in
                if not u.reading then (
                  u.reading <- true;
                  Connection.read_body u.r
                    ~on_chunk:(fun buf ~off ~len ->
                      u.reading <- false;
                      give (Ok (Some { Body.buf; off; len })))
                    ~on_eof:(fun () ->
                      u.reading <- false;
                      u.eof <- true;
                      let v =
                        match Connection.ended u.r with
                        | None -> Ok None
                        | Some why -> Error (why :> error)
                      in
                      u.final <- Some v;
                      give v));
                fun () -> u.waiter <- None)

    let read u =
      let* s = read_slice u in
      return
        (Result.map
           (Option.map (fun { Body.buf; off; len } ->
                Bigstringaf.substring buf ~off ~len))
           s)

    let write u data =
      if u.closed then return (Error (`Closed "the connection is closed"))
      else
        match Connection.ended u.r with
        | Some why -> return (Error (why :> error))
        | None -> (
            Connection.write u.r data;
            let* () =
              R.wait (fun k ->
                  Connection.flush u.r k;
                  ignore)
            in
            match Connection.ended u.r with
            | Some why -> return (Error (why :> error))
            | None -> return (Ok ()))

    let timer u d f =
      if Float.is_nan d || d < 0. || (Float.is_finite d && d >= 1e9) then
        invalid_arg
          "Httpd.Server.Upgraded.timer: duration must be non-negative and < 1e9"
      else R.timer u.scope d f

    let spawn u f =
      R.spawn u.scope (fun () -> R.catch_all f (fun _ -> return ()))

    let with_timeout u d f =
      if Float.is_nan d || d < 0. || (Float.is_finite d && d >= 1e9) then
        invalid_arg
          "Httpd.Server.Upgraded.with_timeout: duration must be non-negative \
           and < 1e9"
      else if d = 0. then return `Timeout
      else if not (Float.is_finite d) then
        R.bind (f ()) (fun v -> return (`Ok v))
      else R.with_timeout u.scope d f
  end

  type body =
    | Empty
    | String of string
    | Stream of {
        length : int64 option;
        next : unit -> string option io;
        release : unit -> unit;
      }
    | Upgrade of (Upgraded.t -> unit io)

  type request = {
    meth : Navette_kit.Method.t;
    target : string;
    headers : (string * string) list;
    body : Body.t;
    protocol : protocol;
    version : int * int;
    https : bool;
    peer : Unix.sockaddr option;
    client_certificate : X509.Certificate.t option;
    context : Context.t;
  }

  type response = {
    status : int;
    headers : (string * string) list;
    body : body;
    trailers : unit -> (string * string) list io;
    on_sent : (sent -> unit) option;
  }

  type handler = request -> response io

  type conn_entry = {
    c : Connection.t;
    drain : unit -> unit;
    close_socket : unit -> unit;
    mutable close_timer : unit -> unit;
  }

  (* A connection that was let in: its place in the pool, what [on_connection]
     gave for its requests, and what gives the place back, once. *)
  type place = { entry : Pool.entry; context : Context.t; leave : unit -> unit }

  type t = {
    handler : handler;
    on_error : request option -> exn -> Printexc.raw_backtrace -> unit;
    on_refused : Unix.sockaddr option -> refusal -> unit;
    refusal_page :
      (refused_request -> ((string * string) list * string) io) option;
    current_config : (unit -> config) option;
    given_tls : Tls.Config.server option;
    mutable tls : Tls.Config.server option;
    mutable config : config;
    scope : R.scope;
    connection_scope : R.scope;
    on_connection : (Unix.sockaddr option -> admission) option;
    on_response : (request -> sent -> unit) option;
    pool : Pool.t;
    shared : bool; (* the pool is not only this server's *)
    mutable open_ : int; (* the connections that have a place *)
    mutable conns : conn_entry list; (* those past the drivers' handshake *)
    mutable draining : bool;
    mutable drain_waiters : (unit -> unit) list;
    mutable closed : bool;
  }

  (* The scope of the server that a request comes from, for its tasks and its
     timers. *)
  let scope_key : R.scope Context.key = Context.key ()

  let request ?(headers = []) ?(body = Body.empty) ?(protocol = `Http1) ?version
      ?(https = false) ?peer ?client_certificate ?(context = Context.empty)
      ?server meth target =
    let version =
      match (version, protocol) with
      | Some v, _ -> v
      | None, `Http1 -> (1, 1)
      | None, `Http2 -> (2, 0)
    in
    let context =
      match server with
      | None -> context
      | Some t -> Context.add scope_key t.scope context
    in
    {
      meth;
      target;
      headers;
      body;
      protocol;
      version;
      https;
      peer;
      client_certificate;
      context;
    }

  (* The connection that a request comes from. *)
  let wire_key : (t * Connection.request) Context.key = Context.key ()

  let watch_client (req : request) f =
    match Context.find wire_key req.context with
    | None -> ignore
    | Some (t, r) ->
        let over = ref false and stopped_sending = ref false in
        let unwatch = ref ignore in
        let stop () =
          over := true;
          !unwatch ()
        in
        let call event =
          try f event
          with e -> (
            let bt = Printexc.get_raw_backtrace () in
            try t.on_error (Some req) e bt with _ -> ())
        in
        let look () =
          if not (!over || Connection.finished r) then
            match Connection.ended r with
            | Some why ->
                stop ();
                call (`Gone (why :> error))
            | None ->
                if Connection.client_ended r && not !stopped_sending then (
                  stopped_sending := true;
                  call `Stopped_sending)
        in
        unwatch := Connection.watch r look;
        Connection.watch_end (Connection.connection r);
        look ();
        stop

  let no_trailers () = return []

  let response ?(headers = []) ?(trailers = no_trailers) ?on_sent status body =
    { status; headers; body; trailers; on_sent }

  let stream ?length ?(release = ignore) next = Stream { length; next; release }

  let scope_of what (req : request) =
    match Context.find scope_key req.context with
    | Some scope -> scope
    | None ->
        invalid_arg
          ("Httpd.Server." ^ what
         ^ ": the request does not come from a server: give one to S.request")

  type push_piece = {
    piece : string;
    mutable ack : ((unit, error) result -> unit) option;
        (* [None] once the writer no longer waits. *)
  }

  (* A stream whose pieces come from [f], which runs in a task of its own from
     the first [next] on. The server asks for a piece once the one before is
     written: that is what [write] waits for. *)
  let push_stream ?length ?(release = ignore) req f =
    let scope = scope_of "push_stream" req in
    let queue : push_piece Queue.t = Queue.create () in
    let current = ref None in
    let started = ref false in
    let over = ref None in
    let wake = ref ignore in
    let answer p v =
      match p.ack with
      | Some k ->
          p.ack <- None;
          k v
      | None -> ()
    in
    let gone = Error (`Closed "the response has ended") in
    let finish v =
      if !over = None then (
        over := Some v;
        let left = Queue.create () in
        Queue.transfer queue left;
        Queue.iter (fun p -> answer p gone) left;
        !wake ())
    in
    let write piece =
      if !over <> None then return gone
      else
        R.wait (fun k ->
            let p = { piece; ack = Some k } in
            Queue.push p queue;
            !wake ();
            fun () -> p.ack <- None)
    in
    let rec take () =
      match Queue.take_opt queue with
      | Some { ack = None; _ } -> take () (* cancelled before it was sent *)
      | Some p ->
          current := Some p;
          return (Some p.piece)
      | None -> (
          match !over with
          | Some (Ok ()) -> return None
          | Some (Error e) -> R.fail e
          | None ->
              let* () =
                R.wait (fun k ->
                    let undo () = wake := ignore in
                    (wake :=
                       fun () ->
                         undo ();
                         k ());
                    undo)
              in
              take ())
    in
    let next () =
      Option.iter (fun p -> answer p (Ok ())) !current;
      current := None;
      if not !started then (
        started := true;
        R.spawn scope (fun () ->
            let* v =
              R.catch_all
                (fun () ->
                  let* () = f write in
                  return (Ok ()))
                (fun e -> return (Error e))
            in
            finish v;
            return ()));
      take ()
    in
    let release () =
      let p = !current in
      current := None;
      finish (Ok ());
      Option.iter (fun p -> answer p gone) p;
      release ()
    in
    Stream { length; next; release }

  let upgrade ?(headers = []) ~protocol f =
    if not (is_protocol protocol) then
      invalid_arg
        (Printf.sprintf "Httpd.Server.upgrade: invalid protocol %S" protocol);
    let headers =
      List.filter
        (fun (n, _) ->
          not (equal_lower n "connection" || equal_lower n "upgrade"))
        headers
      @ [ ("Connection", "Upgrade"); ("Upgrade", protocol) ]
    in
    {
      status = 101;
      headers;
      body = Upgrade f;
      trailers = no_trailers;
      on_sent = None;
    }

  let is_bodiless status = status / 100 = 1 || status = 204 || status = 304

  let compress_response ?(level = 6) ?(min_size = 256) ?(encoders = [])
      (req : request) (resp : response) =
    Compress.validate_options ~level ~min_size ~encoders;
    let eligible =
      (not (is_bodiless resp.status))
      (* The ranges of a 206 response are those of the representation, and a
         multipart one has no Content-Range. *)
      && resp.status <> 206
      && (not (Compress.has_header resp.headers "content-encoding"))
      && (not (Compress.has_header resp.headers "content-range"))
      && (not (Compress.has_no_transform resp.headers))
      &&
      match resp.body with
      | Empty | Upgrade _ -> false
      | String s -> String.length s >= min_size
      | Stream { length = Some n; _ } -> n >= Int64.of_int min_size
      | Stream { length = None; _ } -> true
    in
    if not eligible then
      (* The headers of a 304 are those of the 200, whose body is not known
         here: it may have been compressed (RFC 9110 §15.4.5). *)
      if
        resp.status = 304
        && (not (Compress.has_header resp.headers "content-encoding"))
        && not (Compress.has_no_transform resp.headers)
      then
        { resp with headers = Compress.add_vary_accept_encoding resp.headers }
      else resp
    else
      let all_encoders =
        encoders
        @ [
            Compress.builtin_encoder ~level Gzip;
            Compress.builtin_encoder ~level Deflate;
          ]
      in
      match Compress.negotiate_encoders all_encoders req.headers with
      | None ->
          { resp with headers = Compress.add_vary_accept_encoding resp.headers }
      | Some enc -> (
          let headers =
            Compress.update_headers_compressed enc.encoding resp.headers
          in
          match resp.body with
          | Empty | Upgrade _ -> assert false
          | String s ->
              let body = String (enc.compress_string s) in
              { resp with headers; body }
          | Stream { length; next; release } ->
              let state = ref None in
              let done_ = ref false in
              let written = ref 0L in
              let get_state () =
                match !state with
                | Some st -> st
                | None ->
                    let st = enc.create_stream () in
                    state := Some st;
                    st
              in
              (* The encoder's [finish] has released it, or [close]. *)
              let cleanup () =
                match !state with
                | Some st ->
                    state := None;
                    done_ := true;
                    st.close ()
                | None -> ()
              in
              let rec compressed_next () =
                if !done_ then return None
                else
                  let st = get_state () in
                  R.catch_all
                    (fun () ->
                      let* piece = next () in
                      match piece with
                      | _ when !done_ ->
                          (* Released meanwhile. *)
                          return None
                      | None -> (
                          match length with
                          | Some n when !written < n ->
                              cleanup ();
                              failwith
                                (Printf.sprintf
                                   "Httpd.Server: response body shorter than \
                                    its length (%Ld of %Ld bytes)"
                                   !written n)
                          | _ ->
                              done_ := true;
                              let last = st.finish () in
                              state := None;
                              return last)
                      | Some "" -> return (Some "")
                      | Some s -> (
                          match length with
                          | Some n
                            when Int64.of_int (String.length s)
                                 > Int64.sub n !written ->
                              cleanup ();
                              failwith
                                (Printf.sprintf
                                   "Httpd.Server: response body longer than \
                                    its length (%Ld bytes)"
                                   n)
                          | _ -> (
                              written :=
                                Int64.add !written
                                  (Int64.of_int (String.length s));
                              match st.feed s with
                              | Some chunk -> return (Some chunk)
                              | None -> compressed_next ())))
                    (fun e ->
                      cleanup ();
                      R.fail e)
              in
              let release () = Fun.protect ~finally:release cleanup in
              {
                resp with
                headers;
                body = Stream { length = None; next = compressed_next; release };
              })

  module Io = struct
    let return = R.return
    let bind = R.bind
    let map f m = R.bind m (fun x -> R.return (f x))
    let fail = R.fail
    let catch = R.catch
    let protect = R.protect
    let now = R.now

    let sleep req d =
      if (not (Float.is_finite d)) || d >= 1e9 then
        invalid_arg "Httpd.Server.Io.sleep: duration must be finite and < 1e9"
      else
        let scope = scope_of "Io.sleep" req in
        if not (d > 0.) then return () else R.wait (fun k -> R.timer scope d k)

    let with_timeout req d f =
      if Float.is_nan d || d < 0. || (Float.is_finite d && d >= 1e9) then
        invalid_arg
          "Httpd.Server.Io.with_timeout: duration must be non-negative and < \
           1e9"
      else
        let scope = scope_of "Io.with_timeout" req in
        if d = 0. then return `Timeout
        else if not (Float.is_finite d) then map (fun v -> `Ok v) (f ())
        else R.with_timeout scope d f
  end

  let compress ?(level = 6) ?(min_size = 256) ?(encoders = []) handler =
    Compress.validate_options ~level ~min_size ~encoders;
    fun req ->
      let* resp = handler req in
      return (compress_response ~level ~min_size ~encoders req resp)

  let no_backtrace = Printexc.get_callstack 0

  (* Keeps the backtrace of what [f] raises itself. With Lwt and Async, what
     comes later in a promise has none. *)
  let with_backtrace bt f =
    try f ()
    with e ->
      let b = Printexc.get_raw_backtrace () in
      if !bt == no_backtrace then bt := b;
      Printexc.raise_with_backtrace e b

  (* The query is left out: it may hold secrets. *)
  let default_on_error (req : request option) e bt =
    let where =
      match req with
      | None -> ""
      | Some req ->
          let path =
            match String.index_opt req.target '?' with
            | Some i -> String.sub req.target 0 i
            | None -> req.target
          in
          Printf.sprintf " %s %s:"
            (String.escaped (Navette_kit.Method.to_string req.meth))
            (String.escaped path)
    in
    let trace = Printexc.raw_backtrace_to_string bt in
    prerr_string
      (Printf.sprintf "httpd:%s exception %s\n%s" where (Printexc.to_string e)
         trace);
    flush stderr

  let check_config what config =
    let invalid_arg m = invalid_arg ("Httpd.Server." ^ what ^ ": " ^ m) in
    if config.protocols = [] then invalid_arg "no protocol";
    let max_i32 =
      if Sys.int_size > 32 then Int32.to_int Int32.max_int else max_int
    in
    if
      config.max_concurrent_streams < 0
      || config.max_concurrent_streams > max_i32
    then invalid_arg "invalid max_concurrent_streams";
    if config.max_resets < 1 then invalid_arg "max_resets must be >= 1";
    if config.stream_window < 65535 || config.stream_window > max_i32 then
      invalid_arg "stream_window must be >= 65535";
    if config.connection_window < 65535 || config.connection_window > max_i32
    then invalid_arg "connection_window must be >= 65535";
    (match config.tls_proxy with
    | Proto_header name when not (Navette_kit.Headers.is_name name) ->
        invalid_arg "tls_proxy: invalid header name"
    | _ -> ());
    if config.max_connections < 1 then
      invalid_arg "max_connections must be >= 1";
    if config.max_target < 1 then invalid_arg "max_target must be >= 1";
    if config.max_headers < 1024 || config.max_headers > Connection.max_plain
    then invalid_arg "max_headers must be between 1 KiB and 1 MiB";
    let check_timeout name d =
      if Float.is_nan d || d <= 0. then
        invalid_arg (Printf.sprintf "invalid %s" name)
    in
    check_timeout "header_timeout" config.header_timeout;
    check_timeout "idle_timeout" config.idle_timeout;
    check_timeout "read_timeout" config.read_timeout;
    check_timeout "write_timeout" config.write_timeout;
    if config.min_data_rate < 0 then invalid_arg "invalid min_data_rate"

  let own_tls ?reuse_cache (config : config) tls =
    Option.map
      (fun given ->
        let given =
          match (reuse_cache, (Tls.Config.of_server given).ticket_cache) with
          | Some existing, None -> (
              let c = Tls.Config.of_server given in
              match (Tls.Config.of_server existing).ticket_cache with
              | Some tc -> (
                  match
                    Tls.Config.server ~ciphers:c.ciphers
                      ~version:c.protocol_versions
                      ~signature_algorithms:c.signature_algorithms
                      ~reneg:c.use_reneg ~certificates:c.own_certificates
                      ~acceptable_cas:c.acceptable_cas
                      ?authenticator:c.authenticator
                      ~session_cache:c.session_cache ~ticket_cache:tc
                      ~alpn_protocols:c.alpn_protocols ~groups:c.groups
                      ~zero_rtt:c.zero_rtt ?ip:c.ip ()
                  with
                  | Ok tls' -> tls'
                  | Error _ -> given)
              | None -> given)
          | _ -> given
        in
        complete_tls ~now:R.now ~protocols:config.protocols given)
      tls

  let create ?tls ?(config = default_config) ?pool
      ?(on_error = default_on_error) ?(on_refused = fun _ _ -> ()) ?refusal_page
      ?current_config ?on_connection ?on_response ?connection_scope scope
      handler =
    check_config "create" config;
    {
      handler;
      on_error;
      on_refused;
      refusal_page;
      current_config;
      on_connection;
      on_response;
      given_tls = tls;
      tls = own_tls config tls;
      config;
      scope;
      connection_scope = Option.value connection_scope ~default:scope;
      shared = pool <> None;
      pool =
        (match pool with
        | Some pool -> pool
        | None -> Pool.create ~max_connections:config.max_connections ());
      open_ = 0;
      conns = [];
      draining = false;
      drain_waiters = [];
      closed = false;
    }

  let connections t = t.open_
  let config t = t.config

  let rec wait_for_room t =
    if t.closed || t.draining || Pool.has_room t.pool then return ()
    else
      let* () =
        R.wait (fun k ->
            let w =
              {
                Pool.go = k;
                over = (fun () -> t.closed || t.draining);
                now = R.now;
                timer = R.timer t.scope;
              }
            in
            Pool.add_waiter t.pool w;
            fun () -> Pool.remove_waiter t.pool w)
      in
      wait_for_room t

  let set_config t config =
    check_config "set_config" config;
    if config.protocols <> t.config.protocols then
      t.tls <- own_tls ?reuse_cache:t.tls config t.given_tls;
    t.config <- config;
    if not t.shared then Pool.set_max_connections t.pool config.max_connections

  let report t ?req ?(bt = no_backtrace) e =
    try t.on_error req e bt with _ -> ()

  (* The configuration that the program gives for the next connections. If it
     fails, or is not valid, the server keeps the one that it has. *)
  let update_config t =
    match t.current_config with
    | None -> ()
    | Some current_config -> (
        try
          let config = current_config () in
          if config != t.config then set_config t config
        with e -> report t ~bt:(Printexc.get_raw_backtrace ()) e)

  (* A connection, from the time when it is accepted, and with [next], when it
     has waited for its place, until it has closed: [f] serves it. *)
  let accept ?next ?peer ?(context = Context.empty) t ~close f =
    let under = context in
    let next =
      match next with
      | None -> ignore
      | Some next ->
          let called = ref false in
          fun () ->
            if not !called then (
              called := true;
              next ())
    and may_wait = next <> None in
    if t.closed || t.draining then (
      close ();
      next ();
      return ())
    else
      let () = update_config t in
      let admission =
        match t.on_connection with
        | None -> admit ()
        | Some on_connection -> (
            try on_connection peer
            with e ->
              report t ~bt:(Printexc.get_raw_backtrace ()) e;
              Refuse)
      in
      match admission with
      | Refuse ->
          close ();
          next ();
          return ()
      | Admit { context; on_close } ->
          let entry = ref None and left = ref false in
          let leave () =
            if not !left then (
              left := true;
              Option.iter
                (fun e ->
                  t.open_ <- t.open_ - 1;
                  Pool.remove t.pool e)
                !entry;
              try on_close ()
              with e -> report t ~bt:(Printexc.get_raw_backtrace ()) e)
          in
          R.protect
            ~finally:(fun () ->
              if Option.is_none !entry then close ();
              leave ();
              next ())
            (fun () ->
              let start () =
                if t.closed || t.draining || not (Pool.has_room t.pool) then
                  return ()
                else
                  (* Until [f] says more: during the TLS handshake. *)
                  let since = R.now () in
                  let e =
                    Pool.add t.pool
                      ~unused_since:(fun () -> Some since)
                      ~make_way:close
                  in
                  entry := Some e;
                  t.open_ <- t.open_ + 1;
                  next ();
                  f { entry = e; context = Context.over ~under context; leave }
              in
              if may_wait && not (Pool.has_room t.pool) then
                let* () = wait_for_room t in
                start ()
              else start ())

  let on_make_way place make_way = place.entry.Pool.make_way <- make_way

  let wake_drain t =
    if t.conns = [] then (
      let l = List.rev t.drain_waiters in
      t.drain_waiters <- [];
      List.iter (fun k -> k ()) l)

  let close t =
    t.closed <- true;
    t.draining <- true;
    Pool.changed t.pool;
    List.iter
      (fun e ->
        Connection.shutdown e.c;
        e.close_timer ();
        e.close_timer <- R.timer t.scope 1. e.close_socket)
      t.conns

  let drain ?(timeout = 30.) t =
    if Float.is_nan timeout || timeout < 0. then
      invalid_arg "Httpd.Server.drain: invalid timeout";
    t.draining <- true;
    Pool.changed t.pool;
    if timeout = 0. then close t
    else if not t.closed then List.iter (fun e -> e.drain ()) t.conns;
    if t.conns = [] then return ()
    else
      R.wait (fun k ->
          let fired = ref false in
          let cancel_timer = ref ignore in
          let rec done_ () =
            if not !fired then (
              fired := true;
              !cancel_timer ();
              cancel_timer := ignore;
              t.drain_waiters <-
                List.filter (fun k' -> k' != done_) t.drain_waiters;
              k ())
          in
          t.drain_waiters <- done_ :: t.drain_waiters;
          if Float.is_finite timeout && timeout > 0. then
            cancel_timer :=
              R.timer t.scope timeout (fun () ->
                  cancel_timer := ignore;
                  close t);
          fun () ->
            !cancel_timer ();
            cancel_timer := ignore;
            t.drain_waiters <-
              List.filter (fun k' -> k' != done_) t.drain_waiters)

  (* The response's headers, with the body's length, as the server
     computes it. *)
  let head_of r ~has_trailers (resp : response) =
    let headers =
      match resp.headers with
      | [] -> []
      | hs ->
          if List.exists (fun (n, _) -> is_framing n) hs then
            List.filter (fun (n, _) -> not (is_framing n)) hs
          else hs
    in
    let bodiless = is_bodiless resp.status in
    let chunked () =
      let te = ("transfer-encoding", "chunked") in
      match headers with [] -> [ te ] | _ -> headers @ [ te ]
    in
    let h1_chunked_trailers =
      has_trailers && Connection.request_protocol r = `Http1
    in
    let length n =
      if h1_chunked_trailers then chunked ()
      else
        let cl = ("content-length", Int64.to_string n) in
        match headers with [] -> [ cl ] | _ -> headers @ [ cl ]
    in
    match resp.body with
    | _ when bodiless -> headers
    | Upgrade _ -> headers
    | Empty -> length 0L
    | String s -> length (Int64.of_int (String.length s))
    | Stream { length = Some n; _ } ->
        if n < 0L then invalid_arg "Httpd.Server: negative body length";
        length n
    | Stream { length = None; _ } -> (
        match Connection.request_protocol r with
        | `Http1 when not (Connection.close_delimited r) -> chunked ()
        | `Http1 | `Http2 -> headers)

  let send_with_trailers r ~status ~headers body trailers_fn =
    Connection.respond r ~status ~headers;
    let* () =
      if body = "" then return ()
      else if
        Connection.request_protocol r = `Http1 && String.length body > 0x3c00
      then
        let total = String.length body in
        let rec loop off =
          if off >= total || Connection.ended r <> None then return ()
          else
            let len = min 0x10000 (total - off) in
            Connection.write_substring r body ~off ~len;
            let* () =
              R.wait (fun k ->
                  Connection.flush r k;
                  ignore)
            in
            loop (off + len)
        in
        loop 0
      else (
        Connection.write r body;
        match Connection.request_protocol r with
        | `Http1 -> return ()
        | `Http2 ->
            (* Until the client's window has let it go: the trailers are
               computed after the body, and [write_timeout] counts. *)
            R.wait (fun k ->
                Connection.flush r k;
                ignore))
    in
    let* trailers =
      if Connection.supports_trailers r && Connection.ended r = None then
        trailers_fn ()
      else return []
    in
    Connection.close_body ~trailers r;
    return ()

  (* The pieces of a response's stream, asked for in a task of their own: the
     wait for one can then end without it, when the client leaves. [next] is
     called once the last piece is taken, and asked for again. *)
  type pieces = {
    mutable got : (string option, exn) result option;
    mutable on_got : (unit -> unit) option;
    mutable asked : (unit -> unit) option;
    mutable want_more : bool;
    mutable stopped : bool;
  }

  let refused t ~peer refusal = try t.on_refused peer refusal with _ -> ()

  (* The program's page for a request that the server refuses, or [None] for the
     default one. *)
  let refusal_page t ~(config : config) ~peer ~status ~meth ~target =
    match t.refusal_page with
    | None -> return None
    | Some page ->
        let make () =
          let* headers, body = page { peer; status; meth; target } in
          Connection.validate_headers headers;
          return (Some (headers, body))
        in
        let limit = config.header_timeout in
        let bt = ref no_backtrace in
        R.catch_all
          (fun () ->
            if Float.is_finite limit then
              let* page =
                R.with_timeout t.scope limit (fun () ->
                    try make ()
                    with e ->
                      bt := Printexc.get_raw_backtrace ();
                      R.fail e)
              in
              match page with
              | `Ok page -> return page
              | `Timeout ->
                  R.fail
                    (Failure
                       "Httpd: refusal_page took longer than header_timeout")
            else make ())
          (fun e ->
            report t ~bt:!bt e;
            return None)

  let pieces t ~bt next =
    let p =
      {
        got = None;
        on_got = None;
        asked = None;
        want_more = false;
        stopped = false;
      }
    in
    let rec produce () =
      let* v =
        R.catch_all
          (fun () ->
            let* piece = with_backtrace bt next in
            return (Ok piece))
          (fun e -> return (Error e))
      in
      if p.stopped then return ()
      else (
        p.got <- Some v;
        Option.iter (fun k -> k ()) p.on_got;
        match v with
        | Ok (Some _) ->
            let* () =
              if p.stopped || p.want_more then (
                p.want_more <- false;
                return ())
              else
                R.wait (fun k ->
                    p.asked <- Some k;
                    fun () -> p.asked <- None)
            in
            if p.stopped then return () else produce ()
        | Ok None | Error _ -> return ())
    in
    R.spawn t.scope produce;
    p

  let ask_more p =
    match p.asked with
    | Some k ->
        p.asked <- None;
        k ()
    | None -> p.want_more <- true

  let stop_pieces p =
    p.stopped <- true;
    ask_more p

  (* The client may have left without a word, while its side ended, once the
     stream gives nothing for this long: Go's server takes the end of the
     client's side as its leaving at once. A stream that gives its pieces as
     it reads them, such as a file's, still goes to a client that only ended
     its side. *)
  (* How long a request over HTTP/1.1 lasts before the server reads on, to see
     the client's end. *)
  let watch_after = 0.1
  let quiet_after_end config = Float.min 1. config.read_timeout

  (* The next piece, or [None] once the request has ended, or the client's
     side has, and the stream is quiet. *)
  let next_piece t ~config r p =
    match p.got with
    | Some v ->
        p.got <- None;
        return (Some v)
    | None -> (
        if Connection.ended r <> None then return None
        else
          let* got =
            R.wait (fun k ->
                let fired = ref false and stop_timer = ref None in
                let unwatch = ref ignore in
                let undo () =
                  fired := true;
                  Option.iter (fun f -> f ()) !stop_timer;
                  !unwatch ();
                  p.on_got <- None
                in
                let fire v =
                  if not !fired then (
                    undo ();
                    k v)
                in
                let arm () =
                  if !stop_timer = None then
                    stop_timer :=
                      Some
                        (R.timer t.scope (quiet_after_end config) (fun () ->
                             fire false))
                in
                p.on_got <- Some (fun () -> fire true);
                unwatch :=
                  Connection.watch r (fun () ->
                      if Connection.ended r <> None then fire false
                      else if Connection.client_ended r then arm ());
                if Connection.client_ended r then arm ();
                undo)
          in
          match p.got with
          | Some v when got ->
              p.got <- None;
              return (Some v)
          | _ -> return None)

  let send t ~config r ~bt ~head (resp : response) =
    let status = resp.status in
    let suppress = head || is_bodiless status in
    let has_trailers =
      (not suppress)
      && resp.trailers != no_trailers
      && Connection.supports_trailers r
    in
    let headers = head_of r ~has_trailers resp in
    match resp.body with
    | Empty when has_trailers ->
        send_with_trailers r ~status ~headers "" resp.trailers
    | Empty -> return (Connection.respond_string r ~status ~headers "")
    | String s when has_trailers ->
        send_with_trailers r ~status ~headers
          (if suppress then "" else s)
          resp.trailers
    | String s
      when (not suppress)
           && Connection.request_protocol r = `Http1
           && String.length s > 0x3c00 ->
        (* Stream large HTTP/1.1 string responses in 64 KiB slices using the
           connection's reusable staging bigstring so httpun's Faraday writer
           does zero per-slice bigstring allocations. *)
        Connection.respond r ~status ~headers;
        let total = String.length s in
        let rec loop off =
          if off >= total || Connection.ended r <> None then (
            if Connection.ended r = None then Connection.close_body r;
            return ())
          else
            let len = min 0x10000 (total - off) in
            Connection.write_substring r s ~off ~len;
            let* () =
              R.wait (fun k ->
                  Connection.flush r k;
                  ignore)
            in
            loop (off + len)
        in
        loop 0
    | String s ->
        return
          (Connection.respond_string r ~status ~headers
             (if suppress then "" else s))
    | Stream _ when suppress ->
        return (Connection.respond_string r ~status ~headers "")
    | Upgrade _ -> invalid_arg "Httpd.Server: unexpected Upgrade in send"
    | Stream { next; length; _ } ->
        Connection.respond r ~status ~headers;
        let p = pieces t ~bt next in
        let written = ref 0L in
        (* The stream is asked for its next piece only if the request goes
           on. *)
        let rec loop ~more =
          if Connection.ended r <> None then return ()
          else
            let () = if more then ask_more p in
            let* got = next_piece t ~config r p in
            match got with
            | None ->
                (* The request has ended, or the client has left. *)
                if Connection.ended r = None then
                  Connection.abort
                    ~reason:
                      (`Closed
                         "the client ended its side while the stream was quiet")
                    r;
                return ()
            | Some (Error e) -> R.fail e
            | Some (Ok None) -> (
                match length with
                | Some n when !written < n ->
                    failwith
                      (Printf.sprintf
                         "Httpd.Server: response body shorter than its length \
                          (%Ld of %Ld bytes)"
                         !written n)
                | _ ->
                    let* trailers =
                      if has_trailers && Connection.ended r = None then
                        resp.trailers ()
                      else return []
                    in
                    Connection.close_body ~trailers r;
                    return ())
            | Some (Ok (Some "")) ->
                let* () = R.yield () in
                loop ~more:true
            | Some (Ok (Some s)) -> (
                match length with
                | Some n
                  when Int64.of_int (String.length s) > Int64.sub n !written ->
                    failwith
                      (Printf.sprintf
                         "Httpd.Server: response body longer than its length \
                          (%Ld bytes)"
                         n)
                | _ ->
                    written :=
                      Int64.add !written (Int64.of_int (String.length s));
                    Connection.write r s;
                    let* () =
                      R.wait (fun k ->
                          Connection.flush r k;
                          ignore)
                    in
                    loop ~more:true)
        in
        R.protect
          (fun () -> loop ~more:false)
          ~finally:(fun () -> stop_pieces p)

  (* The [release] of a response's stream, to call once, whatever happens. *)
  let release_once t ~req = function
    | Stream { release; _ } ->
        let called = ref false in
        fun () ->
          if not !called then (
            called := true;
            try release ()
            with e -> report t ~req ~bt:(Printexc.get_raw_backtrace ()) e)
    | Empty | String _ | Upgrade _ -> ignore

  (* A 500 if no response has started, as when a header is not valid.
     Otherwise, the response is cut short. *)
  let respond_500 r =
    if Connection.responded r then Connection.abort r
    else
      try
        Connection.respond_string r ~status:500
          ~headers:[ ("content-length", "0") ]
          ""
      with _ -> Connection.abort r

  let handle t ~config ~peer ~context ~client_certificate ~start_read_timer r =
    match Connection.expect r with
    | `Unsupported ->
        let status = 417
        and meth = Some (Connection.meth r)
        and target = Some (Connection.target r) in
        refused t ~peer (Refused_request { status; meth; target });
        let* page = refusal_page t ~config ~peer ~status ~meth ~target in
        let headers, body = Connection.finish_page ~status ~meth page in
        Connection.respond_string r ~status
          ~headers:
            (if headers = [] then [ ("content-length", "0") ] else headers)
          body;
        return ()
    | `None | `Continue -> (
        let body =
          {
            Body.source = Wire r;
            start_timer = start_read_timer;
            read_timeout = config.read_timeout;
            pace =
              Connection.Pace.create ~rate:config.min_data_rate
                ~allowance:config.read_timeout;
            asked = 0.;
            eof = false;
            reading = false;
            stash = None;
            final = None;
            waiter = None;
            cancel_timer = ignore;
            limit = None;
            read = 0;
          }
        in
        let meth = Navette_kit.Method.of_string (Connection.meth r) in
        let headers = Connection.headers r in
        let request =
          {
            meth;
            target = Connection.target r;
            headers;
            body;
            protocol = Connection.request_protocol r;
            version = Connection.version r;
            https =
              request_https config.tls_proxy ~https:(Connection.https r) headers;
            peer;
            client_certificate =
              (match client_certificate with
              | Some _ -> client_certificate
              | None -> Connection.client_certificate r);
            context =
              Context.add wire_key (t, r)
                (Context.add scope_key t.scope context);
          }
        in
        let bt = ref no_backtrace in
        let report e = report t ~req:request ~bt:!bt e in
        let* result =
          R.catch_all
            (fun () ->
              let* resp = with_backtrace bt (fun () -> t.handler request) in
              return (Ok resp))
            (fun e -> return (Error e))
        in
        let on_sent =
          match result with Ok resp -> resp.on_sent | Error _ -> None
        in
        (* An interim response would leave the client waiting for the final
           one: the server sends [100 Continue] itself, and [101] goes with an
           upgrade. *)
        let result =
          match result with
          | Ok { status; body; _ }
            when status >= 100 && status < 200
                 && match body with Upgrade _ -> false | _ -> true ->
              release_once t ~req:request body ();
              Error
                (Invalid_argument
                   (Printf.sprintf
                      "Httpd.Server: the interim status %d as a response" status))
          | result -> result
        in
        (match (on_sent, t.on_response) with
        | None, None -> ()
        | _ ->
            let status =
              match result with Ok r -> r.status | Error _ -> 500
            in
            Connection.on_sent r ~status (fun ~status ~bytes ~complete ->
                let sent = { status; bytes; complete } in
                let tell f =
                  try f sent
                  with e ->
                    bt := Printexc.get_raw_backtrace ();
                    report e
                in
                Option.iter tell on_sent;
                Option.iter (fun f -> tell (f request)) t.on_response));
        match result with
        | Error e ->
            report e;
            (* The handler failed before its response. *)
            respond_500 r;
            return ()
        | Ok resp -> (
            match resp.body with
            | Upgrade f ->
                let ready = ref None in
                let waiter = ref None in
                let started =
                  try
                    if resp.status <> 101 then
                      invalid_arg "Httpd.Server: Upgrade requires status 101";
                    let headers = head_of r ~has_trailers:false resp in
                    Connection.upgrade r ~headers ~on_ready:(fun ok ->
                        match !waiter with
                        | Some k ->
                            waiter := None;
                            k ok
                        | None -> ready := Some ok);
                    true
                  with e ->
                    report e;
                    respond_500 r;
                    false
                in
                if not started then return ()
                else
                  let* ok =
                    match !ready with
                    | Some ok -> return ok
                    | None ->
                        R.wait (fun k ->
                            waiter := Some k;
                            fun () -> waiter := None)
                  in
                  if not ok then return ()
                  else (
                    (* Freeze the HTTP request body so accidental reads of
                       [request.body] inside [f] cannot interfere with [u]. *)
                    body.eof <- true;
                    body.final <- Some (Ok None);
                    let u =
                      {
                        Upgraded.r;
                        scope = t.scope;
                        closed = false;
                        eof = false;
                        reading = false;
                        stash = None;
                        final = None;
                        waiter = None;
                      }
                    in
                    R.catch_all
                      (fun () ->
                        R.protect
                          (fun () -> with_backtrace bt (fun () -> f u))
                          ~finally:(fun () -> Upgraded.close u))
                      (fun e ->
                        report e;
                        return ()))
            | Empty | String _ | Stream _ ->
                R.protect ~finally:(release_once t ~req:request resp.body)
                  (fun () ->
                    let head = meth = `HEAD in
                    let suppress = head || is_bodiless resp.status in
                    let sync_send =
                      match resp.body with
                      | Empty ->
                          suppress
                          || resp.trailers == no_trailers
                          || not (Connection.supports_trailers r)
                      | String s ->
                          let large_h1 =
                            (not suppress)
                            && Connection.request_protocol r = `Http1
                            && String.length s > 0x3c00
                          in
                          (not large_h1)
                          && (suppress
                             || resp.trailers == no_trailers
                             || not (Connection.supports_trailers r))
                      | Stream _ -> suppress
                      | Upgrade _ -> assert false
                    in
                    if sync_send then (
                      (try
                         let headers = head_of r ~has_trailers:false resp in
                         let body =
                           match resp.body with
                           | String s when not suppress -> s
                           | Empty | String _ | Stream _ | Upgrade _ -> ""
                         in
                         Connection.respond_string r ~status:resp.status
                           ~headers body
                       with e ->
                         report e;
                         respond_500 r);
                      return ())
                    else
                      R.catch_all
                        (fun () ->
                          with_backtrace bt (fun () ->
                              send t ~config r ~bt ~head resp))
                        (fun e ->
                          report e;
                          (* If the body failed, the client cannot take it for
                             whole. *)
                          respond_500 r;
                          return ()))))

  (* Reads and drops what the client still sends, until its end, or until
     [close] ends the read. *)
  let discard_input socket =
    let buf = Bigstringaf.create 0x1000 in
    fun ~on_activity ->
      let rec loop () =
        let* n =
          R.catch
            (fun () -> R.read socket buf ~off:0 ~len:(Bigstringaf.length buf))
            (fun _ -> return 0)
        in
        if n > 0 then (
          on_activity ();
          loop ())
        else return ()
      in
      loop ()

  let read_loop c socket ~on_activity =
    let in_read = ref false in
    let rec loop () =
      match Connection.next_read c with
      | `Close -> return ()
      | `Yield ->
          let* () =
            R.wait (fun k ->
                Connection.on_readable c k;
                fun () -> Connection.cancel_readable c)
          in
          loop ()
      | `Read (buf, off, len) ->
          in_read := true;
          let* n = R.read socket buf ~off ~len in
          in_read := false;
          Connection.read_done c n;
          on_activity (n > 0);
          loop ()
    in
    R.catch loop (fun e ->
        if not !in_read then R.fail e
        else (
          Connection.read_failed c
            (match e with Failure m -> m | e -> Printexc.to_string e);
          ignore (Connection.next_read c);
          return ()))

  (* What to write, in pieces of [write_size] bytes at most, with their lengths.
     [write_timeout] is for each of them: a large response, which comes whole,
     would have to go in that time otherwise. *)
  let write_size = 64 * 1024

  let pieces_of ~length ~sub l =
    let rec go pieces piece size = function
      | [] -> List.rev ((size, List.rev piece) :: pieces)
      | v :: rest ->
          let n = length v and room = write_size - size in
          if n <= room then go pieces (v :: piece) (size + n) rest
          else if room = 0 then
            go ((size, List.rev piece) :: pieces) [] 0 (v :: rest)
          else
            go
              ((write_size, List.rev (sub v 0 room :: piece)) :: pieces)
              [] 0
              (sub v room (n - room) :: rest)
    in
    go [] [] 0 l

  let write_loop ~config c socket ~close ~start_lingering ~arm_close_timer
      ~set_writing ~on_writer_idle ~start_write_timer ~stop_write_timer =
    let in_write = ref false in
    let armed_write = ref false in
    let timed_out = ref false in
    let pace =
      Connection.Pace.create ~rate:config.min_data_rate
        ~allowance:config.write_timeout
    in
    let rec loop () =
      match Connection.next_write c with
      | `Close ->
          Connection.settle c;
          set_writing false;
          if start_lingering () then R.shutdown_write socket
          else (
            close ();
            return ())
      | `Yield ->
          if on_writer_idle () then loop ()
          else
            let* () =
              R.wait (fun k ->
                  Connection.on_writable c k;
                  fun () -> Connection.cancel_writable c)
            in
            loop ()
      | (`Write _ | `Write_iovecs _) as op -> (
          set_writing true;
          let len =
            match op with
            | `Write strings ->
                List.fold_left (fun n s -> n + String.length s) 0 strings
            | `Write_iovecs iovecs ->
                List.fold_left
                  (fun n { Httpun.IOVec.len; _ } -> n + len)
                  0 iovecs
          in
          let last = Connection.is_closing c && len <= 1024 in
          timed_out := false;
          let timed = (not last) && Float.is_finite config.write_timeout in
          in_write := true;
          (* Nothing between the end of the last write and [write_done]: the
             client may answer what it got at once, and the connection must know
             by then that it went. *)
          let written () =
            if not !timed_out then Connection.write_done c;
            in_write := false;
            loop ()
          in
          (* Each piece has its own time. *)
          let rec write_pieces write = function
            | [] -> written ()
            | (len, piece) :: rest -> (
                if timed then (
                  armed_write := true;
                  start_write_timer (fun () ->
                      timed_out := true;
                      Connection.write_failed c `Timeout;
                      close ()));
                let from = if pace = None then 0. else R.now () in
                let* () = write piece in
                if timed then (
                  armed_write := false;
                  stop_write_timer ();
                  match pace with
                  | Some pace
                    when (not !timed_out)
                         && not
                              (Connection.Pace.account pace
                                 ~waited:(R.now () -. from)
                                 ~bytes:len) ->
                      timed_out := true;
                      Connection.write_failed c `Timeout;
                      close ()
                  | _ -> ());
                match rest with
                | _ :: _ when not !timed_out -> write_pieces write rest
                | _ -> written ())
          in
          let write_last strings =
            arm_close_timer ();
            let* () = R.write_last socket strings in
            written ()
          in
          match op with
          | `Write strings when last -> write_last strings
          | `Write strings ->
              write_pieces (R.write socket)
                (pieces_of ~length:String.length ~sub:String.sub strings)
          | `Write_iovecs iovecs when last ->
              write_last
                (List.map
                   (fun { Httpun.IOVec.buffer; off; len } ->
                     Bigstringaf.substring buffer ~off ~len)
                   iovecs)
          | `Write_iovecs iovecs ->
              write_pieces (R.write_iovecs socket)
                (pieces_of
                   ~length:(fun { Httpun.IOVec.len; _ } -> len)
                   ~sub:(fun v off len ->
                     { v with Httpun.IOVec.off = v.off + off; len })
                   iovecs))
    in
    R.catch loop (fun e ->
        if !armed_write then (
          armed_write := false;
          stop_write_timer ());
        if not !in_write then R.fail e
        else (
          if not !timed_out then
            Connection.write_failed c
              (`Closed
                 (match e with Failure m -> m | e -> Printexc.to_string e));
          set_writing false;
          close ();
          return ()))

  type timer_mode =
    | None_
    | Initial
    | Partial_head
    | Discarding (* the rest of a request's body, after the response *)
    | Idle
    | Lingering (* the output has ended: what the client still sends *)

  (* Deadlines that all come the same time after they are set, so that the
     first set is the first to come. *)
  module Deadlines = struct
    type deadline = {
      at : float;
      mutable live : bool;
      mutable on_expiry : unit -> unit;
    }

    type t = {
      delay : float;
      queue : deadline Queue.t;
      mutable cancelled : int; (* those in the queue *)
    }

    let create delay = { delay; queue = Queue.create (); cancelled = 0 }

    let rec first t =
      match Queue.peek_opt t.queue with
      | Some d when not d.live ->
          ignore (Queue.pop t.queue : deadline);
          t.cancelled <- t.cancelled - 1;
          first t
      | d -> d

    let next t = match first t with Some d -> d.at | None -> Float.infinity

    (* The functions of those that have come, the first set first. *)
    let take_due t ~now =
      let rec take acc =
        match first t with
        | Some d when d.at <= now ->
            ignore (Queue.pop t.queue : deadline);
            d.live <- false;
            let f = d.on_expiry in
            d.on_expiry <- ignore;
            take (f :: acc)
        | _ -> List.rev acc
      in
      take []

    let cancel t d =
      if d.live then (
        d.live <- false;
        d.on_expiry <- ignore;
        t.cancelled <- t.cancelled + 1;
        let n = Queue.length t.queue in
        if n > 32 && 2 * t.cancelled > n then (
          let live = Queue.create () in
          Queue.iter (fun d -> if d.live then Queue.push d live) t.queue;
          Queue.clear t.queue;
          Queue.transfer live t.queue;
          t.cancelled <- 0))

    let add t on_expiry =
      let d = { at = R.now () +. t.delay; live = true; on_expiry } in
      Queue.push d t.queue;
      d

    let clear t =
      Queue.iter
        (fun d ->
          d.live <- false;
          d.on_expiry <- ignore)
        t.queue;
      Queue.clear t.queue;
      t.cancelled <- 0
  end

  (* How long a connection whose output has ended goes on reading: until the
     client has sent nothing for the first, and the second at most. Over
     HTTP/2, what it sends, short of an upload, is only what was on its way. *)
  let linger_idle = function Some `Http2 -> 1. | _ -> 5.
  let linger_total = 30.

  let serve_connection ?external_tls ?(started = R.now ()) ?peer
      ?client_certificate ~place t socket =
    if t.closed || t.draining then (
      R.close socket;
      return ())
    else
      let context = place.context in
      (* That of its start, whatever [set_config] does. *)
      let config = t.config in
      let requests_seen = ref 0 in
      let in_flight = ref 0 in
      let writing = ref false in
      let conn_draining = ref false in
      let closing = ref false in
      let closed = ref false in
      let input_ended = ref false in
      (* One lazy deadline timer per connection covers header_timeout,
         idle_timeout, write_timeout, and read_timeout. Extending a deadline
         only updates a float or pushes onto a FIFO queue ([Deadlines]: the
         reads of requests' bodies, and HTTP/2 responses that the client's
         windows hold back); a new R.timer is
         only armed when a deadline moves earlier than [scheduled_at],
         avoiding per-request, per-read, and per-write timer churn. *)
      let conn_mode = ref None_ in
      let mode_since = ref started in
      let conn_deadline = ref Float.infinity in
      (* When to look for the client's end, during a request over HTTP/1.1. It
         has a timer of its own, which is left to fire: with the other one, it
         would cancel the long time of an idle connection at each firing, and
         some event loops keep a cancelled timer until its time comes. *)
      let watch_deadline = ref Float.infinity in
      let watch_armed = ref false and watch_cancel = ref ignore in
      let write_deadline = ref Float.infinity in
      let write_on_timeout = ref ignore in
      let linger_until = ref None in
      let read_deadlines = Deadlines.create config.read_timeout in
      let window_deadlines = Deadlines.create config.write_timeout in
      let scheduled_at = ref Float.infinity in
      let timer_cancel = ref ignore in
      let cancel_timer () =
        !timer_cancel ();
        timer_cancel := ignore;
        scheduled_at := Float.infinity;
        conn_deadline := Float.infinity;
        watch_deadline := Float.infinity;
        !watch_cancel ();
        watch_cancel := ignore;
        write_deadline := Float.infinity;
        write_on_timeout := ignore;
        conn_mode := None_;
        Deadlines.clear read_deadlines;
        Deadlines.clear window_deadlines
      in
      let update_conn_timer_ref = ref (fun ~activity:_ () -> ()) in
      let maybe_finish_drain_ref = ref (fun () -> ()) in
      let start_read_timer_ref = ref (fun _ -> ignore) in
      (* HTTP/2: the requests past [max_concurrent_streams]. A client can have
         more, by resetting streams: the slot is free at once, and the handler
         still runs. *)
      let max_in_flight = max 1 config.max_concurrent_streams in
      let waiting : Connection.request Queue.t = Queue.create () in
      let drop_ended_waiting () =
        let live = Queue.create () in
        Queue.iter
          (fun r -> if Connection.ended r = None then Queue.push r live)
          waiting;
        Queue.clear waiting;
        Queue.transfer live waiting
      in
      let rec start_request r =
        run (fun () ->
            handle t ~config ~peer ~context ~client_certificate
              ~start_read_timer:!start_read_timer_ref r)
      (* A handler, or the page for a request that the server refuses. *)
      and run f =
        in_flight := !in_flight + 1;
        !update_conn_timer_ref ~activity:false ();
        R.spawn t.scope (fun () ->
            R.protect f ~finally:(fun () ->
                in_flight := !in_flight - 1;
                if !in_flight = 0 then watch_deadline := Float.infinity;
                start_waiting ();
                !update_conn_timer_ref ~activity:false ();
                !maybe_finish_drain_ref ()))
      and start_waiting () =
        if !in_flight < max_in_flight then
          match Queue.take_opt waiting with
          | None -> ()
          | Some r ->
              if Connection.ended r = None then start_request r;
              start_waiting ()
      in
      let own_page =
        let make _ ~status ~meth ~target k =
          (* A client can have more of them than streams, by resetting these.
             Over HTTP/1.1, there is one at most besides the handler: the
             connection closes with it. *)
          if !in_flight > max_in_flight then k None
          else
            run (fun () ->
                let* page =
                  refusal_page t ~config ~peer ~status ~meth ~target
                in
                k page;
                return ())
        in
        Option.map make t.refusal_page
      in
      let watch_end_ref = ref ignore in
      let rec arm_watch d =
        watch_armed := true;
        watch_cancel :=
          R.timer t.scope d (fun () ->
              watch_armed := false;
              watch_cancel := ignore;
              if Float.is_finite !watch_deadline then
                let left = !watch_deadline -. R.now () in
                if left > 0. then arm_watch (Float.max 0.001 left)
                else (
                  watch_deadline := Float.infinity;
                  !watch_end_ref ()))
      in
      let start_watch () =
        watch_deadline := R.now () +. watch_after;
        if not (!watch_armed || !closed) then arm_watch watch_after
      in
      let c =
        Connection.create ?tls:t.tls ?external_tls
          ~tls_tracing:config.tls_tracing ~protocols:config.protocols
          ~max_concurrent:config.max_concurrent_streams
          ~max_resets:config.max_resets ~window:config.stream_window
          ~connection_window:config.connection_window ~now:R.now
          ~on_refused:(refused t ~peer) ?refusal_page:own_page
          ~max_target:config.max_target ~max_headers:config.max_headers
          ~new_pace:(fun () ->
            Connection.Pace.create ~rate:config.min_data_rate
              ~allowance:config.write_timeout)
          ~on_request:(fun r ->
            requests_seen := !requests_seen + 1;
            if Connection.request_protocol r = `Http1 then start_watch ();
            if
              !in_flight < max_in_flight
              || Connection.request_protocol r = `Http1
            then start_request r
            else (
              if Queue.length waiting >= 2 * max_in_flight then
                drop_ended_waiting ();
              Queue.push r waiting))
          ()
      in
      (watch_end_ref := fun () -> Connection.watch_end c);
      (* The socket closes once the writing is over: a read that waits then
         ends. *)
      let close () =
        if not !closed then (
          closed := true;
          closing := true;
          cancel_timer ();
          R.close socket)
      in
      let drain_conn_ref = ref ignore in
      let entry =
        {
          c;
          drain = (fun () -> !drain_conn_ref ());
          close_socket = close;
          close_timer = ignore;
        }
      in
      let timer_armed = ref false in
      let arm_close_timer () =
        (* The server's [close] has set its own. *)
        if not (!timer_armed || t.closed) then (
          timer_armed := true;
          entry.close_timer ();
          entry.close_timer <-
            R.timer t.scope (Float.min 1. config.write_timeout) close)
      in
      place.entry.unused_since <-
        (fun () ->
          match !conn_mode with
          | (Idle | Initial)
            when !in_flight = 0 && (not !closing) && Connection.is_quiet c ->
              Some !mode_since
          | _ -> None);
      on_make_way place (fun () ->
          Connection.shutdown c;
          arm_close_timer ());
      let rec ensure_timer () =
        if not !closed then
          let next =
            Float.min
              (Float.min !write_deadline !conn_deadline)
              (Float.min
                 (Deadlines.next read_deadlines)
                 (Deadlines.next window_deadlines))
          in
          if next < !scheduled_at then (
            !timer_cancel ();
            timer_cancel := ignore;
            scheduled_at := next;
            if Float.is_finite next then
              let d = Float.max 0. (next -. R.now ()) in
              timer_cancel :=
                R.timer t.scope d (fun () ->
                    timer_cancel := ignore;
                    scheduled_at := Float.infinity;
                    on_timer ()))
      and on_timer () =
        if not !closed then (
          let now = R.now () in
          let reads = Deadlines.take_due read_deadlines ~now in
          let windows = Deadlines.take_due window_deadlines ~now in
          List.iter (fun f -> f ()) reads;
          List.iter (fun f -> f ()) windows;
          if not !closed then
            if now >= !write_deadline then (
              let f = !write_on_timeout in
              write_deadline := Float.infinity;
              write_on_timeout := ignore;
              f ())
            else if now >= !conn_deadline then (
              let mode = !conn_mode in
              conn_deadline := Float.infinity;
              conn_mode := None_;
              match mode with
              | Initial | Partial_head ->
                  Option.iter (Connection.slow c) (Connection.waits_for c);
                  Connection.timeout c;
                  arm_close_timer ()
              | Discarding ->
                  Connection.timeout c;
                  arm_close_timer ()
              | Lingering -> close ()
              | Idle ->
                  Connection.shutdown c;
                  arm_close_timer ()
              | None_ -> ensure_timer ())
            else ensure_timer ())
      in
      (start_read_timer_ref :=
         if not (Float.is_finite config.read_timeout) then fun _ -> ignore
         else fun on_expiry ->
           let d = Deadlines.add read_deadlines on_expiry in
           ensure_timer ();
           fun () -> Deadlines.cancel read_deadlines d);
      let start_window_timer on_expiry =
        if not (Float.is_finite config.write_timeout) then ignore
        else
          let d = Deadlines.add window_deadlines on_expiry in
          ensure_timer ();
          fun () -> Deadlines.cancel window_deadlines d
      in
      let start_write_timer on_timeout =
        write_on_timeout := on_timeout;
        write_deadline := R.now () +. config.write_timeout;
        ensure_timer ()
      in
      let stop_write_timer () =
        write_deadline := Float.infinity;
        write_on_timeout := ignore
      in
      let maybe_finish_drain () =
        if
          !conn_draining && (not !closing) && !in_flight = 0 && (not !writing)
          && Connection.writer_idle c
          && (not (Connection.is_upgraded c))
          && Connection.protocol c <> Some `Http2
        then (
          Connection.shutdown c;
          arm_close_timer ())
      in
      maybe_finish_drain_ref := maybe_finish_drain;
      (drain_conn_ref :=
         fun () ->
           if not !conn_draining then (
             conn_draining := true;
             Connection.drain c;
             !update_conn_timer_ref ~activity:false ();
             maybe_finish_drain ()));
      let desired_mode () =
        if !linger_until <> None then Lingering
        else if !closing || !in_flight > 0 then None_
        else if Connection.discarding c then
          if !writing then None_ else Discarding
        else if !conn_draining || Connection.has_unsent c then None_
        else if !requests_seen = 0 then Initial
        else if Connection.has_partial_head c then Partial_head
        else if !writing then None_
        else Idle
      in
      let update_conn_timer ~activity () =
        let mode = desired_mode () in
        if mode <> !conn_mode || (activity && (mode = Idle || mode = Lingering))
        then (
          if mode <> !conn_mode then mode_since := R.now ();
          conn_mode := mode;
          (match mode with
          | None_ -> conn_deadline := Float.infinity
          | Initial ->
              (* From the connection's start, the handshake's included, even
                 if the mode changed in between, while the server wrote. *)
              conn_deadline := started +. config.header_timeout
          | Partial_head ->
              conn_deadline :=
                if Float.is_finite config.header_timeout then
                  R.now () +. config.header_timeout
                else Float.infinity
          | Discarding -> conn_deadline := R.now () +. config.read_timeout
          | Idle ->
              conn_deadline :=
                if Float.is_finite config.idle_timeout then
                  R.now () +. config.idle_timeout
                else Float.infinity
          | Lingering ->
              conn_deadline :=
                Float.min
                  (Option.value !linger_until ~default:Float.infinity)
                  (R.now ()
                  +. Float.min
                       (linger_idle (Connection.protocol c))
                       config.read_timeout));
          ensure_timer ());
        match mode with
        | (Idle | Initial) when Pool.has_waiters t.pool -> Pool.make_room t.pool
        | _ -> ()
      in
      update_conn_timer_ref := update_conn_timer;
      let set_writing w =
        if !writing <> w then (
          writing := w;
          update_conn_timer ~activity:false ())
      in
      let on_writer_idle () =
        Connection.settle c;
        set_writing false;
        let more = Connection.check_unsent c ~start:start_window_timer in
        update_conn_timer ~activity:false ();
        maybe_finish_drain ();
        more
      in
      (* The time that [arm_close_timer] gives the last write must not cut
         this short, but that of the server's [close] must. *)
      let start_lingering () =
        Connection.should_linger c && (not !input_ended) && (not !closed)
        &&
        (if not t.closed then (
           entry.close_timer ();
           entry.close_timer <- ignore);
         linger_until :=
           Some (R.now () +. Float.min linger_total config.read_timeout);
         update_conn_timer ~activity:false ();
         true)
      in
      t.conns <- entry :: t.conns;
      update_conn_timer ~activity:false ();
      let writer_done = ref None and writer_ended = ref false in
      R.spawn t.connection_scope (fun () ->
          R.catch
            (fun () ->
              R.protect
                (fun () ->
                  write_loop ~config c socket ~close ~start_lingering
                    ~arm_close_timer ~set_writing ~on_writer_idle
                    ~start_write_timer ~stop_write_timer)
                ~finally:(fun () ->
                  stop_write_timer ();
                  writer_ended := true;
                  Option.iter (fun k -> k ()) !writer_done))
            (fun e ->
              report t e;
              return ()));
      R.catch
        (fun () ->
          R.protect
            (fun () ->
              let* () =
                read_loop c socket ~on_activity:(fun activity ->
                    update_conn_timer ~activity ())
              in
              let wait_for_writer () =
                if !writer_ended then return ()
                else
                  R.wait (fun k ->
                      writer_done := Some k;
                      fun () -> writer_done := None)
              in
              if Connection.should_linger c && not !closed then (
                (* From now on, as the client may read the response only once
                   it has sent all of its request. *)
                let* () =
                  discard_input socket ~on_activity:(fun () ->
                      update_conn_timer ~activity:true ())
                in
                input_ended := true;
                wait_for_writer ())
              else wait_for_writer ())
            ~finally:(fun () ->
              closing := true;
              cancel_timer ();
              Queue.clear waiting;
              if not !writer_ended then Connection.shutdown c;
              entry.close_timer ();
              entry.close_timer <- ignore;
              close ();
              Connection.settle_all c;
              t.conns <- List.filter (fun e' -> e' != entry) t.conns;
              place.leave ();
              wake_drain t))
        (fun e ->
          report t e;
          return ())

  let serve ?next ?peer ?context t socket =
    accept ?next ?peer ?context t
      ~close:(fun () -> R.close socket)
      (fun place -> serve_connection ?peer ~place t socket)

  let serve_tls ?started ?peer ?client_certificate ~place t ~protocol socket =
    if t.tls <> None then
      invalid_arg "Httpd.Server.serve_tls: server already has ocaml-tls";
    if not (List.mem protocol t.config.protocols) then
      invalid_arg "Httpd.Server.serve_tls: protocol not allowed";
    serve_connection ~external_tls:protocol ?started ?peer ?client_certificate
      ~place t socket
end
