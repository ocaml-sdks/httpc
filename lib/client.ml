module type RUNNER = sig
  include Runner.S

  val with_timeout :
    scope -> float -> (unit -> 'a io) -> [ `Ok of 'a | `Timeout ] io

  val connect :
    scope ->
    host:string ->
    port:int ->
    local_only:bool ->
    on_cancel:((unit -> unit) -> unit) ->
    socket io

  val resolve : scope -> string -> Ipaddr.t list io

  val start_tls :
    scope ->
    socket ->
    host:string ->
    port:int ->
    alpn:string list ->
    (socket * string option) io
end

exception Handshake_refused of string
exception Input_cut

module Url = Navette_kit.Url

type meth = Navette_kit.Method.t

let meth_to_string = Navette_kit.Method.to_string
let meth_of_string = Navette_kit.Method.of_string

type tls =
  | Ocaml_tls of X509.Authenticator.t
  | Ocaml_tls_deferred of
      (unit -> (X509.Authenticator.t, [ `Msg of string ]) result)
  | Runner_tls
  | No_tls

(* Whether [s] contains [sub]. *)
let contains s sub =
  let n = String.length s and m = String.length sub in
  if m = 0 then true
  else if m > n then false
  else
    let first = String.unsafe_get sub 0 in
    let limit = n - m in
    let rec match_from i j =
      j = m
      || String.unsafe_get s (i + j) = String.unsafe_get sub j
         && match_from i (j + 1)
    in
    let rec at i =
      if i > limit then false
      else if String.unsafe_get s i = first && match_from i 1 then true
      else at (i + 1)
    in
    at 0

type certificate = { chain : X509.Certificate.t list; key : X509.Private_key.t }

(* What Tls.Config.client checks of a client's certificate: that the key
   is that of the first certificate, that an RSA key is long enough, and
   that the chain is signed in order. Its messages name no key material. *)
let check_certificate c =
  match
    Tls.Config.client
      ~authenticator:(fun ?ip:_ ~host:_ _ -> Ok None)
      ~certificates:(`Single (c.chain, c.key))
      ()
  with
  | Ok _ -> Ok c
  | Error (`Msg m) -> Error (`Msg ("the client certificate: " ^ m))

(* x509's messages on a key that it cannot read are not shown: a parser's
   message might quote the bytes it read. *)
let certificate_of_pem ~chain ~key =
  match X509.Certificate.decode_pem_multiple chain with
  | Error (`Msg m) -> Error (`Msg ("the client certificate: " ^ m))
  | Ok [] -> Error (`Msg "the client certificate: no certificate")
  | Ok chain -> (
      match X509.Private_key.decode_pem key with
      | Ok key -> check_certificate { chain; key }
      | Error _ ->
          Error
            (`Msg
               (if contains key "ENCRYPTED" then
                  "the client certificate's key is encrypted: decrypt it first \
                   (ocaml-tls takes unencrypted keys only)"
                else
                  "the client certificate's key is not a PEM private key that \
                   x509 reads (PRIVATE KEY, RSA PRIVATE KEY or EC PRIVATE KEY, \
                   unencrypted)")))

let certificate_of_files ~chain ~key =
  let read file =
    match In_channel.with_open_bin file In_channel.input_all with
    | s -> Ok s
    | exception Sys_error m -> Error (`Msg m)
  in
  match (read chain, read key) with
  | Error e, _ | _, Error e -> Error e
  | Ok chain, Ok key -> certificate_of_pem ~chain ~key

type proxy = Proxy.config =
  | From_env
  | No_proxy
  | Proxy of { url : string; no_proxy : string }

type cleartext = Cleartext_anywhere | Cleartext_local | No_cleartext
type protocol = [ `Http1 | `Http2 | `Http2_cleartext ]

type decoder_instance = {
  next :
    unit ->
    [ `Output of Bigstringaf.t * int * int | `Await | `End | `Error of string ];
  input : Bigstringaf.t -> off:int -> len:int -> unit;
  finish : unit -> unit;
  close : unit -> unit;
}

type decoder = { encoding : string; create : unit -> decoder_instance }

type config = {
  max_connections : int;
  idle_timeout : float;
  http2_idle_timeout : float;
  http2_idle_ping : float;
  http2_idle_ping_interval : float;
  http2_busy_ping : float;
  http2_stream_window : int;
  connect_timeout : float;
  protocols : protocol list;
  ping_timeout : float;
  max_lifetime : float;
  non_idempotent_reuse : float;
  queue_timeout : float;
  response_timeout : float;
  read_timeout : float;
  fail_fast : float;
  decompress : bool;
  decoders : decoder list;
  max_decompressed : int;
  proxy : proxy;
  cleartext : cleartext;
  cleartext_proxy_password : bool;
  sensitive_headers : string list;
  tls_tracing : bool;
}

let default_config =
  {
    max_connections = 8;
    idle_timeout = 30.;
    http2_idle_timeout = 90.;
    http2_idle_ping = 20.;
    http2_idle_ping_interval = 30.;
    http2_busy_ping = infinity;
    http2_stream_window = Connection.default_stream_window;
    connect_timeout = 20.;
    protocols = [ `Http1; `Http2 ];
    ping_timeout = 5.;
    max_lifetime = 600.;
    non_idempotent_reuse = 5.;
    queue_timeout = infinity;
    response_timeout = 60.;
    read_timeout = 60.;
    fail_fast = 0.;
    decompress = false;
    decoders = [];
    max_decompressed = 64 * 1024 * 1024;
    proxy = From_env;
    cleartext = Cleartext_local;
    cleartext_proxy_password = false;
    sensitive_headers =
      [
        "auth";
        "cookie";
        "key";
        "token";
        "secret";
        "password";
        "session";
        "signature";
      ];
    tls_tracing = false;
  }

(* After the messages of [Cleartext_local]. *)
let cleartext_hint = ": use https://, or set cleartext to Cleartext_anywhere"

(* Whether going through this proxy sends its password in cleartext, which
   [config.cleartext_proxy_password] does not allow. *)
let exposes_password config (p : Proxy.t) =
  (not config.cleartext_proxy_password)
  && p.kind <> Https
  && (p.authorization <> None || p.credentials <> None)

let gunzip_decoder () =
  let g = Gunzip.create () in
  {
    next = (fun () -> Gunzip.next g);
    input = (fun buf ~off ~len -> Gunzip.input g buf ~off ~len);
    finish = (fun () -> Gunzip.finish g);
    close = (fun () -> Gunzip.close g);
  }

let validate_and_build_accept_encoding decoders =
  let rec dedup acc = function
    | [] -> List.rev acc
    | name :: rest ->
        let lc = String.lowercase_ascii name in
        if List.mem lc acc then dedup acc rest else dedup (lc :: acc) rest
  in
  List.iter
    (fun (d : decoder) ->
      let lc = String.lowercase_ascii d.encoding in
      if
        (not (Navette_kit.Headers.is_name d.encoding))
        || lc = "identity" || lc = "*"
      then
        invalid_arg
          (Printf.sprintf "Httpc.Client.create: invalid decoder encoding %S"
             d.encoding))
    decoders;
  let names =
    dedup [] (List.map (fun (d : decoder) -> d.encoding) decoders @ [ "gzip" ])
  in
  String.concat ", " names

let find_decoder decoders coding =
  match
    List.find_opt
      (fun (d : decoder) -> String.lowercase_ascii d.encoding = coding)
      decoders
  with
  | Some d -> Some d.create
  | None -> (
      match coding with "gzip" | "x-gzip" -> Some gunzip_decoder | _ -> None)

type phase = [ `Prepare | `Queue | `Connect | `Response | `Body ]

type limit =
  [ `Queue_timeout
  | `Connect_timeout
  | `Start_timeout
  | `Attempt_timeout
  | `Response_timeout
  | `Headers_timeout
  | `Total_timeout
  | `Read_timeout
  | `Idle_timeout ]

type timeout = { phase : phase; limit : limit }

type error = {
  sent : bool;
  reused : bool;
  reason :
    [ `Url of string
    | `Invalid_request of string
    | `Connect of string
    | `Client_closed
    | `Aborted
    | `Timeout of timeout
    | `Closed_before_response
    | `Malformed_response of string
    | `Failed of string
    | `Reset of int
    | `Refused
    | `Body of string
    | `Decompression of string
    | `Too_large of int ];
}

type goaway = { last_stream : int; code : int; debug : string }

type connect_timeout = {
  after : float;
  phase : [ `Tcp | `Proxy | `Tls | `Http2 ];
}

type event_kind =
  [ `Connected of [ `Http1 | `Http2 ]
  | `Connect_failed of string
  | `Connect_timeout of connect_timeout
  | `Goaway of goaway
  | `Ping_sent of [ `Busy | `Idle | `Check ]
  | `Ping_acked of float
  | `Closed of string option ]

type event = { connection : int; host : string; port : int; what : event_kind }

type connection_info = {
  connection : int;
  host : string;
  port : int;
  protocol : [ `Http1 | `Http2 ] option;
  requests : int;
  age : float;
  leaving : bool;
}

type stats = {
  opened : int;
  connect_failures : int;
  failures : int;
  retired : int;
  goaways : int;
  requests : int;
  reused : int;
  sent_again : int;
  unanswered_pings : int;
  idle_pings : int;
  busy_pings : int;
}

let no_stats =
  {
    opened = 0;
    connect_failures = 0;
    failures = 0;
    retired = 0;
    goaways = 0;
    requests = 0;
    reused = 0;
    sent_again = 0;
    unanswered_pings = 0;
    idle_pings = 0;
    busy_pings = 0;
  }

let error_to_string e =
  let reason =
    match e.reason with
    | `Url m -> m
    | `Invalid_request m -> "invalid request: " ^ m
    | `Connect m -> "cannot connect: " ^ m
    | `Client_closed -> "the client is closed"
    | `Aborted -> "aborted by the program"
    | `Timeout { phase; limit } ->
        let doing =
          match phase with
          | `Prepare -> "preparing the request"
          | `Queue -> "waiting for a connection"
          | `Connect -> "connecting"
          | `Response -> "waiting for the response"
          | `Body -> "reading the response's body"
        and limit =
          match limit with
          | `Queue_timeout -> "queue_timeout"
          | `Connect_timeout -> "connect_timeout"
          | `Start_timeout -> "start_timeout"
          | `Attempt_timeout -> "attempt_timeout"
          | `Response_timeout -> "response_timeout"
          | `Headers_timeout -> "headers_timeout"
          | `Total_timeout -> "total_timeout"
          | `Read_timeout -> "read_timeout"
          | `Idle_timeout -> "idle_timeout"
        in
        Printf.sprintf "timeout while %s (%s)" doing limit
    | `Closed_before_response -> "the connection closed before the response"
    | `Malformed_response m -> "malformed response: " ^ m
    | `Failed m -> m
    | `Reset code -> Connection.reset_to_string code
    | `Refused -> "the server refused the request, without processing it"
    | `Body m -> "the request's body failed: " ^ m
    | `Decompression m -> "the response's body cannot be decompressed: " ^ m
    | `Too_large n ->
        Printf.sprintf "the response's body is larger than %d bytes" n
  in
  reason
  ^ (if e.sent || e.reason = `Refused then "" else " (the request was not sent)")
  ^ if e.reused then " (on a reused connection)" else ""

let is_retryable_unsent e =
  (not e.sent)
  &&
  match e.reason with
  | `Url _ | `Invalid_request _ | `Client_closed | `Aborted -> false
  | `Connect _ | `Timeout _ | `Closed_before_response | `Malformed_response _
  | `Failed _ | `Reset _ | `Refused | `Body _ | `Decompression _ | `Too_large _
    ->
      true

module type S = sig
  type 'a io
  type t

  type body =
    | Empty
    | String of string
    | Stream of {
        length : int64 option;
        next : unit -> string option io;
        release : unit -> unit;
      }

  val stream :
    ?length:int64 ->
    ?release:(unit -> unit) ->
    (unit -> string option io) ->
    body

  module Body : sig
    type t

    val next : t -> (string option, error) result io

    type slice = { buf : Bigstringaf.t; off : int; len : int }

    val next_slice : t -> (slice option, error) result io
    val iter_slices : t -> (slice -> unit) -> (unit, error) result io
    val fold : t -> init:'a -> ('a -> string -> 'a io) -> ('a, error) result io
    val iter : t -> (string -> unit io) -> (unit, error) result io
    val abort : t -> unit
    val set_idle_timeout : t -> float -> unit
    val to_string : ?max:int -> t -> (string, error) result io
    val to_string_prefix : max:int -> t -> (string * bool, error) result io
    val trailers : t -> (string * string) list
  end

  type 'body response_of = {
    status : int;
    headers : (string * string) list;
    body : 'body;
  }

  type response = Body.t response_of

  val request :
    t ->
    ?start_timeout:float ->
    ?attempt_timeout:float ->
    ?headers_timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?total_timeout:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    ?headers:(string * string) list ->
    ?body:body ->
    ?max:int ->
    meth ->
    string ->
    (string response_of, error) result io

  val with_response :
    t ->
    ?start_timeout:float ->
    ?attempt_timeout:float ->
    ?headers_timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?total_timeout:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    ?headers:(string * string) list ->
    ?body:body ->
    meth ->
    string ->
    (response -> ('a, error) result io) ->
    ('a, error) result io

  val send :
    t ->
    ?start_timeout:float ->
    ?attempt_timeout:float ->
    ?headers_timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?total_timeout:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    ?headers:(string * string) list ->
    ?body:body ->
    meth ->
    string ->
    (response, error) result io

  module Upgraded : sig
    type t

    val headers : t -> (string * string) list
    val read : t -> (string option, error) result io
    val read_slice : t -> (Body.slice option, error) result io
    val write : t -> string -> (unit, error) result io
    val close : t -> unit

    val with_timeout :
      t -> float -> (unit -> 'a io) -> [ `Ok of 'a | `Timeout ] io

    val timer : t -> float -> (unit -> unit) -> unit -> unit
    val spawn : t -> (unit -> unit io) -> unit
  end

  val upgrade :
    t ->
    ?start_timeout:float ->
    ?attempt_timeout:float ->
    ?headers_timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?headers:(string * string) list ->
    protocol:string ->
    meth ->
    string ->
    ([ `Upgraded of Upgraded.t | `Response of response ], error) result io

  val connections : t -> int
  val connection_list : t -> connection_info list
  val stats : t -> stats
  val close : t -> unit
  val error_to_string : error -> string
  val is_retryable_unsent : error -> bool

  module Io : sig
    val report : t -> exn -> unit
    val return : 'a -> 'a io
    val bind : 'a io -> ('a -> 'b io) -> 'b io
    val map : ('a -> 'b) -> 'a io -> 'b io
    val fail : exn -> 'a io
    val catch : (unit -> 'a io) -> (exn -> 'a io) -> 'a io
    val protect : (unit -> 'a io) -> finally:(unit -> unit) -> 'a io
    val now : unit -> float
    val sleep : t -> float -> unit io

    val with_timeout :
      t -> float -> (unit -> 'a io) -> [ `Ok of 'a | `Timeout ] io

    module Semaphore : sig
      type t

      val create : int -> t
      val use : t -> (unit -> 'a io) -> 'a io
    end
  end
end

(* What httpc asks of a server's TLS on top of the authenticator, with
   ocaml-tls, as OpenSSL does at security level 2: RSA keys of 2048 bits
   at least in the chain, and no finite-field Diffie-Hellman, where the
   server chooses the group, and may choose a weak one. ocaml-tls takes
   RSA keys from 1024 bits, and groups from 1024 bits. TLS 1.3's
   Diffie-Hellman groups are named, so they stay. *)
let min_rsa_bits = 2048

let strict_authenticator (authenticator : X509.Authenticator.t) :
    X509.Authenticator.t =
 fun ?ip ~host certificates ->
  let small c =
    match X509.Certificate.public_key c with
    | `RSA key -> Mirage_crypto_pk.Rsa.pub_bits key < min_rsa_bits
    | _ -> false
  in
  match authenticator ?ip ~host certificates with
  | Ok chain as ok -> (
      let checked =
        match (chain, certificates) with
        | Some (chain, anchor), _ -> chain @ [ anchor ]
        | None, leaf :: _ -> [ leaf ]
        | None, [] -> []
      in
      match List.find_opt small checked with
      | None -> ok
      | Some c ->
          Error
            (`Msg
               (Format.asprintf "an RSA key under %d bits, in %a" min_rsa_bits
                  X509.Distinguished_name.pp
                  (X509.Certificate.subject c))))
  | Error _ as e -> e

let ciphers = List.filter Tls.Ciphersuite.ecdhe Tls.Config.Ciphers.default

module Make (R : RUNNER) = struct
  type 'a io = 'a R.io

  let ( let* ) = R.bind
  let return = R.return

  type conn = {
    c : Connection.t;
    id : int; (* the connections are numbered from 1 *)
    to_host : string; (* whose connection it is, or the proxy's if shared *)
    to_port : int;
    opened_at : float;
    mutable at_end : event_kind -> unit; (* gives its last event, once *)
    mutable failure_at_shutdown : string option;
        (* why it failed before the client closed it, if it did *)
    mutable socket : R.socket option;
    mutable socket_closed : bool;
    mutable writing : bool; (* the writing loop runs *)
    mutable writing_last : bool; (* [R.write_last] is in progress *)
    mutable connected : bool; (* the socket is connected *)
    mutable ready_once : bool;
    mutable reserved : int; (* given to requests not started on it yet *)
    mutable served : int;
    mutable is_idle : bool;
    mutable idle_timer : (unit -> unit) option; (* cancels it *)
    mutable idle_due : float; (* when that timer goes off *)
    mutable idle_ping : unit -> unit; (* cancels the next idle PING *)
    mutable busy_ping : (unit -> unit) option;
        (* HTTP/2, while requests are in progress: cancels the timer that
           checks for [http2_busy_ping] seconds without a byte *)
    mutable last_heard : float;
        (* when bytes last came from the server, or the connection last
           became busy if later *)
    mutable shut : bool; (* closed by us *)
    mutable gone : bool; (* out of the pool *)
    mutable suspect : (unit -> unit) option;
        (* HTTP/2: a PING waits for its acknowledgement. Cancels the PING's
           timer. *)
    mutable hold : [ `No | `Ping | `Silence ];
        (* HTTP/2: the connection takes no request, until the PING's
           acknowledgement, or for [`Silence] any byte from the server *)
    mutable hold_at : float; (* when [hold_timer] goes off, or [infinity] *)
    mutable hold_timer : unit -> unit;
        (* cancels the timer that starts [`Silence] *)
    mutable last_read : float; (* when bytes last came from the server *)
    mutable pings : int;
        (* the PINGs sent since the server's last HEADERS or DATA frame,
           which was the one numbered [pings_after] *)
    mutable pings_after : int;
    mutable idle_timeout : float;
        (* the configuration's, or less if the server says it closes
           sooner (HTTP/1.1's [Keep-Alive: timeout=N]) *)
    mutable last_used : float; (* when it was last given or freed *)
    mutable lifetime_timer : unit -> unit; (* cancels it *)
    mutable connect_timer : unit -> unit; (* cancels the connect timeout *)
    mutable stop_connect : unit -> unit; (* stops R.connect in progress *)
    mutable failure_counted : bool;
    mutable yield_on_handover : bool;
    mutable close_soon : unit -> unit;
        (* closes the socket in a second, once: a write may wait for a peer
           that reads nothing *)
    mutable close_soon_timer : unit -> unit; (* cancels close_soon's timer *)
  }

  type waiter = {
    mutable done_ : bool;
    idempotent : bool;
    unused_only : bool;
        (* sent again after a reused connection closed: over HTTP/1.1, only
           a connection that has carried no request *)
    mutable give : (conn, error) result -> unit;
    mutable queue_left : float; (* of [queue_timeout] *)
    mutable due : float;
        (* when that time ends; [infinity] while it does not run, as when a
           connection opens for it *)
  }

  type channel = {
    send : string list -> unit io;
    receive : unit -> string io; (* [""] at the end of the input *)
  }

  (* How a host's connections reach it: directly; through an http:// or
     https:// proxy, which takes http requests in absolute form, the host
     being the proxy; through such a proxy's tunnel (CONNECT), for https;
     or through a SOCKS5 proxy's, for any URL. *)
  type route =
    | Direct
    | Forward of Proxy.t
    | Tunnel of Proxy.t
    | Socks of Proxy.t

  type host = {
    https : bool;
    http1_only : bool;
        (* for requests that ask to switch protocols, over HTTP/1.1 only *)
    name : string;
    port : int;
    route : route;
    mutable conns : conn list;
    waiters : waiter Queue.t;
    mutable queue_timer : (float * (unit -> unit)) option;
        (* one for all the waiters: when it goes off, and what cancels it *)
    mutable protocol : [ `Unknown | `Http1 | `Http2 ];
        (* that of the last connection ready *)
    mutable down : (float * string) option;
        (* with [fail_fast]: until when requests fail at once, and why *)
    mutable tickets : (Tls.Core.psk13 * Tls.Core.epoch_data) list;
        (* ocaml-tls: the server's TLS 1.3 tickets, oldest first, to
           resume its sessions *)
  }

  (* A request's timeouts are deadlines in a queue, one for each
     duration, which a single timer of the runner watches: a request sets
     and cancels its deadlines without a timer of its own, which in Eio is
     a fibre. In a queue, the deadlines come in the order they were set,
     and the timer goes off at the first one. A cancelled deadline leaves
     the queue once it is at the front, or when the queue holds more
     cancelled deadlines than others; it lets go of its function at once,
     so that the GC does not keep a request's state for it. *)
  type deadline = {
    at : float;
    mutable on_expiry : unit -> unit; (* [ignore] once cancelled *)
    mutable live : bool;
  }

  type deadlines = {
    duration : float; (* its key in the table *)
    queue : deadline Queue.t;
    mutable cancelled : int; (* in the queue *)
    mutable armed : bool; (* the timer is set *)
    mutable cancel_timer : unit -> unit; (* cancels the timer *)
  }

  type t = {
    config : config;
    sensitive : string list; (* [config.sensitive_headers] in lowercase *)
    accept_encoding : string;
    tls : tls;
    authenticator : (X509.Authenticator.t, string) result Lazy.t option;
        (* ocaml-tls's, made at the first connection that needs it *)
    certificate : certificate option;
    proxy : https:bool -> host:string -> (Proxy.t option, string) result;
    scope : R.scope;
    hosts : (string, host) Hashtbl.t;
    mutable last_host : host option;
    deadlines : (float, deadlines) Hashtbl.t; (* by duration *)
    mutable stats : stats;
    mutable closing : bool; (* by [close]: no new requests *)
    mutable ended : bool; (* with its scope: nothing can go on *)
    alive : unit -> bool;
    on_close : unit -> unit;
    on_error : exn -> unit;
    on_event : event -> unit;
    all : (int, conn) Hashtbl.t;
        (* the connections by number, until their last event: those that left
           the pool too *)
  }

  let report t e = try t.on_error e with _ -> ()

  let tell t conn what =
    try
      t.on_event
        { connection = conn.id; host = conn.to_host; port = conn.to_port; what }
    with e -> report t e

  (* None comes after the last one: the server's answer to the end of a
     connection may still be read, with a GOAWAY. *)
  let event t conn what = if Hashtbl.mem t.all conn.id then tell t conn what

  (* The last event of a connection, once. *)
  let last_event t conn what =
    if Hashtbl.mem t.all conn.id then (
      Hashtbl.remove t.all conn.id;
      tell t conn what)

  let check_nonneg_duration where name d =
    if Float.is_nan d || d < 0. then
      invalid_arg (Printf.sprintf "%s: %s must not be negative" where name)

  let create ~tls ?certificate ?(config = default_config) ?(on_error = ignore)
      ?(on_event = ignore) ?(on_close = ignore) ?(alive = fun () -> true) scope
      =
    if config.protocols = [] then
      invalid_arg "Httpc.Client.create: no protocol in config.protocols";
    if config.max_connections <= 0 then
      invalid_arg "Httpc.Client.create: max_connections must be positive";
    if config.max_decompressed < 0 then
      invalid_arg "Httpc.Client.create: max_decompressed must not be negative";
    let check = check_nonneg_duration "Httpc.Client.create" in
    check "queue_timeout" config.queue_timeout;
    check "idle_timeout" config.idle_timeout;
    check "http2_idle_timeout" config.http2_idle_timeout;
    check "http2_idle_ping" config.http2_idle_ping;
    check "http2_idle_ping_interval" config.http2_idle_ping_interval;
    check "http2_busy_ping" config.http2_busy_ping;
    check "connect_timeout" config.connect_timeout;
    check "ping_timeout" config.ping_timeout;
    check "max_lifetime" config.max_lifetime;
    check "non_idempotent_reuse" config.non_idempotent_reuse;
    check "response_timeout" config.response_timeout;
    check "read_timeout" config.read_timeout;
    check "fail_fast" config.fail_fast;
    if
      Float.is_finite config.http2_idle_ping_interval
      && config.http2_idle_ping_interval <= 0.
    then
      invalid_arg
        "Httpc.Client.create: http2_idle_ping_interval must be positive";
    if
      config.http2_stream_window < 65535
      || Int64.compare (Int64.of_int config.http2_stream_window) 0x7FFF_FFFFL
         > 0
    then
      invalid_arg
        "Httpc.Client.create: http2_stream_window must be from 65535 to 2^31-1";
    let accept_encoding = validate_and_build_accept_encoding config.decoders in
    {
      config;
      sensitive = List.map String.lowercase_ascii config.sensitive_headers;
      accept_encoding;
      tls;
      authenticator =
        (match tls with
        | Ocaml_tls a -> Some (Lazy.from_val (Ok a))
        | Ocaml_tls_deferred make ->
            Some
              (lazy
                (match make () with
                | Ok a -> Ok a
                | Error (`Msg m) -> Error m
                | exception e -> Error (Printexc.to_string e)))
        | Runner_tls | No_tls -> None);
      certificate;
      proxy = Proxy.resolve config.proxy;
      scope;
      hosts = Hashtbl.create 8;
      last_host = None;
      deadlines = Hashtbl.create 4;
      stats = no_stats;
      closing = false;
      ended = false;
      alive;
      on_close;
      on_error;
      on_event;
      all = Hashtbl.create 8;
    }

  let allows t p = List.mem p t.config.protocols

  (* Why the client cannot send a request with that scheme, if it cannot:
     none of its protocols carries it. *)
  let unspoken t ~https ~upgrade =
    if upgrade && not (allows t `Http1) then
      Some
        "an upgrade needs HTTP/1.1, which the client does not speak \
         (config.protocols)"
    else if https && not (allows t `Http1 || allows t `Http2) then
      Some
        "https needs HTTP/1.1 or HTTP/2, which the client does not speak \
         (config.protocols)"
    else if (not https) && not (allows t `Http1 || allows t `Http2_cleartext)
    then
      Some
        "http needs HTTP/1.1 or HTTP/2 in clear, which the client does not \
         speak (config.protocols)"
    else None

  let rec drop_cancelled q =
    match Queue.peek_opt q.queue with
    | Some d when not d.live ->
        ignore (Queue.pop q.queue : deadline);
        q.cancelled <- q.cancelled - 1;
        drop_cancelled q
    | _ -> ()

  let rec arm t q =
    drop_cancelled q;
    match Queue.peek_opt q.queue with
    | None -> (
        (* Empty: out of the table, which keeps a few durations only, so
           that durations used once do not take their places. *)
        q.armed <- false;
        q.cancel_timer ();
        q.cancel_timer <- ignore;
        match Hashtbl.find_opt t.deadlines q.duration with
        | Some q' when q' == q -> Hashtbl.remove t.deadlines q.duration
        | _ -> ())
    | Some d ->
        q.armed <- true;
        q.cancel_timer <-
          R.timer t.scope
            (Float.max 0. (d.at -. R.now ()))
            (fun () -> expire t q)

  and expire t q =
    let now = R.now () in
    let rec due acc =
      drop_cancelled q;
      match Queue.peek_opt q.queue with
      | Some d when d.at <= now ->
          ignore (Queue.pop q.queue : deadline);
          d.live <- false;
          due (d :: acc)
      | _ -> List.rev acc
    in
    let due = due [] in
    arm t q;
    List.iter (fun d -> d.on_expiry ()) due

  let connections t =
    Hashtbl.fold (fun _ h n -> n + List.length h.conns) t.hosts 0

  let connection_list t =
    let now = R.now () in
    Hashtbl.fold
      (fun _ conn l ->
        {
          connection = conn.id;
          host = conn.to_host;
          port = conn.to_port;
          protocol =
            (if conn.ready_once then Connection.protocol conn.c else None);
          requests = Connection.active conn.c;
          age = now -. conn.opened_at;
          leaving = conn.gone || conn.shut;
        }
        :: l)
      t.all []
    |> List.sort (fun (a : connection_info) (b : connection_info) ->
        compare a.connection b.connection)

  let cancel_idle_deadlines t =
    let empty =
      Hashtbl.fold
        (fun k q acc ->
          drop_cancelled q;
          if Queue.is_empty q.queue then (k, q) :: acc else acc)
        t.deadlines []
    in
    List.iter
      (fun (k, q) ->
        q.armed <- false;
        q.cancel_timer ();
        q.cancel_timer <- ignore;
        Hashtbl.remove t.deadlines k)
      empty

  (* The durations that the client's own timers use, request after
     request. *)
  let configured t d =
    let c = t.config in
    d = c.response_timeout || d = c.read_timeout || d = c.queue_timeout
    || d = c.connect_timeout || d = c.ping_timeout || d = c.idle_timeout
    || d = c.http2_idle_timeout

  (* As [R.timer t.scope]. Durations of all sorts, which a caller may give,
     would make as many queues: past a few, they get a timer each. *)
  let deadline t duration on_expiry =
    if not (Float.is_finite duration) then ignore
    else
      match Hashtbl.find_opt t.deadlines duration with
      | None when Hashtbl.length t.deadlines >= 8 ->
          R.timer t.scope duration on_expiry
      | found ->
          let q =
            match found with
            | Some q -> q
            | None ->
                let q =
                  {
                    duration;
                    queue = Queue.create ();
                    cancelled = 0;
                    armed = false;
                    cancel_timer = ignore;
                  }
                in
                Hashtbl.replace t.deadlines duration q;
                q
          in
          let d = { at = R.now () +. duration; on_expiry; live = true } in
          Queue.push d q.queue;
          if not q.armed then arm t q;
          fun () ->
            d.on_expiry <- ignore;
            if d.live then (
              d.live <- false;
              q.cancelled <- q.cancelled + 1;
              drop_cancelled q;
              let n = Queue.length q.queue in
              if n = 0 then (
                if
                  (* Keep the timer armed while the client still has open
                   connections so back-to-back serial requests reuse the same
                   timer without spawning and cancelling one per request; but
                   only for the configuration's durations: one that a caller
                   gives, such as a deadline, may never come again, and would
                   keep a place in the table. *)
                  t.closing
                  || connections t = 0
                  || not (configured t q.duration)
                then (
                  q.armed <- false;
                  q.cancel_timer ();
                  q.cancel_timer <- ignore;
                  match Hashtbl.find_opt t.deadlines q.duration with
                  | Some q' when q' == q ->
                      Hashtbl.remove t.deadlines q.duration
                  | _ -> ()))
              else if q.cancelled > 64 && 2 * q.cancelled > n then (
                let live = Queue.create () in
                Queue.iter (fun d -> if d.live then Queue.push d live) q.queue;
                Queue.clear q.queue;
                Queue.transfer live q.queue;
                q.cancelled <- 0))

  let stats t = t.stats
  let count t f = t.stats <- f t.stats

  (* Connections *)

  let cancel_busy_timer conn =
    match conn.busy_ping with
    | Some cancel ->
        conn.busy_ping <- None;
        cancel ()
    | None -> ()

  (* [http2_busy_ping], raised to its floor: grpc-go's clients send these
     PINGs no more often than every 10 s. *)
  let min_busy_ping = 10.

  let cancel_idle_timer conn =
    conn.is_idle <- false;
    conn.idle_ping ();
    conn.idle_ping <- ignore;
    match conn.idle_timer with
    | Some cancel ->
        conn.idle_timer <- None;
        cancel ()
    | None -> ()

  let release_hold conn =
    conn.hold <- `No;
    conn.hold_at <- infinity;
    conn.hold_timer ();
    conn.hold_timer <- ignore

  let cancel_suspect conn =
    release_hold conn;
    match conn.suspect with
    | Some cancel ->
        conn.suspect <- None;
        cancel ()
    | None -> ()

  (* One that was never ready ends with [connect_failed], unless the client
     closed it. *)
  let closed conn =
    if conn.shut then conn.at_end (`Closed conn.failure_at_shutdown)
    else if conn.ready_once then
      conn.at_end (`Closed (Connection.failure conn.c))

  (* The end of a connection, however it ends: its timers go too, or they
     would keep it for up to its lifetime. *)
  let close_socket conn =
    cancel_idle_timer conn;
    cancel_busy_timer conn;
    cancel_suspect conn;
    conn.lifetime_timer ();
    conn.lifetime_timer <- ignore;
    conn.connect_timer ();
    conn.connect_timer <- ignore;
    conn.close_soon_timer ();
    conn.close_soon_timer <- ignore;
    conn.close_soon <- ignore;
    match conn.socket with
    | Some s when not conn.socket_closed ->
        conn.socket_closed <- true;
        R.close s;
        closed conn
    | _ -> closed conn

  (* The socket closes once the writing is over and the connection is
     done: a reading loop waiting for bytes then ends. A write in progress
     gets a second, as long as [write_last] waits for TLS's close_notify:
     it may be blocked by a peer that reads nothing, which would keep the
     socket and its loops for ever. *)
  let maybe_close_socket conn =
    if
      conn.shut
      || Connection.failure conn.c <> None
      || Connection.is_closed conn.c
    then if conn.writing then conn.close_soon () else close_socket conn

  let shutdown conn =
    if not conn.shut then (
      conn.shut <- true;
      conn.failure_at_shutdown <- Connection.failure conn.c;
      cancel_idle_timer conn;
      cancel_busy_timer conn;
      cancel_suspect conn;
      conn.lifetime_timer ();
      conn.lifetime_timer <- ignore;
      conn.connect_timer ();
      conn.connect_timer <- ignore;
      let stop = conn.stop_connect in
      conn.stop_connect <- ignore;
      stop ();
      Connection.shutdown conn.c;
      maybe_close_socket conn)

  let unused conn = conn.reserved = 0 && Connection.active conn.c = 0

  let rec first_waiter h =
    match Queue.peek_opt h.waiters with
    | Some w when w.done_ ->
        ignore (Queue.pop h.waiters);
        first_waiter h
    | w -> w

  let live_waiters h =
    Queue.fold (fun n w -> if w.done_ then n else n + 1) 0 h.waiters

  let stop_queue_clock w =
    if w.due < infinity then (
      w.queue_left <- Float.max 0. (w.due -. R.now ());
      w.due <- infinity)

  let compact_waiters h =
    let n = Queue.length h.waiters in
    if n > 64 && 2 * live_waiters h < n then (
      let live = Queue.create () in
      Queue.iter (fun w -> if not w.done_ then Queue.push w live) h.waiters;
      Queue.clear h.waiters;
      Queue.transfer live h.waiters)

  let max_hosts = 256

  (* How long an HTTP/2 server may leave a request without a byte before its
     timeout or cancel makes others wait for a PING's answer. *)
  let max_silence = 1.

  (* The PINGs sent without a HEADERS or DATA frame from the server in
     between (see [may_ping]). *)
  let max_pings = 3

  (* The bytes of a GOAWAY's debug data that an event gives: a server may
     send a whole frame of them. *)
  let max_goaway_debug = 1024

  let prune_hosts t =
    if Hashtbl.length t.hosts > max_hosts then (
      let now = R.now () in
      let dead =
        Hashtbl.fold
          (fun k h acc ->
            let down =
              match h.down with Some (until, _) -> now < until | None -> false
            in
            if h.conns = [] && live_waiters h = 0 && not down then k :: acc
            else acc)
          t.hosts []
      in
      List.iter (Hashtbl.remove t.hosts) dead;
      if dead <> [] then t.last_host <- None)

  (* Connections open while waiters have none: over HTTP/1.1, one for each
     waiter; over HTTP/2, or before the protocol is known, one at a time,
     since one may carry them all. *)
  (* TLS 1.3 session resumption, with ocaml-tls: a new connection offers a
     ticket that the server gave on an earlier one, and skips the
     certificate's checks if the server takes it. Each ticket is offered
     once, as RFC 8446 asks, before its lifetime ends. *)
  let max_tickets = 4

  (* ocaml-tls only takes differences of these timestamps, the age of a
     ticket: they come from the runner's monotonic clock, and are dates of
     1970. *)
  let timestamp () =
    Option.value (Ptime.of_float_s (R.now ())) ~default:Ptime.epoch

  let ticket_cache h =
    {
      Tls.Config.lookup = (fun _ -> None);
      ticket_granted =
        (fun psk epoch ->
          let tickets = h.tickets @ [ (psk, epoch) ] in
          h.tickets <-
            List.filteri
              (fun i _ -> i >= List.length tickets - max_tickets)
              tickets);
      lifetime = 0l;
      timestamp;
    }

  (* The newest ticket still valid, with a minute to spare. *)
  let take_ticket h =
    let now = timestamp () in
    let valid ((psk : Tls.Core.psk13), _) =
      let age = Ptime.Span.to_float_s (Ptime.diff now psk.issued_at) in
      let lifetime = Float.min (Int32.to_float psk.lifetime) (7. *. 86400.) in
      age >= 0. && age < lifetime -. 60.
    in
    match List.rev (List.filter valid h.tickets) with
    | [] ->
        h.tickets <- [];
        None
    | ticket :: _ ->
        h.tickets <- List.filter (fun x -> x != ticket && valid x) h.tickets;
        Some ticket

  let rec dispatch ?may_open t h =
    place ?may_open t h;
    queue_clocks t h

  (* [queue_timeout] counts the time that a request waits while nothing is
     being done for it: its clock stops while a connection opens for it,
     which [connect_timeout] limits. Over HTTP/1.1, each connection being
     opened is for one waiter, the first ones first; over HTTP/2, or before
     the protocol is known, it is for them all.

     One timer serves all the waiters, for the first of them that is due, and
     those due together end together: with a timer each, or a dispatch each,
     many waiters would each go through the whole queue. *)
  and queue_clocks t h =
    if Float.is_finite t.config.queue_timeout then (
      let now = R.now () in
      let soon = now +. 1e-6 in
      let opening =
        List.length
          (List.filter
             (fun conn -> (not conn.ready_once) || conn.hold <> `No)
             h.conns)
      in
      let position = ref 0 and late = ref [] and first = ref infinity in
      Queue.iter
        (fun w ->
          if not w.done_ then (
            let served =
              match h.protocol with
              | `Http1 -> !position < opening
              | `Http2 | `Unknown -> opening > 0
            in
            incr position;
            if served then stop_queue_clock w
            else (
              if w.due = infinity then w.due <- now +. w.queue_left;
              (* A timer may come a little early, by rounding. *)
              if w.due <= soon then late := w :: !late
              else if w.due < !first then first := w.due)))
        h.waiters;
      set_queue_timer t h ~now !first;
      if !late <> [] then (
        let late = List.rev !late in
        (* All of them first: what a [give] runs may come back here. *)
        List.iter (fun w -> w.done_ <- true) late;
        List.iter
          (fun w ->
            stop_queue_clock w;
            w.queue_left <- 0.;
            let give = w.give in
            w.give <- ignore;
            give
              (Error
                 {
                   sent = false;
                   reused = false;
                   reason = `Timeout { phase = `Queue; limit = `Queue_timeout };
                 }))
          late;
        compact_waiters h;
        dispatch t h))

  (* One that goes off before [due] stays: it sets the next one. *)
  and set_queue_timer t h ~now due =
    match h.queue_timer with
    | Some (at, _) when at <= due && Float.is_finite due -> ()
    | timer ->
        h.queue_timer <- None;
        Option.iter (fun (_, cancel) -> cancel ()) timer;
        if Float.is_finite due then
          h.queue_timer <-
            Some
              ( due,
                R.timer t.scope (due -. now) (fun () ->
                    h.queue_timer <- None;
                    queue_clocks t h) )

  and place ?(may_open = true) t h =
    match first_waiter h with
    | None -> ()
    | Some _ -> (
        let available =
          List.filter
            (fun conn ->
              conn.connected && conn.hold = `No
              && Connection.capacity conn.c > conn.reserved)
            h.conns
        in
        (* A request that may not be sent twice goes on an HTTP/1.1
           connection used a moment ago, or a new one: the server may close
           one idle for longer just as the request goes. *)
        let fresh_enough w conn =
          Connection.protocol conn.c <> Some `Http1
          || ((not w.unused_only) || conn.served = 0)
             && (w.idempotent || conn.served = 0
                || R.now () -. conn.last_used <= t.config.non_idempotent_reuse)
        in
        (* The connection used last: the others, if not needed, close once
           idle for long enough. *)
        let best w =
          List.fold_left
            (fun best conn ->
              if fresh_enough w conn then
                match best with
                | Some b when b.last_used >= conn.last_used -> best
                | _ -> Some conn
              else best)
            None available
        in
        (* The first waiter, in order, that a connection can take: one
           waiting for a new connection does not hold back those behind it
           that an open connection can take. *)
        let taken =
          if available = [] then None
          else
            Seq.find_map
              (fun w ->
                if w.done_ then None
                else Option.map (fun conn -> (w, conn)) (best w))
              (Queue.to_seq h.waiters)
        in
        match taken with
        | Some (w, conn) ->
            w.done_ <- true;
            conn.reserved <- conn.reserved + 1;
            conn.last_used <- R.now ();
            conn.is_idle <- false;
            conn.idle_ping ();
            conn.idle_ping <- ignore;
            let give = w.give in
            w.give <- ignore;
            give (Ok conn);
            place ~may_open t h
        | None -> (
            (* A connection on hold counts as one opening: its PING's answer
               comes before a new connection would be ready. *)
            let opening =
              List.length
                (List.filter
                   (fun conn -> (not conn.ready_once) || conn.hold <> `No)
                   h.conns)
            in
            let wanted =
              match h.protocol with
              | `Http1 -> opening < live_waiters h
              | `Http2 | `Unknown -> opening = 0
            in
            if wanted && may_open then
              if List.length h.conns < t.config.max_connections then
                if t.alive () then (
                  open_connection t h;
                  place t h)
                else end_client t
              else
                (* At the cap, an idle connection too old for this request
                   makes room. Not one without room itself, such as an
                   HTTP/2 connection whose server allows no stream: the
                   next would be the same. *)
                match
                  List.find_opt
                    (fun conn ->
                      conn.ready_once && conn.connected && unused conn
                      && Connection.capacity conn.c > conn.reserved)
                    h.conns
                with
                | Some old ->
                    shutdown old;
                    leave t h old
                | None -> ()))

  (* Out of the pool: no request is given to it any more. Its requests in
     progress go on. *)
  and leave t h conn =
    if not conn.gone then (
      conn.gone <- true;
      cancel_idle_timer conn;
      h.conns <- List.filter (fun c -> c != conn) h.conns;
      dispatch t h;
      prune_hosts t;
      if connections t = 0 then cancel_idle_deadlines t)

  (* A connection that failed before it was ready fails the first request
     waiting, or all of them when it was the host's only connection and
     they were all waiting for it (HTTP/2, or a protocol not known yet). *)
  and connect_failed ?timeout t h conn msg =
    if (not conn.ready_once) && not conn.shut then (
      conn.ready_once <- true;
      conn.failure_counted <- true;
      count t (fun s -> { s with connect_failures = s.connect_failures + 1 });
      if t.config.fail_fast > 0. then
        h.down <- Some (R.now () +. t.config.fail_fast, msg);
      let last, reason =
        match timeout with
        | None -> (`Connect_failed msg, `Connect msg)
        | Some timeout ->
            ( `Connect_timeout timeout,
              `Timeout { phase = `Connect; limit = `Connect_timeout } )
      in
      conn.at_end last;
      let fail_one w =
        w.done_ <- true;
        let give = w.give in
        w.give <- ignore;
        give (Error { sent = false; reused = false; reason })
      in
      let all =
        h.protocol <> `Http1 && List.for_all (fun c -> c == conn) h.conns
      in
      if all then (
        let ws = List.of_seq (Queue.to_seq h.waiters) in
        Queue.clear h.waiters;
        List.iter (fun w -> if not w.done_ then fail_one w) ws)
      else
        match first_waiter h with
        | Some w ->
            ignore (Queue.pop h.waiters);
            fail_one w
        | None -> ());
    leave t h conn

  (* The connection's task was stopped, as the driver's scope has ended: with
     Eio, the client's switch. A request made from elsewhere may still wait
     for it, and nothing else would answer. *)
  and abandon t h conn =
    end_client t;
    if not (unused conn) then
      Connection.read_failed conn.c "the client has ended";
    (* The last write, of TLS's close_notify, lasts for a second at most, and
       the writing loop then closes the socket. *)
    if not (conn.writing_last && conn.shut) then close_socket conn;
    leave t h conn

  (* The driver's scope has ended: no request can go on. *)
  and end_client t =
    t.closing <- true;
    t.ended <- true;
    (* The hosts first: what a [give] runs may change the table. *)
    let hosts = Hashtbl.fold (fun _ h l -> h :: l) t.hosts [] in
    List.iter
      (fun h ->
        let ws = List.of_seq (Queue.to_seq h.waiters) in
        Queue.clear h.waiters;
        List.iter
          (fun w ->
            if not w.done_ then (
              w.done_ <- true;
              let give = w.give in
              w.give <- ignore;
              give
                (Error { sent = false; reused = false; reason = `Client_closed })))
          ws)
      hosts

  (* After a request's timeout or cancel on an HTTP/2 connection: a PING
     tells a slow request from a connection whose server is gone, which takes
     every request until TCP gives up. [since] is when the server should have
     answered from: any byte after it shows that the server is there. Once it
     has been silent for [max_silence], the connection takes no request until
     the answer; before that, it goes on, as a cancel is routine and would
     cost the next requests a round trip. This comes before the end of the
     request, which frees a place on the connection: a request waiting for a
     place would get it, and be lost with it. *)
  and check_alive t h conn ~since =
    if
      Connection.protocol conn.c = Some `Http2
      && (not conn.gone) && (not conn.shut) && (not t.closing)
      && conn.last_read <= since
    then (
      (* The timers may go off a little early. *)
      let silent = R.now () -. since >= max_silence -. 0.01 in
      if conn.suspect = None then
        if may_ping conn then ping ~why:`Check t h conn
        else if silent then (
          (* No PING left to tell. *)
          leave t h conn;
          if unused conn then shutdown conn);
      if conn.suspect <> None && conn.hold = `No then
        let hold () =
          release_hold conn;
          conn.hold <- `Silence
        in
        let at = since +. max_silence in
        if silent then hold ()
        else if at < conn.hold_at then (
          conn.hold_timer ();
          conn.hold_at <- at;
          conn.hold_timer <- R.timer t.scope (at -. R.now ()) hold))

  (* Bytes came from the server. *)
  and heard t h conn =
    if conn.hold = `Silence then (
      release_hold conn;
      dispatch t h)
    else if conn.hold = `No then release_hold conn

  (* gRPC's servers close a connection that sends a fourth PING without a
     HEADERS or DATA frame from them in between. *)
  and may_ping conn =
    conn.pings < max_pings || Connection.messages conn.c <> conn.pings_after

  (* Sends a PING. Without an acknowledgement in time, the connection fails,
     and its requests with it. *)
  and ping ~why t h conn =
    if
      conn.suspect = None
      && (why = `Busy || ((not conn.gone) && not t.closing))
      && not conn.shut
    then
      let going_away = Connection.is_going_away conn.c in
      let sent_at = R.now () in
      let answered acked =
        match conn.suspect with
        | Some cancel ->
            conn.suspect <- None;
            cancel ();
            release_hold conn;
            if acked then (
              event t conn (`Ping_acked (R.now () -. sent_at));
              dispatch t h)
        | None -> ()
      in
      if Connection.ping conn.c answered then (
        let cancel =
          if Float.is_finite t.config.ping_timeout then
            R.timer t.scope t.config.ping_timeout (fun () ->
                (* A GOAWAY that came since is an answer too: the
                   connection finishes its requests. *)
                if conn.suspect <> None then (
                  conn.suspect <- None;
                  release_hold conn;
                  if going_away || not (Connection.is_going_away conn.c) then (
                    count t (fun s ->
                        { s with unanswered_pings = s.unanswered_pings + 1 });
                    Connection.fail conn.c
                      (Printf.sprintf "no answer to a PING within %g s"
                         t.config.ping_timeout);
                    shutdown conn;
                    (* Its writes may wait for a peer that is gone. *)
                    close_socket conn)))
          else ignore
        in
        conn.suspect <- Some cancel;
        (* Nothing has come for long, or no request waits for the server:
           those that come wait for the answer. *)
        if why <> `Check then conn.hold <- `Ping;
        let messages = Connection.messages conn.c in
        if messages <> conn.pings_after then (
          conn.pings_after <- messages;
          conn.pings <- 0);
        conn.pings <- conn.pings + 1;
        event t conn (`Ping_sent why))

  and idle t h conn =
    cancel_busy_timer conn;
    if t.closing then shutdown conn
    else if not conn.is_idle then (
      conn.is_idle <- true;
      conn.last_used <- R.now ();
      let http2 = Connection.protocol conn.c = Some `Http2 in
      (* Read each time: a response may have lowered it since the timer was
         set ([keep_alive]). *)
      let timeout () =
        if http2 then t.config.http2_idle_timeout else conn.idle_timeout
      in
      let rec arm d =
        conn.idle_due <- R.now () +. d;
        conn.idle_timer <-
          Some
            (deadline t d (fun () ->
                 conn.idle_timer <- None;
                 if (not conn.gone) && (not conn.shut) && unused conn then
                   let left = conn.last_used +. timeout () -. R.now () in
                   if left <= 0. then shutdown conn else arm left))
      in
      let d = timeout () in
      (* A timer already set stays, and is set again for what is left when it
         goes off, unless it would go off too late. *)
      (match conn.idle_timer with
      | Some cancel when conn.idle_due > R.now () +. d ->
          conn.idle_timer <- None;
          cancel ()
      | _ -> ());
      if conn.idle_timer = None && Float.is_finite d then arm d;
      if http2 then idle_ping_later t h conn t.config.http2_idle_ping)

  (* Whether the configuration asks by itself for more idle PINGs than
     [max_pings]. *)
  and many_idle_pings t =
    let c = t.config in
    c.http2_idle_ping +. (float max_pings *. c.http2_idle_ping_interval)
    < c.http2_idle_timeout

  (* An idle HTTP/2 connection is checked with a PING, after
     [http2_idle_ping] seconds, then every [http2_idle_ping_interval]
     seconds: a connection that a NAT or a load balancer dropped without a
     word fails then, rather than with the request that comes next. The
     PING also keeps such a middlebox from dropping it. Those that follow a
     cancel count in [max_pings]: this stops there too, unless the
     configuration asks for more of them by itself. *)
  and idle_ping_later t h conn d =
    if Float.is_finite d then
      conn.idle_ping <-
        R.timer t.scope d (fun () ->
            conn.idle_ping <- ignore;
            if conn.is_idle && unused conn then (
              if conn.suspect = None && (may_ping conn || many_idle_pings t)
              then (
                ping ~why:`Idle t h conn;
                if conn.suspect <> None then
                  count t (fun s -> { s with idle_pings = s.idle_pings + 1 }));
              idle_ping_later t h conn t.config.http2_idle_ping_interval))

  (* An HTTP/2 connection with requests in progress, such as long streams,
     gets a PING once nothing has come from the server for
     [http2_busy_ping] seconds, as gRPC's keepalive does: a connection whose
     server is gone then fails with its requests, rather than wait for TCP
     to give up. A timer checks when the last bytes came, rather than one
     set again at each read. The connection takes no new request until the
     answer, as after a timeout. The time when no request waits for the
     server does not count: a server whose windows are full, or that has
     sent everything, is silent because the caller reads slowly. *)
  and busy_ping_later t h conn d =
    conn.busy_ping <-
      Some
        (R.timer t.scope d (fun () ->
             conn.busy_ping <- None;
             let interval = Float.max min_busy_ping t.config.http2_busy_ping in
             (* A time, not a duration since the last byte: the
                difference may round to a timer that comes at once. *)
             let due = conn.last_heard +. interval in
             let now = R.now () in
             if conn.socket_closed || Connection.active conn.c = 0 then ()
             else if not (Connection.awaiting conn.c) then (
               conn.last_heard <- now;
               busy_ping_later t h conn interval)
             else if now < due then busy_ping_later t h conn (due -. now)
             else (
               if conn.suspect = None then (
                 ping ~why:`Busy t h conn;
                 if conn.suspect <> None then
                   count t (fun s -> { s with busy_pings = s.busy_pings + 1 }));
               (* Counted from the PING: no byte comes while it waits. *)
               busy_ping_later t h conn interval)))

  and busy t h conn =
    if
      Float.is_finite t.config.http2_busy_ping
      && conn.busy_ping = None
      && Connection.protocol conn.c = Some `Http2
    then (
      conn.last_heard <- Float.max conn.last_heard (R.now ());
      busy_ping_later t h conn
        (Float.max min_busy_ping t.config.http2_busy_ping))

  (* Past its lifetime, a connection leaves the pool, as after a GOAWAY,
     so that busy connections follow the server's changes too (its
     address, its machines). *)
  and retire_later t h conn =
    if Float.is_finite t.config.max_lifetime then
      (* Spread over 90% to 110% of [max_lifetime], by the golden ratio's
         sequence: evenly, and the same from one run to the next. *)
      let spread = Float.rem (float t.stats.opened *. 0.6180339887) 1. in
      let d = t.config.max_lifetime *. (0.9 +. (0.2 *. spread)) in
      conn.lifetime_timer <-
        R.timer t.scope d (fun () ->
            if not conn.gone then (
              count t (fun s -> { s with retired = s.retired + 1 });
              leave t h conn;
              if unused conn then shutdown conn))

  and changed t h conn =
    let c = conn.c in
    (* Not one that the client closed itself. *)
    if
      conn.ready_once && (not conn.failure_counted) && (not conn.shut)
      && Connection.failure c <> None
    then (
      conn.failure_counted <- true;
      if Connection.handshake_refused c then (
        (* TLS 1.3: a failure to connect, seen once a request went. *)
        count t (fun s -> { s with connect_failures = s.connect_failures + 1 });
        if t.config.fail_fast > 0. then
          h.down <-
            Some
              ( R.now () +. t.config.fail_fast,
                Option.value (Connection.failure c) ~default:"" ))
      else count t (fun s -> { s with failures = s.failures + 1 }));
    (if conn.gone then (
       if
         (* Going away: closed once its requests are done. *)
         unused conn
       then shutdown conn)
     else
       match Connection.failure c with
       | Some msg when not conn.ready_once -> connect_failed t h conn msg
       | None when (not conn.ready_once) && Connection.write_failure c <> None
         ->
           connect_failed t h conn (Option.get (Connection.write_failure c));
           shutdown conn
       | None
         when (not conn.ready_once) && (not conn.shut) && Connection.is_closed c
         ->
           (* The server closed it during the TLS handshake (ocaml-tls's):
              a failure to connect, not a connection to open again at
              once. *)
           connect_failed t h conn
             "the server closed the connection before it could carry a request";
           shutdown conn
       | _ ->
           if
             conn.shut || Connection.failure c <> None || Connection.is_closed c
           then leave t h conn
           else if Connection.is_going_away c then (
             count t (fun s -> { s with goaways = s.goaways + 1 });
             if (not conn.ready_once) && not conn.shut then (
               connect_failed t h conn
                 "the server sent GOAWAY before the connection could carry a \
                  request";
               shutdown conn)
             else (
               leave t h conn;
               if unused conn then shutdown conn))
           else if conn.ready_once && Connection.takes_no_more c then (
             (* Its writing is over, but not its reading, which nothing else
                may end: a server that answers before a request's body has
                come may keep the connection open. It would keep its place
                in the pool. *)
             leave t h conn;
             if unused conn then shutdown conn)
           else if conn.connected && Connection.is_ready c then (
             if not conn.ready_once then (
               conn.ready_once <- true;
               conn.connect_timer ();
               conn.connect_timer <- ignore;
               h.down <- None;
               conn.last_used <- R.now ();
               retire_later t h conn;
               match Connection.protocol c with
               | Some p ->
                   h.protocol <- (p :> [ `Unknown | `Http1 | `Http2 ]);
                   event t conn (`Connected p)
               | None -> ());
             (* Freed a moment ago, as [idle] would record it: a waiting
                request that may not be sent twice may take it. *)
             if unused conn && not conn.is_idle then conn.last_used <- R.now ();
             (* Given to a request first: after [close], an idle connection
                closes, and the request would open another, and so on. *)
             dispatch t h;
             if unused conn then idle t h conn));
    maybe_close_socket conn

  (* ocaml-tls's configuration for a connection to [host]: its name, or its
     address, checked against its certificate. Without either, ocaml-tls
     would check no name and take any certificate the authenticator
     trusts: a host that is neither an address nor a name it takes (one
     with an underscore, for instance) is refused. *)
  and ocaml_tls_config authenticator ~host ?certificates ?cached_ticket
      ?ticket_cache ~alpn () =
    let peer =
      match Ipaddr.of_string host with
      | Ok ip -> Ok (None, Some ip)
      | Error _ -> (
          match Result.bind (Domain_name.of_string host) Domain_name.host with
          | Ok d -> Ok (Some d, None)
          | Error _ ->
              Error
                (`Name
                   ("cannot check a certificate for the name " ^ host
                  ^ ", which is not a host name")))
    in
    Result.bind peer (fun (peer_name, ip) ->
        Result.map_error
          (fun (`Msg m) -> `Certificate m)
          (Tls.Config.client
             ~authenticator:(strict_authenticator authenticator)
             ~ciphers ?peer_name ?ip ?certificates ?cached_ticket ?ticket_cache
             ~alpn_protocols:alpn ()))

  and open_connection t h =
    let http2 = allows t `Http2 && not h.http1_only in
    let http1 = allows t `Http1 || h.http1_only in
    let alpn =
      (if http2 then [ "h2" ] else []) @ if http1 then [ "http/1.1" ] else []
    in
    let tls =
      if not h.https then None
      else
        match Option.map Lazy.force t.authenticator with
        | None -> None
        | Some (Error m) -> Some (Error ("TLS: " ^ m))
        | Some (Ok authenticator) -> (
            let certificates =
              Option.map
                (fun { chain; key } -> `Single (chain, key))
                t.certificate
            in
            match
              ocaml_tls_config authenticator ~host:h.name ?certificates
                ?cached_ticket:(take_ticket h) ~ticket_cache:(ticket_cache h)
                ~alpn ()
            with
            | Ok c -> Some (Ok c)
            | Error (`Name m) -> Some (Error ("TLS: " ^ m))
            | Error (`Certificate m) ->
                Some
                  (Error
                     (if certificates = None then "TLS: " ^ m
                      else "TLS: the client certificate: " ^ m)))
    in
    let runner_tls =
      h.https && match t.tls with Runner_tls -> true | _ -> false
    in
    let sensitive n = List.exists (contains n) t.sensitive in
    (* An https connection whose TLS cannot be configured fails before it
       connects: it never goes in clear. *)
    let create =
      Connection.create ~sensitive ~stream_window:t.config.http2_stream_window
        ~tls_tracing:t.config.tls_tracing
    in
    let c, tls_error =
      match tls with
      | _ when runner_tls ->
          (create ~https:true ~protocol:`Chosen_later (), None)
      | Some (Ok tls) -> (create ~http1 ~tls (), None)
      | Some (Error m) -> (create ~https:true (), Some m)
      | None -> (create ~protocol:(if http1 then `Http1 else `Http2) (), None)
    in
    let conn =
      {
        c;
        id = t.stats.opened + 1;
        to_host = h.name;
        to_port = h.port;
        opened_at = R.now ();
        at_end = ignore;
        failure_at_shutdown = None;
        socket = None;
        socket_closed = false;
        writing = false;
        writing_last = false;
        connected = false;
        ready_once = false;
        reserved = 0;
        served = 0;
        is_idle = false;
        idle_timer = None;
        idle_due = infinity;
        idle_ping = ignore;
        busy_ping = None;
        last_heard = R.now ();
        shut = false;
        gone = false;
        suspect = None;
        hold = `No;
        hold_at = infinity;
        hold_timer = ignore;
        last_read = neg_infinity;
        pings = 0;
        pings_after = 0;
        idle_timeout = t.config.idle_timeout;
        last_used = R.now ();
        lifetime_timer = ignore;
        connect_timer = ignore;
        stop_connect = ignore;
        failure_counted = false;
        yield_on_handover = false;
        close_soon = ignore;
        close_soon_timer = ignore;
      }
    in
    conn.close_soon <-
      (fun () ->
        conn.close_soon <- ignore;
        conn.close_soon_timer <-
          R.timer t.scope 1. (fun () -> close_socket conn));
    h.conns <- conn :: h.conns;
    count t (fun s -> { s with opened = s.opened + 1 });
    Hashtbl.replace t.all conn.id conn;
    conn.at_end <- last_event t conn;
    Connection.set_on_change c (fun () -> changed t h conn);
    Connection.set_on_goaway c (fun ~last ~code ~debug ->
        let debug =
          String.sub debug 0 (min max_goaway_debug (String.length debug))
        in
        event t conn (`Goaway { last_stream = last; code; debug }));
    let proxy =
      match h.route with
      | Direct -> None
      | Forward p | Tunnel p | Socks p -> Some p
    in
    let dial_host, dial_port =
      match proxy with Some p -> (p.host, p.port) | None -> (h.name, h.port)
    in
    (* In cleartext: the driver keeps to the local addresses of the host,
       or of the proxy, if [config.cleartext] says so, but for an https://
       proxy, to which the bytes go encrypted; through a proxy,
       {!cleartext_refused} has checked the host's name, or the SOCKS5
       exchange checks its address. *)
    let cleartext_local =
      (not h.https) && t.config.cleartext = Cleartext_local
    in
    (* An https request that would send the proxy's password in cleartext:
       the proxy must be local too. *)
    let password_local =
      h.https
      && t.config.cleartext = Cleartext_local
      &&
      match proxy with
      | Some p -> exposes_password t.config p
      | None -> false
    in
    let local_only =
      password_local
      || cleartext_local
         && match proxy with Some { kind = Https; _ } -> false | _ -> true
    in
    (* TLS to an https:// proxy: ocaml-tls's, with ALPN http/1.1 only, as
       CONNECT over HTTP/2 is not supported, no client certificate, which
       is the host's, and no ticket; or the runner's. *)
    let proxy_tls =
      match proxy with
      | Some ({ kind = Https; _ } as p) -> (
          match (Option.map Lazy.force t.authenticator, t.tls) with
          | Some (Error m), _ -> Some (`Error ("TLS: " ^ m))
          | Some (Ok authenticator), _ ->
              Some
                (match
                   ocaml_tls_config authenticator ~host:p.host
                     ~alpn:[ "http/1.1" ] ()
                 with
                | Ok c -> `Ocaml_tls c
                | Error (`Name m | `Certificate m) -> `Error ("TLS: " ^ m))
          | None, Runner_tls -> Some `Runner
          | None, _ ->
              Some
                (`Error
                   "an https:// proxy needs TLS, and the client has none \
                    (No_tls)"))
      | _ -> None
    in
    (* Until the tunnel is open, a failure is the proxy's. *)
    let at_proxy = ref (proxy <> None) in
    let failure msg =
      match proxy with
      | Some p when !at_proxy ->
          Printf.sprintf "proxy %s: %s"
            (Proxy.authority ~host:p.host ~port:p.port)
            msg
      | _ -> msg
    in
    let connect_phase () =
      if proxy <> None && !at_proxy then `Proxy
      else if conn.socket = None then `Tcp
      else if conn.connected && Connection.is_tls_done c then `Http2
      else `Tls
    in
    (* At the timeout, the attempt to connect stops too: its sockets would
       stay until the system gives up. *)
    let cancel_connect_timer () =
      conn.connect_timer ();
      conn.connect_timer <- ignore
    in
    if Float.is_finite t.config.connect_timeout then
      conn.connect_timer <-
        R.timer t.scope t.config.connect_timeout (fun () ->
            if not conn.ready_once then (
              let timeout =
                { after = t.config.connect_timeout; phase = connect_phase () }
              in
              (* The message is for the requests that [fail_fast] fails
                 later: their own time did not run out. *)
              connect_failed ~timeout t h conn
                (failure
                   (Printf.sprintf "no connection within %g s%s" timeout.after
                      (match timeout.phase with
                      | `Tcp | `Proxy -> ""
                      | `Tls -> ", during the TLS handshake"
                      | `Http2 -> ", waiting for the server's HTTP/2 settings")));
              shutdown conn));
    (* The connect timeout, or [close], ended the connection meanwhile: its
       socket, if any, is closed. *)
    let stopped () = conn.shut || conn.gone in
    (* The runner's TLS on the socket, to the host or to the proxy. *)
    let start_tls socket ~host ~port ~alpn =
      let* secured, chosen = R.start_tls t.scope socket ~host ~port ~alpn in
      if conn.socket_closed then R.close secured
      else conn.socket <- Some secured;
      return (secured, chosen)
    in
    let over = ref false in
    R.spawn t.scope (fun () ->
        R.protect ~finally:(fun () -> if not !over then abandon t h conn)
        @@ fun () ->
        let* () =
          R.catch
            (fun () ->
              let* () =
                match (tls_error, proxy_tls) with
                | Some m, _ ->
                    at_proxy := false;
                    R.fail (Failure m)
                | None, Some (`Error m) -> R.fail (Failure m)
                | None, _ -> return ()
              in
              (* SOCKS5: the exchange, ready before the proxy's connection;
               for socks5://, with the host's address. *)
              let* socks_exchange =
                match proxy with
                | Some ({ kind = Socks5 | Socks5h; _ } as p) -> (
                    (* The address that the proxy is given must be local, in
                     cleartext, as a direct connection's. *)
                    let local a =
                      if cleartext_local && not (Happy_eyeballs.is_local a) then (
                        at_proxy := false;
                        R.fail
                          (Failure (Happy_eyeballs.refused_message h.name [ a ])))
                      else return (Some a)
                    in
                    let* address =
                      match (p.kind, Ipaddr.of_string h.name) with
                      | Socks5, Ok a -> local a
                      | Socks5, Error _ -> (
                          at_proxy := false;
                          let* addresses = R.resolve t.scope h.name in
                          at_proxy := true;
                          match addresses with
                          | [] ->
                              at_proxy := false;
                              R.fail (Failure (h.name ^ ": no address"))
                          | a :: _ -> local a)
                      | Socks5h, _ | (Http | Https), _ -> return None
                    in
                    match
                      Proxy.socks_start p ?address ~host:h.name ~port:h.port ()
                    with
                    | Ok x -> return (Some x)
                    | Error m -> R.fail (Failure m))
                | _ -> return None
              in
              let* () =
                if stopped () then R.fail (Failure "cancelled") else return ()
              in
              let* socket =
                R.connect t.scope ~host:dial_host ~port:dial_port ~local_only
                  ~on_cancel:(fun stop ->
                    if stopped () then stop () else conn.stop_connect <- stop)
              in
              conn.stop_connect <- ignore;
              conn.socket <- Some socket;
              (* What the host sent already, with the proxy's answer: an HTTP/2
               server need not wait for the client. *)
              let* early =
                if stopped () then return ""
                else
                  match (h.route, proxy_tls) with
                  | Direct, _ -> return ""
                  | Socks _, _ ->
                      socks (raw_channel socket) (Option.get socks_exchange)
                  | Tunnel p, None ->
                      tunnel (raw_channel socket) p ~host:h.name ~port:h.port
                  | Forward _, None -> return ""
                  | (Forward p | Tunnel p), Some (`Ocaml_tls config) ->
                      let* channel, state = proxy_handshake t socket config in
                      let* early =
                        match h.route with
                        | Tunnel _ when not (stopped ()) ->
                            tunnel channel p ~host:h.name ~port:h.port
                        | _ -> return ""
                      in
                      Connection.set_proxy_tls c (state ());
                      return early
                  | (Forward p | Tunnel p), Some `Runner -> (
                      let* secured, _ =
                        start_tls socket ~host:p.host ~port:p.port
                          ~alpn:[ "http/1.1" ]
                      in
                      match h.route with
                      | Tunnel _ when not (stopped ()) ->
                          tunnel (raw_channel secured) p ~host:h.name
                            ~port:h.port
                      | _ -> return "")
                  | (Forward _ | Tunnel _), Some (`Error m) ->
                      R.fail (Failure m)
              in
              let* () =
                (* With TLS, the client speaks first. *)
                if early <> "" && h.https then
                  R.fail
                    (Failure
                       "bytes after the answer that opens the tunnel, before \
                        TLS")
                else return ()
              in
              at_proxy := false;
              let* () =
                if runner_tls && not (stopped ()) then
                  let* _, chosen =
                    start_tls (Option.get conn.socket) ~host:h.name ~port:h.port
                      ~alpn
                  in
                  if chosen = Some "h2" && http2 then (
                    Connection.choose c `Http2;
                    return ())
                  else if http1 then (
                    Connection.choose c `Http1;
                    return ())
                  else R.fail (Failure (Connection.not_http2 chosen))
                else return ()
              in
              if stopped () then (
                close_socket conn;
                return ())
              else (
                conn.writing <- true;
                conn.connected <- true;
                R.spawn t.scope (fun () -> write_loop conn);
                changed t h conn;
                (* Once a request that waits was given the connection, as if
                 they had come just after: bytes that make it useless fail
                 the request, which would open another one otherwise, and so
                 on. *)
                Connection.early c early;
                let* () = read_loop t h conn in
                cancel_connect_timer ();
                return ()))
            (fun e ->
              cancel_connect_timer ();
              close_socket conn;
              let msg =
                match e with
                | Failure m
                  when password_local && Happy_eyeballs.is_refused_message m ->
                    m
                    ^ ", as the proxy's URL has a password: use an https:// \
                       proxy, or set cleartext_proxy_password"
                | Failure m when Happy_eyeballs.is_refused_message m ->
                    m ^ cleartext_hint
                | Failure m -> m
                | e -> Printexc.to_string e
              in
              connect_failed t h conn (failure msg);
              return ())
        in
        over := true;
        return ())

  (* What the client sends and reads before the connection's loops start:
     a proxy's tunnel, or SOCKS5's exchange. [read] gives [""] at the end of
     the input. *)
  and raw_channel socket =
    let buf = Bigstringaf.create 4096 in
    {
      send = R.write socket;
      receive =
        (fun () ->
          let* n = R.read socket buf ~off:0 ~len:(Bigstringaf.length buf) in
          return
            (if n <= 0 then "" else Bigstringaf.substring buf ~off:0 ~len:n));
    }

  (* TLS to an https:// proxy, by ocaml-tls: the handshake, then a channel
     over it, and the state for the connection once the channel is done
     with. The proxy sends no data before the client's request: data then
     is an error. *)
  and proxy_handshake t socket config =
    let engine f =
      if not t.config.tls_tracing then Connection.silence_tls ();
      f
    in
    let state, hello = engine Tls.Engine.client config in
    let state = ref state in
    let* () = R.write socket [ hello ] in
    let buf = Bigstringaf.create 16384 in
    (* The records that answer the proxy's, written before what follows. *)
    let handle bytes =
      match engine Tls.Engine.handle_tls !state bytes with
      | exception e -> R.fail (Failure ("TLS: " ^ Printexc.to_string e))
      | Error (f, `Response alert) ->
          let* () =
            R.catch (fun () -> R.write socket [ alert ]) (fun _ -> return ())
          in
          R.fail (Failure ("TLS: " ^ Tls.Engine.string_of_failure f))
      | Ok (st, eof, `Response resp, `Data data) ->
          state := st;
          let* () =
            match resp with Some r -> R.write socket [ r ] | None -> return ()
          in
          return (data, eof <> None)
    in
    let read () =
      let* n = R.read socket buf ~off:0 ~len:(Bigstringaf.length buf) in
      if n <= 0 then return None
      else return (Some (Bigstringaf.substring buf ~off:0 ~len:n))
    in
    let rec handshake () =
      if not (Tls.Engine.handshake_in_progress !state) then return ()
      else
        let* bytes = read () in
        match bytes with
        | None ->
            R.fail (Failure "it closed the connection during the TLS handshake")
        | Some bytes -> (
            let* data, eof = handle bytes in
            match data with
            | Some d when d <> "" ->
                R.fail (Failure "it sent data before the client's request")
            | _ when eof ->
                R.fail
                  (Failure "it closed the connection during the TLS handshake")
            | _ -> handshake ())
    in
    let* () = handshake () in
    let eof = ref false in
    let rec receive () =
      if !eof then return ""
      else
        let* bytes = read () in
        match bytes with
        | None -> return ""
        | Some bytes -> (
            let* data, e = handle bytes in
            if e then eof := true;
            match data with
            | Some d when d <> "" -> return d
            | _ -> if e then return "" else receive ())
    in
    let send strings =
      match engine Tls.Engine.send_application_data !state strings with
      | Some (st, record) ->
          state := st;
          R.write socket [ record ]
      | None -> R.fail (Failure "TLS: cannot send")
    in
    return ({ send; receive }, fun () -> !state)

  (* The CONNECT exchange, before the connection's loops start: nothing
     else reads or writes the socket meanwhile, and the TLS handshake, the
     connection's or the runner's, starts on it right after. The proxy's
     answer is not read past its head: a refusal's body is left. *)
  and tunnel channel (p : Proxy.t) ~host ~port =
    let* () = channel.send [ Proxy.connect_request p ~host ~port ] in
    let reader = Proxy.reader () in
    let rec loop () =
      let* data = channel.receive () in
      if data = "" then
        R.fail (Failure "it closed the connection before answering CONNECT")
      else
        match Proxy.feed reader data with
        | `More -> loop ()
        | `Established early -> return early
        | `Refused 407 ->
            R.fail
              (Failure
                 "it answered CONNECT with 407 (Proxy Authentication Required)")
        | `Refused status ->
            R.fail
              (Failure (Printf.sprintf "it answered CONNECT with %d" status))
        | `Malformed m -> R.fail (Failure m)
    in
    loop ()

  (* SOCKS5's exchange, as the CONNECT one. *)
  and socks channel (s, greeting) =
    let* () = channel.send [ greeting ] in
    let rec loop () =
      let* data = channel.receive () in
      if data = "" then
        R.fail
          (Failure "SOCKS5: it closed the connection before the tunnel was open")
      else
        match Proxy.socks_feed s data with
        | `More -> loop ()
        | `Send bytes ->
            let* () = channel.send [ bytes ] in
            loop ()
        | `Established early -> return early
        | `Failed m -> R.fail (Failure m)
    in
    loop ()

  and read_loop t h conn =
    let in_read = ref false in
    let rec loop () =
      match Connection.next_read conn.c with
      | `Close ->
          maybe_close_socket conn;
          return ()
      | `Yield ->
          conn.yield_on_handover <- false;
          let* () =
            R.wait (fun k ->
                Connection.on_readable conn.c k;
                ignore)
          in
          loop ()
      | `Read (buf, off, len) ->
          let socket = Option.get conn.socket in
          let was_pinned = Connection.has_pinned conn.c in
          in_read := true;
          let* n = R.read socket buf ~off ~len in
          in_read := false;
          if was_pinned && Connection.has_pinned conn.c then
            conn.yield_on_handover <- true;
          if n > 0 then (
            conn.last_heard <- R.now ();
            conn.last_read <- conn.last_heard);
          Connection.read_done conn.c n;
          if n > 0 then heard t h conn;
          let head_handed = Connection.response_head_handed conn.c in
          let slice_handed = Connection.handed_over conn.c in
          if head_handed || (slice_handed && conn.yield_on_handover) then
            let* () = R.yield () in
            loop ()
          else loop ()
    in
    R.catch loop (fun e ->
        if not !in_read then R.fail e
        else (
          (match e with
          | Handshake_refused m ->
              Connection.handshake_refused_by_runner conn.c m
          | Input_cut -> Connection.read_cut conn.c
          | Failure m -> Connection.read_failed conn.c m
          | e -> Connection.read_failed conn.c (Printexc.to_string e));
          maybe_close_socket conn;
          return ()))

  and write_loop conn =
    let in_write = ref false in
    let rec loop () =
      match Connection.next_write_iovecs conn.c with
      | `Close ->
          conn.writing <- false;
          maybe_close_socket conn;
          return ()
      | `Yield ->
          let* () =
            R.wait (fun k ->
                Connection.on_writable conn.c k;
                ignore)
          in
          loop ()
      | (`Write _ | `Write_iovecs _) as op ->
          let socket = Option.get conn.socket in
          (* What follows the shutdown of a connection is short, and the last
             of it. *)
          let len =
            match op with
            | `Write strings ->
                List.fold_left (fun n s -> n + String.length s) 0 strings
            | `Write_iovecs iovecs ->
                List.fold_left
                  (fun n { Httpun.IOVec.len; _ } -> n + len)
                  0 iovecs
          in
          let last = conn.shut && len <= 1024 in
          in_write := true;
          conn.writing_last <- last;
          let* () =
            match op with
            | `Write strings ->
                if last then R.write_last socket strings
                else R.write socket strings
            | `Write_iovecs iovecs ->
                if last then
                  let strings =
                    List.map
                      (fun { Httpun.IOVec.buffer; off; len } ->
                        Bigstringaf.substring buffer ~off ~len)
                      iovecs
                  in
                  R.write_last socket strings
                else R.write_iovecs socket iovecs
          in
          in_write := false;
          conn.writing_last <- false;
          Connection.write_done conn.c;
          loop ()
    in
    R.catch loop (fun e ->
        conn.writing_last <- false;
        if not !in_write then R.fail e
        else (
          Connection.write_failed conn.c
            (match e with Failure m -> m | e -> Printexc.to_string e);
          conn.writing <- false;
          maybe_close_socket conn;
          return ()))

  (* A host's connections, by the route too: a proxy's connections carry
     the http requests of every host, and a tunnel is to one host. *)
  let host ?(http1_only = false) t (u : Url.t) route =
    match t.last_host with
    | Some h
      when h.http1_only = http1_only
           &&
           match (route, h.route) with
           | Direct, Direct ->
               h.https = u.https && h.port = u.port
               && String.equal h.name u.host
           | Forward p, Forward q -> String.equal p.key q.key
           | _ -> false ->
        h
    | _ ->
        let key =
          match route with
          | Direct ->
              String.concat ""
                [
                  string_of_bool u.https; "/"; u.host; "/"; string_of_int u.port;
                ]
          | Forward p -> "forward/" ^ p.key
          | Tunnel p ->
              Printf.sprintf "%b/%s/%d/tunnel/%s" u.https u.host u.port p.key
          | Socks p ->
              Printf.sprintf "%b/%s/%d/socks/%s" u.https u.host u.port p.key
        in
        let key = if http1_only then "http1/" ^ key else key in
        let h =
          match Hashtbl.find_opt t.hosts key with
          | Some h -> h
          | None ->
              let name, port =
                match route with
                | Forward p -> (p.host, p.port)
                | Direct | Tunnel _ | Socks _ -> (u.host, u.port)
              in
              let h =
                {
                  https = u.https;
                  http1_only;
                  name;
                  port;
                  route;
                  conns = [];
                  waiters = Queue.create ();
                  queue_timer = None;
                  down = None;
                  tickets = [];
                  protocol =
                    (if http1_only then `Http1
                     else if u.https then
                       if not (allows t `Http2) then `Http1
                       else if not (allows t `Http1) then `Http2
                       else `Unknown
                     else if allows t `Http1 then `Http1
                     else `Http2);
                }
              in
              Hashtbl.add t.hosts key h;
              h
        in
        t.last_host <- Some h;
        h

  let close t =
    if not t.closing then (
      t.closing <- true;
      t.on_close ());
    Hashtbl.iter
      (fun _ h ->
        let waiting = live_waiters h > 0 in
        List.iter
          (fun conn ->
            if unused conn && (conn.ready_once || not waiting) then
              shutdown conn)
          h.conns)
      t.hosts;
    cancel_idle_deadlines t

  (* Requests *)

  type body =
    | Empty
    | String of string
    | Stream of {
        length : int64 option;
        next : unit -> string option io;
        release : unit -> unit;
      }

  let stream ?length ?(release = ignore) next = Stream { length; next; release }

  (* The [release] of a request's stream, to call once, whatever happens. It
     may be called from a timer or a connection's callback: nothing may
     raise there. *)
  let release_once t = function
    | Stream { release; _ } ->
        let called = ref false in
        fun () ->
          if not !called then (
            called := true;
            try release () with e -> report t e)
    | Empty | String _ -> ignore

  type request = {
    meth : meth;
    url : string;
    headers : (string * string) list;
    body : body;
  }

  let of_connection_error ~reused (e : Connection.error) =
    {
      sent = e.sent;
      reused;
      reason =
        (match e.reason with
        | `Closed_before_response -> `Closed_before_response
        (* On a reused connection, a server that closed it, idle, is the
           likely cause, and the reset hides nothing else. *)
        | `Lost _ when reused -> `Closed_before_response
        | `Lost m -> `Failed m
        | `Malformed_response m -> `Malformed_response m
        | `Failed m -> `Failed m
        | `Reset code -> `Reset code
        | `Refused -> `Refused
        | `Handshake_refused m -> `Connect m
        | `Aborted -> `Aborted);
    }

  module Body = struct
    type t = {
      conn : conn;
      r : Connection.request;
      mutable error : error option; (* the response failed *)
      mutable ended : bool;
      mutable aborted : bool;
      mutable undecoded : bool;
          (* [error] came from the connection: what the decoder holds came
             before it, and goes to the caller first *)
      mutable complete : bool; (* the end given to the caller, no error *)
      reused : bool;
      read_timeout : float;
      deadline_at : float option;
      mutable cancel_deadline : unit -> unit;
      mutable idle_timeout : float;
      mutable cancel_idle : unit -> unit;
      mutable on_body_timeout : (error -> unit) option;
      release_upload : unit -> unit;
          (* the response ended: nothing takes the rest of the request's
             body. To call once [ended] or [error] is set, since the
             caller's function may wake the task that sends that body *)
      timer : float -> (unit -> unit) -> unit -> unit;
      stalled : unit -> unit;
          (* at a read's timeout, before the body is aborted (see
             [check_alive]) *)
      mutable decoder : decoder_instance option; (* the body is decompressed *)
      max_decompressed : int;
      mutable decompressed : int; (* bytes given so far, decompressed *)
    }

    let close_decoder b =
      match b.decoder with
      | Some d ->
          b.decoder <- None;
          d.close ()
      | None -> ()

    let cancel_body_timers b =
      let f1 = b.cancel_deadline in
      b.cancel_deadline <- ignore;
      f1 ();
      let f2 = b.cancel_idle in
      b.cancel_idle <- ignore;
      f2 ()

    (* [keep_slice]: the caller did not ask for the end, and may hold the
       slice given last, of the connection's buffer or of the decoder's. It
       stays valid until the caller's next call on the body ([let_go]). *)
    let stop ~keep_slice b =
      cancel_body_timers b;
      if not b.ended then (
        b.aborted <- true;
        b.ended <- true;
        if not keep_slice then close_decoder b;
        (* Over HTTP/1.1, the connection closes with the request. *)
        if Connection.protocol b.conn.c <> Some `Http2 then b.conn.shut <- true;
        Connection.abort ~keep_slice b.r;
        maybe_close_socket b.conn;
        b.release_upload ())

    (* The caller is done with the slice it held when the body ended. *)
    let let_go b =
      Connection.release_slice b.r;
      if b.aborted || b.error <> None then close_decoder b

    (* The caller did not get the end: later reads say so, rather than give
       what looks like one. *)
    let give_up b =
      if b.error = None && not b.complete then
        b.error <- Some { sent = true; reused = b.reused; reason = `Aborted }

    let abort b =
      stop ~keep_slice:false b;
      (* The compressed body has all come, but not all its decompressed
         bytes have gone to the caller: the rest is dropped too. *)
      if b.decoder <> None && b.error = None && not b.complete then
        b.aborted <- true;
      let_go b;
      give_up b

    let failed b e =
      let_go b;
      return (Error e)

    let deadline_remaining b =
      match b.deadline_at with None -> infinity | Some at -> at -. R.now ()

    let timeout b limit =
      {
        sent = true;
        reused = b.reused;
        reason = `Timeout { phase = `Body; limit };
      }

    (* A wait for bytes ended: by [total_timeout] or by [read_timeout]. A
       timer may come a little early, by rounding. *)
    let wait_timeout_limit b =
      if (not (Float.is_finite b.read_timeout)) || deadline_remaining b <= 1e-6
      then `Total_timeout
      else `Read_timeout

    let trigger_timeout b limit =
      if (not b.ended) && b.error = None then (
        let e = timeout b limit in
        b.error <- Some e;
        stop ~keep_slice:true b;
        match b.on_body_timeout with
        | Some wake ->
            b.on_body_timeout <- None;
            wake e
        | None -> ())

    let arm_deadline_timer b =
      match b.deadline_at with
      | Some at when (not b.ended) && b.error = None ->
          let rem = Float.max 0. (at -. R.now ()) in
          b.cancel_deadline <-
            b.timer rem (fun () -> trigger_timeout b `Total_timeout)
      | _ -> ()

    let touch_idle b =
      let prev = b.cancel_idle in
      b.cancel_idle <- ignore;
      prev ();
      if (not b.ended) && b.error = None && Float.is_finite b.idle_timeout then
        b.cancel_idle <-
          b.timer b.idle_timeout (fun () -> trigger_timeout b `Idle_timeout)

    let set_idle_timeout b d =
      if Float.is_nan d || d <= 0. then
        invalid_arg
          "Httpc.Client.Body.set_idle_timeout: duration must be positive";
      b.idle_timeout <- d;
      touch_idle b

    let effective_wait b ~last_progress =
      let by_read =
        if Float.is_finite b.read_timeout then
          b.read_timeout -. (R.now () -. last_progress)
        else infinity
      in
      Float.min by_read (deadline_remaining b)

    type slice = { buf : Bigstringaf.t; off : int; len : int }

    (* The body's bytes as they came. *)
    let raw_slice b =
      match b.error with
      | Some e -> failed b e
      | None ->
          if b.ended then return (Ok None)
          else if deadline_remaining b <= 0. then (
            let e = timeout b `Total_timeout in
            abort b;
            b.error <- Some e;
            return (Error e))
          else
            R.wait (fun k ->
                let settled = ref false and cancel_timer = ref ignore in
                let settle v =
                  if not !settled then (
                    settled := true;
                    b.on_body_timeout <- None;
                    !cancel_timer ();
                    k v)
                in
                b.on_body_timeout <- Some (fun e -> settle (Error e));
                Connection.read_body_slice b.r
                  ~on_chunk:(fun buf ~off ~len ->
                    if len > 0 && b.decoder = None then touch_idle b;
                    settle (Ok (Some { buf; off; len })))
                  ~on_eof:(fun () ->
                    match b.error with
                    | Some e -> settle (Error e)
                    | None ->
                        b.ended <- true;
                        cancel_body_timers b;
                        if b.decoder = None then b.complete <- true;
                        b.release_upload ();
                        settle (Ok None));
                (* The time without a byte, while the caller waits, or until
                   the overall transfer deadline. *)
                let started = R.now () in
                let rec arm_timer d =
                  if (not !settled) && Float.is_finite d then
                    cancel_timer :=
                      b.timer d (fun () ->
                          if not !settled then
                            let remaining =
                              effective_wait b ~last_progress:started
                            in
                            if remaining > 1e-6 then arm_timer remaining
                            else (
                              settled := true;
                              b.on_body_timeout <- None;
                              let limit = wait_timeout_limit b in
                              let e = timeout b limit in
                              if limit = `Read_timeout then b.stalled ();
                              abort b;
                              b.error <- Some e;
                              k (Error e)))
                in
                arm_timer (effective_wait b ~last_progress:started);
                fun () ->
                  settled := true;
                  b.on_body_timeout <- None;
                  !cancel_timer ();
                  abort b)

    (* A body that [with_response]'s function left: what has come already,
       up to 64 KiB, is dropped, and a body that ends there, such as that
       of a 204 or of a HEAD, keeps its connection; any other is aborted.
       Nothing waits: only the callbacks run at once count. *)
    let release b =
      cancel_body_timers b;
      let_go b;
      let rec drop left =
        if b.ended || b.error <> None then (
          close_decoder b;
          give_up b)
        else
          let now = ref true and chunk = ref 0 and at_end = ref false in
          Connection.read_body_slice b.r
            ~on_chunk:(fun _ ~off:_ ~len -> if !now then chunk := len)
            ~on_eof:(fun () -> if !now then at_end := true);
          now := false;
          if !at_end && b.error = None then (
            b.ended <- true;
            close_decoder b;
            give_up b;
            b.release_upload ())
          else if !chunk > 0 && !chunk <= left then drop (left - !chunk)
          else abort b
      in
      drop 65536

    (* The body fails, after it came whole or not: over HTTP/1.1, a
       connection whose body did not come whole closes. *)
    let fail b reason =
      let e = { sent = true; reused = b.reused; reason } in
      abort b;
      b.error <- Some e;
      return (Error e)

    let rec next_slice b =
      match (b.decoder, b.error) with
      | None, _ -> raw_slice b
      | Some _, Some e when b.aborted || not b.undecoded -> failed b e
      | Some d, _ -> (
          match d.next () with
          | `Output (buf, off, len) ->
              if len > 0 then touch_idle b;
              if len > b.max_decompressed - b.decompressed then
                fail b (`Too_large b.max_decompressed)
              else (
                b.decompressed <- b.decompressed + len;
                return (Ok (Some { buf; off; len })))
          | `End ->
              close_decoder b;
              b.complete <- true;
              return (Ok None)
          | `Error m -> fail b (`Decompression m)
          | `Await -> (
              let* chunk = raw_slice b in
              match chunk with
              | Ok (Some { buf; off; len }) ->
                  d.input buf ~off ~len;
                  next_slice b
              | Ok None ->
                  d.finish ();
                  next_slice b
              | Error e -> return (Error e)))

    let iter_slices b f =
      match (b.decoder, b.error) with
      | None, Some e -> failed b e
      | Some _, Some e when b.aborted || not b.undecoded -> failed b e
      | None, None when b.ended -> return (Ok ())
      | None, None when deadline_remaining b <= 0. ->
          fail b (timeout b `Total_timeout).reason
      | None, None -> (
          let* res =
            R.wait (fun k ->
                let settled = ref false and cancel_timer = ref ignore in
                let last_progress = ref (R.now ()) in
                let settle v =
                  if not !settled then (
                    settled := true;
                    b.on_body_timeout <- None;
                    !cancel_timer ();
                    k v)
                in
                b.on_body_timeout <- Some (fun e -> settle (`Error e));
                Connection.read_body_into b.r
                  ~on_chunk:(fun s ~off ~len ->
                    if !settled then false
                    else if len = 0 then true
                    else (
                      last_progress := R.now ();
                      touch_idle b;
                      match f { buf = s; off; len } with
                      | () -> true
                      | exception exn ->
                          settled := true;
                          b.on_body_timeout <- None;
                          !cancel_timer ();
                          abort b;
                          k (`Exn exn);
                          false))
                  ~on_eof:(fun () ->
                    match b.error with
                    | Some e -> settle (`Error e)
                    | None ->
                        b.ended <- true;
                        cancel_body_timers b;
                        b.complete <- true;
                        b.release_upload ();
                        settle `Ok);
                let rec arm_timer d =
                  if (not !settled) && Float.is_finite d then
                    cancel_timer :=
                      b.timer d (fun () ->
                          if not !settled then
                            let remaining =
                              effective_wait b ~last_progress:!last_progress
                            in
                            if remaining > 1e-6 then arm_timer remaining
                            else (
                              settled := true;
                              b.on_body_timeout <- None;
                              let limit = wait_timeout_limit b in
                              let e = timeout b limit in
                              if limit = `Read_timeout then b.stalled ();
                              abort b;
                              b.error <- Some e;
                              k (`Error e)))
                in
                arm_timer (effective_wait b ~last_progress:!last_progress);
                fun () ->
                  settled := true;
                  b.on_body_timeout <- None;
                  !cancel_timer ();
                  abort b)
          in
          match res with
          | `Ok -> return (Ok ())
          | `Error e -> return (Error e)
          | `Exn exn -> R.fail exn)
      | Some _, _ ->
          let rec go () =
            let* chunk = next_slice b in
            match chunk with
            | Ok (Some slice) -> (
                match f slice with
                | () -> go ()
                | exception exn ->
                    abort b;
                    R.fail exn)
            | Ok None -> return (Ok ())
            | Error e -> return (Error e)
          in
          go ()

    let next b =
      let* chunk = next_slice b in
      return
        (match chunk with
        | Ok (Some { buf; off; len }) ->
            Ok (Some (Bigstringaf.substring buf ~off ~len))
        | (Ok None | Error _) as r -> r)

    (* The body ends if [f] raises, as with [iter_slices]. *)
    let fold b ~init f =
      let returned = ref false in
      let rec go acc =
        let* piece = next b in
        match piece with
        | Ok (Some s) ->
            let* acc = f acc s in
            go acc
        | Ok None -> return (Ok acc)
        | Error e -> return (Error e)
      in
      R.protect
        (fun () ->
          let* r = go init in
          returned := true;
          return r)
        ~finally:(fun () -> if not !returned then abort b)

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

    let bytes_result dst pos =
      if pos = 0 then ""
      else if pos = Bytes.length dst then Bytes.unsafe_to_string dst
      else Bytes.sub_string dst 0 pos

    let to_string ?(max = max_int) b =
      if max < 0 then fail b (`Too_large max)
      else
        match (b.decoder, b.error) with
        | None, Some e -> failed b e
        | Some _, Some e when b.aborted || not b.undecoded -> failed b e
        | None, None when b.ended -> return (Ok "")
        | None, None when deadline_remaining b <= 0. ->
            fail b (timeout b `Total_timeout).reason
        | None, None ->
            let initial_cap =
              match Connection.expected_length b.r with
              | Some 0L -> 0
              | Some n
                when n > 0L && n <= Int64.of_int (min max (16 * 1024 * 1024)) ->
                  Int64.to_int n
              | _ -> min max 1024
            in
            let dst =
              ref
                (if initial_cap = 0 then Bytes.empty
                 else Bytes.create initial_cap)
            in
            let pos = ref 0 in
            R.wait (fun k ->
                let settled = ref false and cancel_timer = ref ignore in
                let last_progress = ref (R.now ()) in
                let settle v =
                  if not !settled then (
                    settled := true;
                    b.on_body_timeout <- None;
                    !cancel_timer ();
                    k v)
                in
                b.on_body_timeout <- Some (fun e -> settle (Error e));
                Connection.read_body_into b.r
                  ~on_chunk:(fun s ~off ~len ->
                    if !settled then false
                    else if len > max - !pos then (
                      settled := true;
                      b.on_body_timeout <- None;
                      !cancel_timer ();
                      let e =
                        {
                          sent = true;
                          reused = b.reused;
                          reason = `Too_large max;
                        }
                      in
                      abort b;
                      b.error <- Some e;
                      k (Error e);
                      false)
                    else (
                      if len > 0 then (
                        last_progress := R.now ();
                        touch_idle b;
                        let d = grow_bytes !dst !pos len in
                        dst := d;
                        Bigstringaf.blit_to_bytes s ~src_off:off d ~dst_off:!pos
                          ~len;
                        pos := !pos + len);
                      true))
                  ~on_eof:(fun () ->
                    match b.error with
                    | Some e -> settle (Error e)
                    | None ->
                        b.ended <- true;
                        cancel_body_timers b;
                        b.complete <- true;
                        b.release_upload ();
                        settle (Ok (bytes_result !dst !pos)));
                let rec arm_timer d =
                  if (not !settled) && Float.is_finite d then
                    cancel_timer :=
                      b.timer d (fun () ->
                          if not !settled then
                            let remaining =
                              effective_wait b ~last_progress:!last_progress
                            in
                            if remaining > 1e-6 then arm_timer remaining
                            else (
                              settled := true;
                              b.on_body_timeout <- None;
                              let limit = wait_timeout_limit b in
                              let e = timeout b limit in
                              if limit = `Read_timeout then b.stalled ();
                              abort b;
                              b.error <- Some e;
                              k (Error e)))
                in
                arm_timer (effective_wait b ~last_progress:!last_progress);
                fun () ->
                  settled := true;
                  b.on_body_timeout <- None;
                  !cancel_timer ();
                  abort b)
        | Some _, _ ->
            let dst = ref (Bytes.create (min max 1024)) in
            let pos = ref 0 in
            let rec go () =
              let* chunk = next_slice b in
              match chunk with
              | Ok (Some { len; _ }) when len > max - !pos ->
                  fail b (`Too_large max)
              | Ok (Some { buf = s; off; len }) ->
                  if len > 0 then (
                    let d = grow_bytes !dst !pos len in
                    dst := d;
                    Bigstringaf.blit_to_bytes s ~src_off:off d ~dst_off:!pos
                      ~len;
                    pos := !pos + len);
                  go ()
              | Ok None -> return (Ok (bytes_result !dst !pos))
              | Error e -> return (Error e)
            in
            go ()

    let to_string_prefix ~max b =
      if max < 0 then
        invalid_arg
          "Httpc.Client.Body.to_string_prefix: max must be non-negative";
      match (b.decoder, b.error) with
      | None, Some e -> failed b e
      | Some _, Some e when b.aborted || not b.undecoded -> failed b e
      | None, None when b.ended -> return (Ok ("", false))
      | _ ->
          let dst =
            ref (if max = 0 then Bytes.empty else Bytes.create (min max 1024))
          in
          let pos = ref 0 in
          let rec go () =
            let* chunk = next_slice b in
            match chunk with
            | Ok None -> return (Ok (bytes_result !dst !pos, false))
            | Error e -> return (Error e)
            | Ok (Some { len = 0; _ }) -> go ()
            | Ok (Some { buf = s; off; len }) ->
                let rem = max - !pos in
                if rem = 0 then (
                  abort b;
                  return (Ok (bytes_result !dst max, true)))
                else if len > rem then (
                  let d = grow_bytes !dst !pos rem in
                  dst := d;
                  Bigstringaf.blit_to_bytes s ~src_off:off d ~dst_off:!pos
                    ~len:rem;
                  abort b;
                  return (Ok (bytes_result !dst max, true)))
                else
                  let d = grow_bytes !dst !pos len in
                  dst := d;
                  Bigstringaf.blit_to_bytes s ~src_off:off d ~dst_off:!pos ~len;
                  pos := !pos + len;
                  go ()
          in
          go ()

    let trailers b =
      if b.complete && b.error = None then Connection.trailers b.r else []
  end

  type 'body response_of = {
    status : int;
    headers : (string * string) list;
    body : 'body;
  }

  type response = Body.t response_of

  let strip names headers =
    List.filter
      (fun (n, _) -> not (List.mem (String.lowercase_ascii n) names))
      headers

  (* [Keep-Alive: timeout=N]: an HTTP/1.1 server that closes idle
     connections after N seconds. The connection closes a second before,
     rather than meet the server's close with a request. *)
  let keep_alive_timeout headers =
    List.find_map
      (fun (n, v) ->
        if String.lowercase_ascii n <> "keep-alive" then None
        else
          List.find_map
            (fun param ->
              match String.split_on_char '=' (String.trim param) with
              | [ k; v ] when String.lowercase_ascii (String.trim k) = "timeout"
                ->
                  int_of_string_opt (String.trim v)
              | _ -> None)
            (String.split_on_char ',' v))
      headers

  let keep_alive t conn headers =
    if Connection.protocol conn.c = Some `Http1 then
      match keep_alive_timeout headers with
      | Some n ->
          conn.idle_timeout <-
            Float.min t.config.idle_timeout (Float.max 0. (float n -. 1.))
      | None -> ()

  let continue_wait = 1.

  let expects_continue headers =
    List.exists
      (fun (n, v) ->
        String.lowercase_ascii n = "expect"
        && String.lowercase_ascii (String.trim v) = "100-continue")
      headers

  (* Whether a request without a body goes without a Content-Length: a
     user agent SHOULD NOT send one when the method's semantics do not
     anticipate content (RFC 9110 §8.6). POST, PUT, PATCH and the methods
     httpc does not know keep "Content-Length: 0", which some servers
     require of them. *)
  let no_content_expected = function
    | "GET" | "HEAD" | "DELETE" | "OPTIONS" | "TRACE" -> true
    | _ -> false

  (* A method or a header that would change the request's lines. CONNECT
     asks a proxy for a tunnel, with a target of its own (RFC 9112 §3.2.3);
     httpc opens its tunnels itself. *)
  let invalid_request (req : request) =
    if not (Syntax.is_token (meth_to_string req.meth)) then
      Some (Printf.sprintf "a method %S" (meth_to_string req.meth))
    else if meth_to_string req.meth = "CONNECT" then
      Some "CONNECT, which asks a proxy for a tunnel: httpc opens its own"
    else if
      match req.body with Stream { length = Some n; _ } -> n < 0L | _ -> false
    then Some "a negative body length"
    else
      List.find_map
        (fun (n, v) ->
          if not (Syntax.is_token n) then
            Some (Printf.sprintf "a header name %S" n)
          else if not (Syntax.is_field_value v) then
            Some (Printf.sprintf "a control character in the value of %s" n)
          else None)
        req.headers

  (* A string body larger than this is written in pieces of this size. *)
  let body_piece = 65536

  (* The codings of a response's body, in the order they were applied. *)
  let content_codings headers =
    List.concat_map
      (fun (n, v) ->
        if String.lowercase_ascii n <> "content-encoding" then []
        else
          List.filter_map
            (fun c ->
              match String.lowercase_ascii (String.trim c) with
              | "" -> None
              | c -> Some c)
            (String.split_on_char ',' v))
      headers

  (* Whether to ask for gzip: not when the caller asked for an encoding
     itself, which it then decodes; nor for HEAD, whose headers would
     describe a body that is not there, nor for a range, which would be a
     range of the compressed body. As Go's client. *)
  let asks_gzip ~decompress (req : request) =
    decompress
    && meth_to_string req.meth <> "HEAD"
    && not
         (List.exists
            (fun (n, _) ->
              match String.lowercase_ascii n with
              | "accept-encoding" | "range" -> true
              | _ -> false)
            req.headers)

  (* The limits on the headers and on the body run from the call, including
     any wait for a connection and a second attempt. Only the body's limit
     survives the headers. *)
  type request_deadlines = {
    head_at : (float * limit) option;
    body_at : float option;
    mutable start_left : float;
        (* of [start_timeout]: it only counts the waits for a connection *)
  }

  let deadlines ~start_timeout ~headers_timeout ~total_timeout =
    let check name = function
      (* A date in place of a duration would be no limit at all. *)
      | Some d when Float.is_nan d || d < 0. || (Float.is_finite d && d >= 1e9)
        ->
          invalid_arg
            ("Httpc.Client: " ^ name
           ^ " must be a duration in seconds, non-negative and < 1e9")
      | Some d when Float.is_finite d -> Some d
      | _ -> None
    in
    let start_left =
      Option.value (check "start_timeout" start_timeout) ~default:infinity
    in
    let head = check "headers_timeout" headers_timeout in
    let body = check "total_timeout" total_timeout in
    match (head, body) with
    | None, None -> { head_at = None; body_at = None; start_left }
    | _ ->
        let now = R.now () in
        let body_at = Option.map (( +. ) now) body in
        let head_at =
          match (head, body_at) with
          | None, None -> None
          | Some d, Some at when at < now +. d -> Some (at, `Total_timeout)
          | Some d, _ -> Some (now +. d, `Headers_timeout)
          | None, Some at -> Some (at, `Total_timeout)
        in
        { head_at; body_at; start_left }

  let perform t h conn ?attempt_timeout ~response_timeout ~read_timeout
      ~deadlines ~gzip ~upgrade ~release (u : Url.t) (req : request) =
    let reused = conn.served > 0 in
    let effective_head_timeout =
      match (attempt_timeout, deadlines.head_at) with
      | None, None -> None
      | Some d, None -> Some (d, `Attempt_timeout)
      | None, Some (at, limit) -> Some (Float.max 0. (at -. R.now ()), limit)
      | Some d, Some (at, limit) ->
          let left = Float.max 0. (at -. R.now ()) in
          Some (if d < left then (d, `Attempt_timeout) else (left, limit))
    in
    match effective_head_timeout with
    | Some (d, limit) when d <= 0. ->
        changed t h conn;
        return
          (Error
             {
               sent = false;
               reused;
               reason = `Timeout { phase = `Response; limit };
             })
    | _ -> (
        conn.served <- conn.served + 1;
        count t (fun s ->
            {
              s with
              requests = s.requests + 1;
              reused = (s.reused + if reused then 1 else 0);
            });
        let headers =
          strip [ "content-length"; "transfer-encoding" ] req.headers
        in
        let headers =
          if
            List.exists
              (fun (n, _) -> String.lowercase_ascii n = "host")
              headers
          then headers
          else ("Host", u.authority) :: headers
        in
        let headers =
          if gzip then headers @ [ ("Accept-Encoding", t.accept_encoding) ]
          else headers
        in
        let headers =
          match upgrade with
          | Some p ->
              strip [ "connection"; "upgrade" ] headers
              @ [ ("Connection", "Upgrade"); ("Upgrade", p) ]
          | None -> headers
        in
        (* Through a proxy, an http request goes in absolute form (RFC 9112
       §3.2.2), with the proxy's credentials. *)
        let target, headers =
          match h.route with
          | Forward p ->
              ( "http://" ^ u.authority ^ u.target,
                match p.authorization with
                | Some v ->
                    strip [ "proxy-authorization" ] headers
                    @ [ ("Proxy-Authorization", v) ]
                | None -> headers )
          | Direct | Tunnel _ | Socks _ -> (u.target, headers)
        in
        let length =
          match req.body with
          | Empty when no_content_expected (meth_to_string req.meth) -> `None
          | Empty -> `Fixed 0L
          | String s -> `Fixed (Int64.of_int (String.length s))
          | Stream { length = Some n; _ } -> `Fixed n
          | Stream { length = None; _ } -> `Chunked
        in
        let wait_continue =
          (match req.body with Empty -> false | String _ | Stream _ -> true)
          && expects_continue req.headers
        in
        let inline_body =
          if wait_continue then None
          else
            match req.body with
            | String s when String.length s <= body_piece -> Some s
            | Empty | String _ | Stream _ -> None
        in
        let body_ref = ref None in
        let settled = ref false in
        let* result =
          R.wait (fun k ->
              let cancel_timer = ref ignore in
              let cancel_progress_timer = ref ignore in
              let settle v =
                if not !settled then (
                  settled := true;
                  !cancel_timer ();
                  !cancel_progress_timer ();
                  k v)
              in
              let asked_at = R.now () in
              let r =
                Connection.request conn.c ~upgrade:(upgrade <> None)
                  ?body:inline_body ~meth:(meth_to_string req.meth) ~target
                  ~headers ~length
                  ~on_response:(fun (resp : Connection.response) ->
                    keep_alive t conn resp.headers;
                    settle (Ok resp))
                  ~on_error:(fun e ->
                    let e = of_connection_error ~reused e in
                    (match !body_ref with
                    | Some (b : Body.t) when b.error = None ->
                        b.error <- Some e;
                        b.undecoded <- true
                    | _ -> ());
                    settle (Error e);
                    release ())
              in
              busy t h conn;
              let rec b : Body.t =
                {
                  Body.conn;
                  r;
                  error = None;
                  ended = false;
                  aborted = false;
                  undecoded = false;
                  complete = false;
                  reused;
                  read_timeout;
                  deadline_at = deadlines.body_at;
                  cancel_deadline = ignore;
                  idle_timeout = infinity;
                  cancel_idle = ignore;
                  on_body_timeout = None;
                  release_upload = release;
                  timer = deadline t;
                  stalled =
                    (fun () ->
                      (* The read has waited that long. *)
                      let d = Float.min b.read_timeout b.idle_timeout in
                      check_alive t h conn ~since:(R.now () -. d));
                  decoder = None;
                  max_decompressed = t.config.max_decompressed;
                  decompressed = 0;
                }
              in
              body_ref := Some b;
              (* Before the response's head, the request fails; after it, the
             response's body, if it is still coming, ends with the error:
             the server may wait for the rest of the request. *)
              let fail_with e =
                if not !settled then (
                  settle (Error e);
                  Body.abort b)
                else if b.error = None && not b.ended then (
                  b.error <- Some e;
                  Body.stop ~keep_slice:true b)
              in
              let timed_out limit =
                let sent = Connection.sent r in
                check_alive t h conn ~since:asked_at;
                fail_with
                  {
                    sent;
                    reused;
                    reason = `Timeout { phase = `Response; limit };
                  }
              in
              (* [response_timeout]: no progress for that long before the
             response's head, where progress is a piece of the body written
             to the socket. *)
              let progress () =
                if (not !settled) && Float.is_finite response_timeout then (
                  !cancel_progress_timer ();
                  cancel_progress_timer :=
                    deadline t response_timeout (fun () ->
                        if not !settled then timed_out `Response_timeout))
              in
              progress ();
              (match effective_head_timeout with
              | Some (d, limit) when Float.is_finite d ->
                  cancel_timer :=
                    deadline t d (fun () ->
                        if not !settled then timed_out limit)
              | _ -> ());
              (* Nothing takes the rest of the body: the response has ended, the
             server reads no more of the request, or the socket's writes
             fail, while its reads go on for a response that may come. *)
              let stop_sending () =
                b.ended || Connection.body_closed r
                || (!settled && b.error <> None)
                || Connection.write_failure conn.c <> None
              in
              let send_body () =
                if inline_body <> None then ()
                else
                  match req.body with
                  | Empty -> Connection.close_body r
                  | String s when String.length s <= body_piece ->
                      Connection.write r s;
                      Connection.close_body r
                  | String s ->
                      (* In pieces, each one progress once written. *)
                      let n = String.length s in
                      let rec pump off =
                        if off >= n then (
                          Connection.close_body r;
                          return ())
                        else if stop_sending () then return ()
                        else
                          let len = min body_piece (n - off) in
                          Connection.write r (String.sub s off len);
                          let* () =
                            R.wait (fun k ->
                                Connection.flush r k;
                                ignore)
                          in
                          if stop_sending () then return ()
                          else (
                            progress ();
                            pump (off + len))
                      in
                      R.spawn t.scope (fun () -> pump 0)
                  | Stream { next; length; release = _ } ->
                      let written = ref 0L in
                      let body_error m =
                        fail_with
                          { sent = Connection.sent r; reused; reason = `Body m }
                      in
                      let rec pump () =
                        if stop_sending () then return ()
                        else
                          let* chunk =
                            (* The caller's function: a cancellation that
                               comes out of it fails the body, not this
                               task. *)
                            R.catch_all
                              (fun () ->
                                let* c = next () in
                                return (Ok c))
                              (fun e -> return (Error e))
                          in
                          if stop_sending () then return ()
                          else
                            match chunk with
                            | Error e ->
                                fail_with
                                  {
                                    sent = Connection.sent r;
                                    reused;
                                    reason =
                                      `Body
                                        (match e with
                                        | Failure m -> m
                                        | e -> Printexc.to_string e);
                                  };
                                return ()
                            | Ok None -> (
                                match length with
                                | Some n when !written < n ->
                                    body_error
                                      (Printf.sprintf
                                         "shorter than its length (%Ld of %Ld \
                                          bytes)"
                                         !written n);
                                    return ()
                                | _ ->
                                    Connection.close_body r;
                                    return ())
                            | Ok (Some "") ->
                                (* Nothing to send; yield so a producer cannot starve
                             other tasks. *)
                                let* () = R.yield () in
                                pump ()
                            | Ok (Some s)
                              when match length with
                                   | Some n ->
                                       Int64.of_int (String.length s)
                                       > Int64.sub n !written
                                   | None -> false ->
                                body_error
                                  (Printf.sprintf
                                     "longer than its length (%Ld bytes)"
                                     (Option.get length));
                                return ()
                            | Ok (Some s) ->
                                written :=
                                  Int64.add !written
                                    (Int64.of_int (String.length s));
                                Connection.write r s;
                                let* () =
                                  R.wait (fun k ->
                                      Connection.flush r k;
                                      ignore)
                                in
                                if stop_sending () then return ()
                                else (
                                  progress ();
                                  pump ())
                      in
                      R.spawn t.scope (fun () ->
                          R.protect pump ~finally:release)
              in
              (* [Expect: 100-continue]: over HTTP/1.1, the body waits for the
             server's 100, for a second at most, as curl does. When its
             response comes first, the body is not sent, and the
             connection closes after the response. *)
              if wait_continue then (
                let started = ref false and cancel_wait = ref ignore in
                let start v =
                  if not !started then (
                    started := true;
                    !cancel_wait ();
                    match v with
                    | `Continue -> send_body ()
                    | `Final -> release ())
                in
                Connection.on_continue r start;
                if not !started then
                  cancel_wait :=
                    R.timer t.scope continue_wait (fun () -> start `Continue))
              else send_body ();
              (* Cancelled: over HTTP/2, the connection is checked as after a
             timeout, which is how a runner may time a request out. *)
              fun () ->
                let before_response = not !settled in
                settled := true;
                !cancel_timer ();
                !cancel_progress_timer ();
                if before_response then check_alive t h conn ~since:asked_at;
                Body.abort b)
        in
        match (result, !body_ref) with
        | Ok { status = 101; headers }, Some body -> (
            (* The server switched: the connection is the caller's, out of the
           pool. Its [Upgrade] says to what (RFC 9110 §7.8). *)
            leave t h conn;
            conn.lifetime_timer ();
            conn.lifetime_timer <- ignore;
            let asked = Option.get upgrade in
            let names =
              List.concat_map
                (fun (n, v) ->
                  if String.lowercase_ascii n = "upgrade" then
                    List.filter_map
                      (fun s ->
                        let s = String.trim s in
                        if s = "" then None else Some s)
                      (String.split_on_char ',' v)
                  else [])
                headers
            in
            match names with
            | [ p ] when String.lowercase_ascii p = String.lowercase_ascii asked
              ->
                return (Ok { status = 101; headers; body })
            | _ ->
                Body.abort body;
                return
                  (Error
                     {
                       sent = true;
                       reused;
                       reason =
                         `Malformed_response
                           (Printf.sprintf "a 101 to %s, when %s was asked for"
                              (if names = [] then "no protocol named"
                               else String.concat ", " names)
                              asked);
                     }))
        | Ok (resp : Connection.response), Some body ->
            (* A body that the server compressed with gzip, as asked, is
           decompressed, and its headers no longer describe it: they go.
           Not a body that cannot be there (204, 304), nor one with other
           codings, which comes as it is. *)
            let headers =
              if gzip && resp.status <> 204 && resp.status <> 304 then
                match content_codings resp.headers with
                | [ coding ] -> (
                    match find_decoder t.config.decoders coding with
                    | Some make_dec ->
                        body.decoder <- Some (make_dec ());
                        strip
                          [ "content-encoding"; "content-length" ]
                          resp.headers
                    | None -> resp.headers)
                | _ -> resp.headers
              else resp.headers
            in
            Body.arm_deadline_timer body;
            return (Ok { status = resp.status; headers; body })
        | Error e, _ -> return (Error e)
        | Ok _, None -> assert false)

  (* Whether a request that failed so can go again at once: the server did
     not process it ([Refused]), or a connection that had carried requests
     closed before any byte of the response, as servers close idle
     connections, and the request may be sent twice, or was not sent. A
     streamed body cannot be sent again. *)
  let send_again ~idempotent (req : request) (e : error) =
    (match req.body with Stream _ -> false | Empty | String _ -> true)
    &&
    match e.reason with
    | `Refused -> true
    | `Closed_before_response -> e.reused && (idempotent || not e.sent)
    | _ -> false

  (* A request in cleartext that [config.cleartext] refuses, without
     looking at the addresses: those through a proxy that resolves the
     name, to a host that is not local by its name, and all of them with
     [No_cleartext]. Directly, and through a socks5:// proxy, to which the
     client gives an address, the address is checked. With [No_cleartext],
     also any https request that would send the proxy's password in
     cleartext; with [Cleartext_local], the proxy's address is checked. *)
  let cleartext_refused t (u : Url.t) route =
    if u.https then
      match (t.config.cleartext, route) with
      | No_cleartext, (Forward p | Tunnel p | Socks p)
        when exposes_password t.config p ->
          Some
            (Printf.sprintf
               "proxy %s: its password is refused in cleartext: use an \
                https:// proxy, or set cleartext_proxy_password"
               (Proxy.authority ~host:p.host ~port:p.port))
      | _ -> None
    else
      match (t.config.cleartext, route) with
      | Cleartext_anywhere, _
      | Cleartext_local, (Direct | Socks { kind = Socks5; _ }) ->
          None
      | No_cleartext, _ ->
          Some
            (u.host
           ^ ": refused in cleartext (http://): use https://, or another \
              cleartext setting than No_cleartext")
      | Cleartext_local, (Forward _ | Tunnel _ | Socks _) ->
          if Happy_eyeballs.is_local_name u.host then None
          else
            Some
              (u.host
             ^ ": not a local host: refused in cleartext (http://) through a \
                proxy" ^ cleartext_hint)

  (* The phase of a request that waits for a place: whether a connection is
     being opened for it, as in [queue_clocks]. *)
  let waiting_phase h w : phase =
    let opening =
      List.length (List.filter (fun conn -> not conn.ready_once) h.conns)
    in
    let rec among left waiters =
      left > 0
      &&
      match Seq.uncons waiters with
      | None -> false
      | Some (w', rest) ->
          w' == w || among (if w'.done_ then left else left - 1) rest
    in
    let connecting =
      match h.protocol with
      | `Http1 -> among opening (Queue.to_seq h.waiters)
      | `Http2 | `Unknown -> opening > 0
    in
    if connecting then `Connect else `Queue

  let rec send_ ~upgrade t ?start_timeout ?attempt_timeout ?headers_timeout
      ?response_timeout ?read_timeout ?total_timeout ?idempotent ?decompress
      (req : request) =
    let release = release_once t req.body in
    let deadlines =
      try deadlines ~start_timeout ~headers_timeout ~total_timeout
      with e ->
        release ();
        raise e
    in
    let send () =
      send_open ~upgrade t ?attempt_timeout ~deadlines ?response_timeout
        ?read_timeout ?idempotent ?decompress ~release req
    in
    if t.closing then (
      release ();
      return (Error { sent = false; reused = false; reason = `Client_closed }))
    else
      match req.body with
      | Empty | String _ -> send ()
      | Stream _ ->
          (* Once there is a response, its end releases the stream. *)
          let responded = ref false in
          R.protect
            (fun () ->
              let* r = send () in
              responded := Result.is_ok r;
              return r)
            ~finally:(fun () -> if not !responded then release ())

  and send_open ~upgrade t ?attempt_timeout ~deadlines ?response_timeout
      ?read_timeout ?idempotent ?decompress ~release (req : request) =
    let idempotent =
      match idempotent with
      | Some i -> i
      | None -> Navette_kit.Method.is_idempotent req.meth
    in
    let response_timeout =
      Option.value response_timeout ~default:t.config.response_timeout
    in
    let read_timeout =
      Option.value read_timeout ~default:t.config.read_timeout
    in
    let gzip =
      upgrade = None
      && asks_gzip
           ~decompress:(Option.value decompress ~default:t.config.decompress)
           req
    in
    (* What is left of the wait for a place, for both attempts. *)
    let queue_left = ref t.config.queue_timeout in
    let* r =
      attempt t ?attempt_timeout ~response_timeout ~read_timeout ~deadlines
        ~gzip ~upgrade ~release ~queue_left ~idempotent ~unused_only:false req
    in
    match r with
    | Error e when (not t.ended) && send_again ~idempotent req e -> (
        count t (fun s -> { s with sent_again = s.sent_again + 1 });
        let* r =
          attempt t ?attempt_timeout ~response_timeout ~read_timeout ~deadlines
            ~gzip ~upgrade ~release ~queue_left ~idempotent ~unused_only:true
            req
        in
        match r with
        | Error e' ->
            (* Sent if either was. *)
            return (Error { e' with sent = e.sent || e'.sent })
        | Ok _ -> return r)
    | r -> return r

  and attempt ?(check_down = true) t ?attempt_timeout ~response_timeout
      ~read_timeout ~deadlines ~gzip ~upgrade ~release ~queue_left ~idempotent
      ~unused_only (req : request) =
    if t.ended then
      return (Error { sent = false; reused = false; reason = `Client_closed })
    else
      match Url.parse req.url with
      | Error m ->
          return (Error { sent = false; reused = false; reason = `Url m })
      | Ok u when unspoken t ~https:u.https ~upgrade:(upgrade <> None) <> None
        ->
          return
            (Error
               {
                 sent = false;
                 reused = false;
                 reason =
                   `Url
                     (Option.get
                        (unspoken t ~https:u.https ~upgrade:(upgrade <> None)));
               })
      | Ok _ when invalid_request req <> None ->
          return
            (Error
               {
                 sent = false;
                 reused = false;
                 reason = `Invalid_request (Option.get (invalid_request req));
               })
      | Ok u when u.https && match t.tls with No_tls -> true | _ -> false ->
          return
            (Error
               {
                 sent = false;
                 reused = false;
                 reason =
                   `Url "https needs TLS, and the client has none (No_tls)";
               })
      | Ok u -> (
          match t.proxy ~https:u.https ~host:u.host with
          | Error m ->
              return
                (Error { sent = false; reused = false; reason = `Connect m })
          | Ok proxy -> (
              (* A request that asks to switch protocols goes through a
               tunnel, in clear too: a proxy that forwards requests would
               not pass the switch on (RFC 6455 §4.1). *)
              let route =
                match proxy with
                | None -> Direct
                | Some ({ kind = Socks5 | Socks5h; _ } as p) -> Socks p
                | Some p ->
                    if u.https || upgrade <> None || not (allows t `Http1) then
                      Tunnel p
                    else Forward p
              in
              let refused =
                match (route, t.tls) with
                | Tunnel ({ kind = Https; _ } as p), Runner_tls when u.https ->
                    Some
                      (Printf.sprintf
                         "proxy %s: an https:// proxy and an https URL need \
                          ocaml-tls (Ocaml_tls): the runner's TLS cannot run \
                          inside TLS"
                         (Proxy.authority ~host:p.host ~port:p.port))
                | _ -> cleartext_refused t u route
              in
              match refused with
              | Some m ->
                  return
                    (Error { sent = false; reused = false; reason = `Connect m })
              | None -> (
                  let h = host ~http1_only:(upgrade <> None) t u route in
                  match h.down with
                  | Some (until, msg)
                    when check_down
                         && R.now () < until
                         && not
                              (List.exists
                                 (fun c ->
                                   c.ready_once && (not c.shut) && not c.gone)
                                 h.conns) ->
                      return
                        (Error
                           {
                             sent = false;
                             reused = false;
                             reason = `Connect (msg ^ ", a moment ago");
                           })
                  | _ -> (
                      (* Until one of the request's own limits: [queue_timeout]
                       is in [queue_clocks]. *)
                      let since = R.now ()
                      and start_left = deadlines.start_left in
                      let left, limit =
                        match deadlines.head_at with
                        | Some (at, limit) when at -. since <= start_left ->
                            (at -. since, limit)
                        | _ -> (start_left, `Start_timeout)
                      in
                      let not_placed phase =
                        {
                          sent = false;
                          reused = false;
                          reason = `Timeout { phase; limit };
                        }
                      in
                      let* acquired =
                        if left < 0. then return (Error (not_placed `Queue))
                        else
                          R.wait (fun k ->
                              let cancel_timer = ref ignore in
                              let w =
                                {
                                  done_ = false;
                                  idempotent;
                                  unused_only;
                                  give = ignore;
                                  queue_left =
                                    (if left = 0. then infinity else !queue_left);
                                  due = infinity;
                                }
                              in
                              let stop_timers () =
                                !cancel_timer ();
                                stop_queue_clock w;
                                if left > 0. then queue_left := w.queue_left;
                                deadlines.start_left <-
                                  Float.max 0.
                                    (start_left -. (R.now () -. since))
                              in
                              w.give <-
                                (fun v ->
                                  stop_timers ();
                                  k v);
                              Queue.push w h.waiters;
                              dispatch ~may_open:(left > 0.) t h;
                              if not w.done_ then
                                if left = 0. then (
                                  w.done_ <- true;
                                  w.give <- ignore;
                                  stop_timers ();
                                  k (Error (not_placed `Queue));
                                  compact_waiters h;
                                  queue_clocks t h)
                                else if Float.is_finite left then
                                  cancel_timer :=
                                    R.timer t.scope left (fun () ->
                                        if not w.done_ then (
                                          let phase = waiting_phase h w in
                                          w.done_ <- true;
                                          w.give <- ignore;
                                          stop_timers ();
                                          k (Error (not_placed phase));
                                          compact_waiters h;
                                          dispatch t h));
                              fun () ->
                                w.done_ <- true;
                                w.give <- ignore;
                                stop_timers ();
                                compact_waiters h;
                                (* The next one may now be the one that a
                                 connection opens for. *)
                                queue_clocks t h)
                      in
                      match acquired with
                      | Error e -> return (Error e)
                      | Ok conn ->
                          conn.reserved <- conn.reserved - 1;
                          if Connection.can_take conn.c then
                            perform t h conn ?attempt_timeout ~response_timeout
                              ~read_timeout ~deadlines ~gzip ~upgrade ~release u
                              req
                          else (
                            (* It went away, filled up, or closed since it was
                             given. If it is still open (e.g. HTTP/2
                             MAX_CONCURRENT_STREAMS dropped), wait for room as
                             normal. If it closed: a reused connection may have
                             gone idle, so retry once on a fresh one; a fresh
                             connection that closed before anything was sent
                             fails immediately instead of looping. *)
                            changed t h conn;
                            let unusable =
                              Connection.is_closed conn.c
                              || Connection.failure conn.c <> None
                              || Connection.write_failure conn.c <> None
                              || Connection.is_going_away conn.c
                              || Connection.is_spent conn.c || conn.shut
                            in
                            if not unusable then
                              attempt ~check_down:false t ?attempt_timeout
                                ~response_timeout ~read_timeout ~deadlines ~gzip
                                ~upgrade ~release ~queue_left ~idempotent
                                ~unused_only req
                            else if conn.served > 0 && not unused_only then
                              attempt ~check_down:false t ?attempt_timeout
                                ~response_timeout ~read_timeout ~deadlines ~gzip
                                ~upgrade ~release ~queue_left ~idempotent
                                ~unused_only:true req
                            else
                              let reason =
                                if Connection.handshake_refused conn.c then
                                  `Connect
                                    (Option.value
                                       (Connection.failure conn.c)
                                       ~default:"TLS handshake failed")
                                else
                                  match Connection.failure conn.c with
                                  | Some m -> `Failed m
                                  | None -> (
                                      match Connection.write_failure conn.c with
                                      | Some m -> `Failed m
                                      | None -> `Closed_before_response)
                              in
                              return
                                (Error
                                   {
                                     sent = false;
                                     reused = conn.served > 0;
                                     reason;
                                   }))))))

  let send t ?start_timeout ?attempt_timeout ?headers_timeout ?response_timeout
      ?read_timeout ?total_timeout ?idempotent ?decompress ?(headers = [])
      ?(body = Empty) meth url =
    send_ ~upgrade:None t ?start_timeout ?attempt_timeout ?headers_timeout
      ?response_timeout ?read_timeout ?total_timeout ?idempotent ?decompress
      { meth; url; headers; body }

  let with_response t ?start_timeout ?attempt_timeout ?headers_timeout
      ?response_timeout ?read_timeout ?total_timeout ?idempotent ?decompress
      ?headers ?body meth url f =
    let* r =
      send t ?start_timeout ?attempt_timeout ?headers_timeout ?response_timeout
        ?read_timeout ?total_timeout ?idempotent ?decompress ?headers ?body meth
        url
    in
    match r with
    | Error e -> return (Error e)
    | Ok resp ->
        R.protect (fun () -> f resp) ~finally:(fun () -> Body.release resp.body)

  let request t ?start_timeout ?attempt_timeout ?headers_timeout
      ?response_timeout ?read_timeout ?total_timeout ?idempotent ?decompress
      ?headers ?body ?max meth url =
    with_response t ?start_timeout ?attempt_timeout ?headers_timeout
      ?response_timeout ?read_timeout ?total_timeout ?idempotent ?decompress
      ?headers ?body meth url (fun (resp : response) ->
        let* body = Body.to_string ?max resp.body in
        return
          (Result.map
             (fun body ->
               { status = resp.status; headers = resp.headers; body })
             body))

  module Upgraded = struct
    type t = {
      headers : (string * string) list;
      body : Body.t;
      scope : R.scope;
      mutable stash : Body.slice option;
          (* bytes that came for a read cancelled meanwhile *)
      mutable final : (Body.slice option, error) result option;
          (* the server closed the connection, or it failed *)
      mutable reading : bool; (* a read of the connection's is waiting *)
      mutable waiter : ((Body.slice option, error) result -> unit) option;
    }

    let headers u = u.headers
    let close u = Body.abort u.body

    (* No timeout, unlike a body's: a session may be quiet for long. A read
       cancelled leaves the connection's read waiting, and its bytes go to
       the next read. The connection's chunks stay valid until then. *)
    let read_slice u =
      match (u.stash, u.final) with
      | Some s, _ ->
          u.stash <- None;
          return (Ok (Some s))
      | None, Some v -> return v
      | None, None ->
          if u.waiter <> None then
            invalid_arg "Httpc.Client.Upgraded.read: already reading";
          R.wait (fun k ->
              u.waiter <- Some k;
              let give v =
                match u.waiter with
                | Some k ->
                    u.waiter <- None;
                    k v
                | None -> (
                    match v with Ok (Some s) -> u.stash <- Some s | _ -> ())
              in
              if not u.reading then (
                u.reading <- true;
                Connection.read_body_slice u.body.r
                  ~on_chunk:(fun buf ~off ~len ->
                    u.reading <- false;
                    give (Ok (Some { Body.buf; off; len })))
                  ~on_eof:(fun () ->
                    u.reading <- false;
                    let v =
                      match u.body.error with
                      | Some e -> Error e
                      | None ->
                          u.body.ended <- true;
                          Ok None
                    in
                    u.final <- Some v;
                    give v));
              fun () -> u.waiter <- None)

    let read u =
      let* r = read_slice u in
      return
        (match r with
        | Ok (Some { buf; off; len }) ->
            Ok (Some (Bigstringaf.substring buf ~off ~len))
        | (Ok None | Error _) as r -> r)

    (* Returns once the bytes are handed to the socket. *)
    let write u data =
      let b = u.body in
      let closed () =
        Error
          {
            sent = true;
            reused = b.reused;
            reason = `Failed "the connection is closed";
          }
      in
      match b.error with
      | Some e -> return (Error e)
      | None when b.ended -> return (closed ())
      | None -> (
          Connection.write b.r data;
          let* () =
            R.wait (fun k ->
                Connection.flush b.r k;
                ignore)
          in
          match (b.error, Connection.write_failure b.conn.c) with
          | Some e, _ -> return (Error e)
          | None, Some m ->
              return
                (Error { sent = true; reused = b.reused; reason = `Failed m })
          | None, None -> if b.ended then return (closed ()) else return (Ok ())
          )

    (* For a protocol that keeps time over the connection, such as a
       WebSocket's closing handshake: the client's scope, as [Io]'s. *)
    let with_timeout u d f =
      if Float.is_nan d || d < 0. || (Float.is_finite d && d >= 1e9) then
        invalid_arg
          "Httpc.Client.Upgraded.with_timeout: duration must be non-negative \
           and < 1e9"
      else if d = 0. then return `Timeout
      else if not (Float.is_finite d) then
        R.bind (f ()) (fun v -> return (`Ok v))
      else R.with_timeout u.scope d f

    let timer u d f = R.timer u.scope d f

    let spawn u f =
      R.spawn u.scope (fun () -> R.catch_all f (fun _ -> return ()))
  end

  (* ws and wss are http and https, for the request that switches. *)
  let http_url url =
    let lower = String.lowercase_ascii url in
    let starts p =
      String.length lower >= String.length p
      && String.sub lower 0 (String.length p) = p
    in
    if starts "ws://" then "http://" ^ String.sub url 5 (String.length url - 5)
    else if starts "wss://" then
      "https://" ^ String.sub url 6 (String.length url - 6)
    else url

  let upgrade t ?start_timeout ?attempt_timeout ?headers_timeout
      ?response_timeout ?read_timeout ?(headers = []) ~protocol meth url =
    if not (Syntax.is_token protocol) then
      return
        (Error
           {
             sent = false;
             reused = false;
             reason = `Invalid_request (Printf.sprintf "a protocol %S" protocol);
           })
    else
      let* r =
        send_ ~upgrade:(Some protocol) t ?start_timeout ?attempt_timeout
          ?headers_timeout ?response_timeout ?read_timeout ~decompress:false
          { meth; url = http_url url; headers; body = Empty }
      in
      match r with
      | Ok { status = 101; headers; body } ->
          return
            (Ok
               (`Upgraded
                  {
                    Upgraded.headers;
                    body;
                    scope = t.scope;
                    stash = None;
                    final = None;
                    reading = false;
                    waiter = None;
                  }))
      | Ok resp -> return (Ok (`Response resp))
      | Error e -> return (Error e)

  let error_to_string = error_to_string
  let is_retryable_unsent = is_retryable_unsent

  module Io = struct
    let report = report
    let return = R.return
    let bind = R.bind
    let map f m = R.bind m (fun x -> R.return (f x))
    let fail = R.fail
    let catch = R.catch
    let protect = R.protect
    let now = R.now

    let sleep t d =
      if (not (Float.is_finite d)) || d >= 1e9 then
        invalid_arg "Httpc.Client.Io.sleep: duration must be finite and < 1e9"
      else if not (d > 0.) then R.return ()
      else
        map
          (function `Ok () | `Timeout -> ())
          (R.with_timeout t.scope d (fun () -> R.wait (fun _ -> ignore)))

    let with_timeout t d f =
      if Float.is_nan d || d < 0. || (Float.is_finite d && d >= 1e9) then
        invalid_arg
          "Httpc.Client.Io.with_timeout: duration must be non-negative and < \
           1e9"
      else if d = 0. then R.return `Timeout
      else if not (Float.is_finite d) then map (fun v -> `Ok v) (f ())
      else R.with_timeout t.scope d f

    module Semaphore = struct
      type waiter = { mutable cancelled : bool; mutable wake : unit -> unit }

      type t = {
        mutable avail : int;
        mutable waiters : waiter Queue.t;
        mutable dead : int;
      }

      let create n =
        if n <= 0 then
          invalid_arg "Httpc.Client.Io.Semaphore.create: count must be positive";
        { avail = n; waiters = Queue.create (); dead = 0 }

      let compact s =
        let n = Queue.length s.waiters in
        if s.dead > 0 && s.dead * 2 >= n then (
          let q = Queue.create () in
          Queue.iter
            (fun (w : waiter) -> if not w.cancelled then Queue.push w q)
            s.waiters;
          s.waiters <- q;
          s.dead <- 0)

      let acquire s =
        if s.avail > 0 then (
          s.avail <- s.avail - 1;
          R.return ())
        else
          R.wait (fun k ->
              let w = { cancelled = false; wake = k } in
              Queue.push w s.waiters;
              fun () ->
                if not w.cancelled then (
                  w.cancelled <- true;
                  w.wake <- ignore;
                  s.dead <- s.dead + 1;
                  compact s))

      let rec release s =
        match Queue.take_opt s.waiters with
        | None -> s.avail <- s.avail + 1
        | Some w when w.cancelled ->
            s.dead <- max 0 (s.dead - 1);
            release s
        | Some w ->
            let k = w.wake in
            w.wake <- ignore;
            k ()

      let use s f =
        let* () = acquire s in
        R.protect f ~finally:(fun () -> release s)
    end
  end
end
