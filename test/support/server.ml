(* A server without I/O, for the tests: httpun's server connection or h2's,
   under TLS (Tls.Engine) or in clear. Over TLS, ALPN chooses: HTTP/2 if
   the server has an HTTP/2 handler and its TLS configuration offers "h2".
   Bytes go in with [input] and come out of [output]. *)

module H = Httpun

type tls = No_tls | Tls of Tls.Engine.state | Tls_closed

(* The step functions of httpun's and h2's server connections. *)
type codec = {
  next_read_operation : unit -> [ `Read | `Yield | `Close ];
  read : Bigstringaf.t -> off:int -> len:int -> int;
  read_eof : Bigstringaf.t -> off:int -> len:int -> int;
  next_write_operation : unit -> [ `Write of string list | `Yield | `Close ];
  report_write_result : int -> unit;
  shutdown : unit -> unit;
}

type t = {
  h1_handler : H.Reqd.t -> unit;
  h2_handler : (H2.Reqd.t -> unit) option;
  h2_config : H2.Config.t;
  mutable codec : codec option; (* once the protocol is known *)
  mutable protocol : [ `Http1 | `Http2 ] option;
  mutable tls : tls;
  plain : Buffer.t; (* bytes the codec has not taken *)
  out : Buffer.t; (* bytes for the client *)
  mutable out_closed : bool; (* the server closed its side *)
  mutable received : int; (* bytes received, decrypted *)
  mutable raw : (string -> unit) option;
      (* a server that sends its own bytes: what it receives goes to this
         function, and no codec answers *)
  mutable sent : int; (* bytes the client took *)
  mutable silent : bool;
      (* a server gone silent, such as behind a dead network: what it
         receives is lost, and it sends nothing *)
  mutable close_notify : bool; (* the client's TLS close_notify came *)
  mutable tunnel : t option;
      (* a proxy's tunnel, once open: what the client sends goes to this
         server, and what it sends comes back *)
}

let h1_codec handler =
  let c = H.Server_connection.create handler in
  {
    next_read_operation =
      (fun () ->
        match H.Server_connection.next_read_operation c with
        | `Read -> `Read
        | `Yield -> `Yield
        | `Close -> `Close);
    read = (fun bs ~off ~len -> H.Server_connection.read c bs ~off ~len);
    read_eof = (fun bs ~off ~len -> H.Server_connection.read_eof c bs ~off ~len);
    next_write_operation =
      (fun () ->
        match H.Server_connection.next_write_operation c with
        | `Write iovecs ->
            `Write
              (List.map
                 (fun { H.IOVec.buffer; off; len } ->
                   Bigstringaf.substring buffer ~off ~len)
                 iovecs)
        | `Yield -> `Yield
        | `Close _ -> `Close);
    report_write_result =
      (fun n -> H.Server_connection.report_write_result c (`Ok n));
    shutdown = (fun () -> H.Server_connection.shutdown c);
  }

let h2_codec config handler =
  let c = H2.Server_connection.create ~config handler in
  {
    next_read_operation =
      (fun () ->
        match H2.Server_connection.next_read_operation c with
        | `Read -> `Read
        | `Close -> `Close);
    read = (fun bs ~off ~len -> H2.Server_connection.read c bs ~off ~len);
    read_eof =
      (fun bs ~off ~len -> H2.Server_connection.read_eof c bs ~off ~len);
    next_write_operation =
      (fun () ->
        match H2.Server_connection.next_write_operation c with
        | `Write iovecs ->
            `Write
              (List.map
                 (fun { H2.IOVec.buffer; off; len } ->
                   Bigstringaf.substring buffer ~off ~len)
                 iovecs)
        | `Yield -> `Yield
        | `Close _ -> `Close);
    report_write_result =
      (fun n -> H2.Server_connection.report_write_result c (`Ok n));
    shutdown = (fun () -> H2.Server_connection.shutdown c);
  }

let start t protocol =
  if t.codec = None then (
    let protocol = if t.h2_handler = None then `Http1 else protocol in
    t.protocol <- Some protocol;
    t.codec <-
      Some
        (match (protocol, t.h2_handler) with
        | `Http2, Some h -> h2_codec t.h2_config h
        | _ -> h1_codec t.h1_handler))

(* In clear, HTTP/2 if there is [h2], unless [choose] says otherwise
   first. [max_concurrent]: the streams the HTTP/2 server takes at once.
   [window]: the window that it gives each stream, 128 MiB by default (h2's
   own). *)
let create ?tls ?h2 ?max_concurrent ?window handler =
  let t =
    {
      h1_handler = handler;
      h2_handler = h2;
      h2_config =
        (let c =
           match max_concurrent with
           | Some n ->
               {
                 H2.Config.default with
                 max_concurrent_streams = Int32.of_int n;
               }
           | None -> H2.Config.default
         in
         match window with
         | Some n -> { c with initial_window_size = Int32.of_int n }
         | None -> c);
      codec = None;
      protocol = None;
      tls =
        (match tls with None -> No_tls | Some c -> Tls (Tls.Engine.server c));
      plain = Buffer.create 100;
      out = Buffer.create 100;
      out_closed = false;
      received = 0;
      raw = None;
      sent = 0;
      silent = false;
      close_notify = false;
      tunnel = None;
    }
  in
  t

let protocol t = t.protocol
let has_h2 t = t.h2_handler <> None

(* In clear: the protocol, as the runner's TLS chose it. *)
let choose t protocol = start t protocol

let started t =
  if t.raw <> None then None
  else (
    if t.codec = None && t.tls = No_tls then start t `Http2;
    t.codec)

let rec feed t =
  match started t with
  | None -> ()
  | Some c -> (
      if Buffer.length t.plain > 0 then
        match c.next_read_operation () with
        | `Read ->
            let s = Buffer.contents t.plain in
            let bs = Bigstringaf.of_string s ~off:0 ~len:(String.length s) in
            let used = c.read bs ~off:0 ~len:(String.length s) in
            Buffer.clear t.plain;
            Buffer.add_string t.plain
              (String.sub s used (String.length s - used));
            if used > 0 then feed t
        | `Yield | `Close -> ())

(* Plain bytes from the client: to the tunnel, if open, else to [raw] or
   the codec. *)
let rec deliver t d =
  match (t.tunnel, t.raw) with
  | Some inner, _ -> input inner d
  | None, Some f -> f d
  | None, None ->
      Buffer.add_string t.plain d;
      feed t

and input t s =
  if not t.silent then
    match t.tls with
    | No_tls ->
        t.received <- t.received + String.length s;
        deliver t s
    | Tls_closed -> ()
    | Tls st -> (
        match Tls.Engine.handle_tls st s with
        | Error (_, `Response alert) ->
            Buffer.add_string t.out alert;
            t.tls <- Tls_closed;
            t.out_closed <- true
        | Ok (st, eof, `Response resp, `Data data) ->
            if eof <> None then t.close_notify <- true;
            t.tls <- Tls st;
            if not (Tls.Engine.handshake_in_progress st) then
              start t
                (match Tls.Engine.epoch st with
                | Ok { alpn_protocol = Some "h2"; _ } -> `Http2
                | _ -> `Http1);
            Option.iter (Buffer.add_string t.out) resp;
            Option.iter
              (fun d ->
                t.received <- t.received + String.length d;
                deliver t d)
              data;
            feed t)

let rec input_eof t =
  match t.tunnel with
  | Some inner -> input_eof inner
  | None -> (
      match started t with
      | None -> ()
      | Some c ->
          let s = Buffer.contents t.plain in
          let bs = Bigstringaf.of_string s ~off:0 ~len:(String.length s) in
          ignore (c.read_eof bs ~off:0 ~len:(String.length s) : int))

let encrypt t data =
  match t.tls with
  | Tls st -> (
      match Tls.Engine.send_application_data st data with
      | Some (st, record) ->
          t.tls <- Tls st;
          Buffer.add_string t.out record
      | None -> ())
  | No_tls | Tls_closed -> List.iter (Buffer.add_string t.out) data

(* Moves the codec's output to [out], or the tunnel's. *)
let rec pull t =
  if not t.out_closed then
    match t.tunnel with
    | Some inner ->
        (* Over the proxy's TLS, if any. *)
        let data = take inner max_int in
        if data <> "" then encrypt t [ data ];
        if inner.out_closed && Buffer.length inner.out = 0 then
          t.out_closed <- true
    | None -> (
        match started t with
        | None -> ()
        | Some c -> (
            match c.next_write_operation () with
            | `Write data ->
                encrypt t data;
                c.report_write_result
                  (List.fold_left (fun n s -> n + String.length s) 0 data);
                pull t
            | `Yield -> ()
            | `Close ->
                (match t.tls with
                | Tls st ->
                    let _, alert = Tls.Engine.send_close_notify st in
                    Buffer.add_string t.out alert;
                    t.tls <- Tls_closed
                | _ -> ());
                t.out_closed <- true))

(* Up to [n] bytes for the client. *)
and take t n =
  if t.silent then ""
  else (
    pull t;
    let s = Buffer.contents t.out in
    let k = min n (String.length s) in
    Buffer.clear t.out;
    Buffer.add_string t.out (String.sub s k (String.length s - k));
    t.sent <- t.sent + k;
    String.sub s 0 k)

(* Bytes of our own after the codec's, such as HTTP/2 frames that h2's
   server does not send. *)
let inject t s =
  pull t;
  encrypt t [ s ]

let has_output t =
  (not t.silent)
  &&
  (pull t;
   Buffer.length t.out > 0)

(* The server closes the connection, as a server does when it is idle. *)
let close t =
  Option.iter (fun c -> c.shutdown ()) t.codec;
  pull t;
  t.out_closed <- true

(* The same, with TLS's closing message first. *)
let close_tls t =
  (match t.tls with
  | Tls st ->
      let _, alert = Tls.Engine.send_close_notify st in
      Buffer.add_string t.out alert;
      t.tls <- Tls_closed
  | No_tls | Tls_closed -> ());
  close t

(* An HTTP/2 frame: its header, then its payload. *)
let frame ~typ ~flags ~stream payload =
  let b = Bytes.create 9 in
  let n = String.length payload in
  Bytes.set_uint8 b 0 (n lsr 16);
  Bytes.set_uint16_be b 1 (n land 0xFFFF);
  Bytes.set_uint8 b 3 typ;
  Bytes.set_uint8 b 4 flags;
  Bytes.set_int32_be b 5 (Int32.of_int stream);
  Bytes.to_string b ^ payload

let u32 n =
  let b = Bytes.create 4 in
  Bytes.set_int32_be b 0 (Int32.of_int n);
  Bytes.to_string b

let rst_stream ~stream ~code = frame ~typ:3 ~flags:0 ~stream (u32 code)
let goaway ~last ~code = frame ~typ:7 ~flags:0 ~stream:0 (u32 last ^ u32 code)

(* A server that sends what it is told ([send]): [input] gets what the
   client sends, decrypted with [tls]. [h2]: it says yes to HTTP/2 through
   the runner's TLS. *)
let raw ?tls ?(h2 = false) input =
  let t =
    create ?tls ?h2:(if h2 then Some (fun _ -> ()) else None) (fun _ -> ())
  in
  t.raw <- Some input;
  t

let send t s =
  match t.tls with
  | Tls _ -> encrypt t [ s ]
  | No_tls | Tls_closed -> Buffer.add_string t.out s

(* A proxy's tunnel, from now on, to [inner]: what the client sends next
   goes to [inner], and what [inner] sends comes back, after what [t] sent
   so far; over [t]'s TLS, if it has any (an https:// proxy). *)
let open_tunnel t inner = t.tunnel <- Some inner

(* The server at the end of the tunnels, if any. *)
let rec innermost t =
  match t.tunnel with Some inner -> innermost inner | None -> t
