module type RUNNER = Runner.S

type protocol = [ `Http1 | `Http2 ]

type config = {
  protocols : protocol list;
  max_concurrent_streams : int;
  stream_window : int;
}

let default_config =
  {
    protocols = [ `Http1; `Http2 ];
    max_concurrent_streams = 100;
    stream_window = 1024 * 1024;
  }

type error = [ `Ended of string | `Too_large ]

let error_to_string = function
  | `Ended m -> m
  | `Too_large -> "the request's body is too large"

(* The headers that give a body's length, which the server computes. *)
let is_framing name =
  match String.lowercase_ascii name with
  | "content-length" | "transfer-encoding" -> true
  | _ -> false

module type S = sig
  type 'a io
  type t

  type body =
    | Empty
    | String of string
    | Stream of { length : int64 option; next : unit -> string option io }

  module Body : sig
    type t
    type slice = { buf : Bigstringaf.t; off : int; len : int }

    val next : t -> (string option, error) result io
    val next_slice : t -> (slice option, error) result io
    val abort : t -> unit
    val to_string : ?max:int -> t -> (string, error) result io
    val trailers : t -> (string * string) list
  end

  type request = {
    meth : Navette_kit.Method.t;
    target : string;
    headers : (string * string) list;
    body : Body.t;
    protocol : protocol;
    https : bool;
  }

  type response = {
    status : int;
    headers : (string * string) list;
    body : body;
    trailers : unit -> (string * string) list io;
  }

  val response :
    ?headers:(string * string) list ->
    ?trailers:(unit -> (string * string) list io) ->
    int ->
    body ->
    response

  type handler = request -> response io

  val connections : t -> int
  val close : t -> unit
end

module Make (R : RUNNER) = struct
  type 'a io = 'a R.io

  let return = R.return
  let ( let* ) = R.bind

  type body =
    | Empty
    | String of string
    | Stream of { length : int64 option; next : unit -> string option io }

  module Body = struct
    type slice = { buf : Bigstringaf.t; off : int; len : int }

    type t = {
      r : Connection.request;
      mutable eof : bool;
      mutable reading : bool;
      mutable stash : slice option;
      mutable final : (slice option, error) result option;
      mutable waiter : ((slice option, error) result -> unit) option;
    }

    let abort b = Connection.abort b.r

    let next_slice b =
      match (b.stash, b.final) with
      | Some s, _ ->
          b.stash <- None;
          return (Ok (Some s))
      | None, Some v -> return v
      | None, None when b.eof -> return (Ok None)
      | None, None ->
          if b.waiter <> None then
            invalid_arg "Httpd.Server.Body.next_slice: already reading";
          R.wait (fun k ->
              b.waiter <- Some k;
              let give v =
                match b.waiter with
                | Some k ->
                    b.waiter <- None;
                    k v
                | None -> (
                    match v with Ok (Some s) -> b.stash <- Some s | _ -> ())
              in
              if not b.reading then (
                b.reading <- true;
                Connection.read_body b.r
                  ~on_chunk:(fun buf ~off ~len ->
                    b.reading <- false;
                    give (Ok (Some { buf; off; len })))
                  ~on_eof:(fun () ->
                    b.reading <- false;
                    b.eof <- true;
                    let v =
                      match Connection.ended b.r with
                      | None -> Ok None
                      | Some m -> Error (`Ended m)
                    in
                    b.final <- Some v;
                    give v));
              fun () -> b.waiter <- None)

    let next b =
      let* s = next_slice b in
      return
        (Result.map
           (Option.map (fun { buf; off; len } ->
                Bigstringaf.substring buf ~off ~len))
           s)

    let to_string ?max b =
      match max with
      | Some m when m < 0 -> return (Error `Too_large)
      | _ ->
          let buf = Buffer.create 1024 in
          let rec loop () =
            let* s = next_slice b in
            match s with
            | Error e -> return (Error e)
            | Ok None -> return (Ok (Buffer.contents buf))
            | Ok (Some { buf = bs; off; len }) -> (
                match max with
                | Some m when len > m - Buffer.length buf ->
                    return (Error `Too_large)
                | _ ->
                    Buffer.add_string buf (Bigstringaf.substring bs ~off ~len);
                    loop ())
          in
          loop ()

    let trailers b = Connection.trailers b.r
  end

  type request = {
    meth : Navette_kit.Method.t;
    target : string;
    headers : (string * string) list;
    body : Body.t;
    protocol : protocol;
    https : bool;
  }

  type response = {
    status : int;
    headers : (string * string) list;
    body : body;
    trailers : unit -> (string * string) list io;
  }

  let no_trailers () = return []

  let response ?(headers = []) ?(trailers = no_trailers) status body =
    { status; headers; body; trailers }

  type handler = request -> response io

  type conn_entry = {
    c : Connection.t;
    close_socket : unit -> unit;
    mutable close_timer : unit -> unit;
  }

  type t = {
    handler : handler;
    on_error : exn -> unit;
    tls : Tls.Config.server option;
    config : config;
    scope : R.scope;
    mutable conns : conn_entry list;
    mutable closed : bool;
  }

  let create ?tls ?(config = default_config) ?(on_error = ignore) scope handler
      =
    if config.protocols = [] then invalid_arg "Httpd.Server.create: no protocol";
    let max_i32 =
      if Sys.int_size > 32 then Int32.to_int Int32.max_int else max_int
    in
    if
      config.max_concurrent_streams < 0
      || config.max_concurrent_streams > max_i32
    then invalid_arg "Httpd.Server.create: invalid max_concurrent_streams";
    if config.stream_window < 65535 || config.stream_window > max_i32 then
      invalid_arg "Httpd.Server.create: stream_window must be >= 65535";
    { handler; on_error; tls; config; scope; conns = []; closed = false }

  let connections t = List.length t.conns

  let close t =
    t.closed <- true;
    List.iter
      (fun e ->
        Connection.shutdown e.c;
        e.close_timer ();
        e.close_timer <- R.timer t.scope 1. e.close_socket)
      t.conns

  let is_bodiless status = status / 100 = 1 || status = 204 || status = 304

  (* The response's headers, with the body's length, as the server
     computes it. *)
  let head_of r (resp : response) =
    let headers = List.filter (fun (n, _) -> not (is_framing n)) resp.headers in
    let bodiless = is_bodiless resp.status in
    let length n = headers @ [ ("content-length", Int64.to_string n) ] in
    match resp.body with
    | _ when bodiless -> headers
    | Empty -> length 0L
    | String s -> length (Int64.of_int (String.length s))
    | Stream { length = Some n; _ } ->
        if n < 0L then invalid_arg "Httpd.Server: negative body length";
        length n
    | Stream { length = None; _ } -> (
        match Connection.request_protocol r with
        | `Http1 -> headers @ [ ("transfer-encoding", "chunked") ]
        | `Http2 -> headers)

  let send_with_trailers r ~status ~headers body trailers_fn =
    Connection.respond r ~status ~headers;
    if body <> "" then Connection.write r body;
    let* trailers =
      if Connection.request_protocol r = `Http2 && Connection.ended r = None
      then trailers_fn ()
      else return []
    in
    Connection.close_body ~trailers r;
    return ()

  let send r ~head (resp : response) =
    let headers = head_of r resp in
    let status = resp.status in
    let suppress = head || is_bodiless status in
    let has_trailers =
      (not suppress)
      && resp.trailers != no_trailers
      && Connection.request_protocol r = `Http2
    in
    match resp.body with
    | Empty when has_trailers ->
        send_with_trailers r ~status ~headers "" resp.trailers
    | Empty -> return (Connection.respond_string r ~status ~headers "")
    | String s when has_trailers ->
        send_with_trailers r ~status ~headers
          (if suppress then "" else s)
          resp.trailers
    | String s ->
        return
          (Connection.respond_string r ~status ~headers
             (if suppress then "" else s))
    | Stream _ when suppress ->
        return (Connection.respond_string r ~status ~headers "")
    | Stream { next; length } ->
        Connection.respond r ~status ~headers;
        let written = ref 0L in
        let rec loop () =
          if Connection.ended r <> None then return ()
          else
            let* piece = next () in
            match piece with
            | None -> (
                match length with
                | Some n when !written < n ->
                    failwith
                      (Printf.sprintf
                         "Httpd.Server: response body shorter than its length \
                          (%Ld of %Ld bytes)"
                         !written n)
                | _ ->
                    let* trailers =
                      if
                        Connection.request_protocol r = `Http2
                        && Connection.ended r = None
                      then resp.trailers ()
                      else return []
                    in
                    Connection.close_body ~trailers r;
                    return ())
            | Some "" ->
                let* () = R.yield () in
                loop ()
            | Some s -> (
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
                    loop ())
        in
        loop ()

  let handle t r =
    let body =
      {
        Body.r;
        eof = false;
        reading = false;
        stash = None;
        final = None;
        waiter = None;
      }
    in
    let meth = Navette_kit.Method.of_string (Connection.meth r) in
    let request =
      {
        meth;
        target = Connection.target r;
        headers = Connection.headers r;
        body;
        protocol = Connection.request_protocol r;
        https = Connection.https r;
      }
    in
    let* result =
      R.catch
        (fun () ->
          let* resp = t.handler request in
          return (Ok resp))
        (fun e -> return (Error e))
    in
    match result with
    | Error e ->
        (try t.on_error e with _ -> ());
        (* The handler failed before its response. *)
        (try
           Connection.respond_string r ~status:500
             ~headers:[ ("content-length", "0") ]
             ""
         with _ -> Connection.abort r);
        return ()
    | Ok resp ->
        R.catch
          (fun () -> send r ~head:(meth = `HEAD) resp)
          (fun e ->
            (try t.on_error e with _ -> ());
            (* The body failed: the client cannot take it for whole. *)
            Connection.abort r;
            return ())

  let rec read_loop c socket =
    match Connection.next_read c with
    | `Close -> return ()
    | `Yield ->
        let* () =
          R.wait (fun k ->
              Connection.on_readable c k;
              fun () -> Connection.cancel_readable c)
        in
        read_loop c socket
    | `Read (buf, off, len) ->
        let* n =
          R.catch
            (fun () -> R.read socket buf ~off ~len)
            (fun e ->
              Connection.read_failed c
                (match e with Failure m -> m | e -> Printexc.to_string e);
              return (-1))
        in
        if n >= 0 then Connection.read_done c n;
        read_loop c socket

  let rec write_loop c socket ~close ~arm_close_timer =
    match Connection.next_write c with
    | `Close ->
        close ();
        return ()
    | `Yield ->
        let* () =
          R.wait (fun k ->
              Connection.on_writable c k;
              fun () -> Connection.cancel_writable c)
        in
        write_loop c socket ~close ~arm_close_timer
    | `Write strings ->
        let last =
          Connection.is_closing c
          && List.fold_left (fun n s -> n + String.length s) 0 strings <= 1024
        in
        if last then arm_close_timer ();
        let* () =
          R.catch
            (fun () ->
              let* () =
                if last then R.write_last socket strings
                else R.write socket strings
              in
              Connection.write_done c;
              return ())
            (fun e ->
              Connection.write_failed c
                (match e with Failure m -> m | e -> Printexc.to_string e);
              return ())
        in
        write_loop c socket ~close ~arm_close_timer

  let serve_connection ?external_tls t socket =
    if t.closed then (
      R.close socket;
      return ())
    else
      let c =
        Connection.create ?tls:t.tls ?external_tls ~protocols:t.config.protocols
          ~max_concurrent:t.config.max_concurrent_streams
          ~window:t.config.stream_window
          ~on_request:(fun r -> R.spawn t.scope (fun () -> handle t r))
          ()
      in
      (* The socket closes once the writing is over: a read that waits then
         ends. *)
      let closed = ref false in
      let close () =
        if not !closed then (
          closed := true;
          R.close socket)
      in
      let entry = { c; close_socket = close; close_timer = ignore } in
      let timer_armed = ref false in
      let arm_close_timer () =
        if not !timer_armed then (
          timer_armed := true;
          entry.close_timer ();
          entry.close_timer <- R.timer t.scope 1. close)
      in
      t.conns <- entry :: t.conns;
      let writer_done = ref None and writer_ended = ref false in
      R.spawn t.scope (fun () ->
          R.catch
            (fun () ->
              R.protect
                (fun () -> write_loop c socket ~close ~arm_close_timer)
                ~finally:(fun () ->
                  writer_ended := true;
                  Option.iter (fun k -> k ()) !writer_done))
            (fun e ->
              (try t.on_error e with _ -> ());
              return ()));
      R.catch
        (fun () ->
          R.protect
            (fun () ->
              let* () = read_loop c socket in
              if !writer_ended then return ()
              else
                R.wait (fun k ->
                    writer_done := Some k;
                    fun () -> writer_done := None))
            ~finally:(fun () ->
              if not !writer_ended then Connection.shutdown c;
              entry.close_timer ();
              entry.close_timer <- ignore;
              close ();
              t.conns <- List.filter (fun e' -> e' != entry) t.conns))
        (fun e ->
          (try t.on_error e with _ -> ());
          return ())

  let serve t socket = serve_connection t socket

  let serve_tls t ~protocol socket =
    if t.tls <> None then
      invalid_arg "Httpd.Server.serve_tls: server already has ocaml-tls";
    if not (List.mem protocol t.config.protocols) then
      invalid_arg "Httpd.Server.serve_tls: protocol not allowed";
    serve_connection ~external_tls:protocol t socket
end
