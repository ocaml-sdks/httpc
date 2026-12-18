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
    type t = { r : Connection.request; mutable eof : bool }
    type slice = { buf : Bigstringaf.t; off : int; len : int }

    let next_slice b =
      if b.eof then return (Ok None)
      else
        R.wait (fun k ->
            Connection.read_body b.r
              ~on_chunk:(fun buf ~off ~len -> k (Ok (Some { buf; off; len })))
              ~on_eof:(fun () ->
                b.eof <- true;
                match Connection.ended b.r with
                | None -> k (Ok None)
                | Some m -> k (Error (`Ended m)));
            ignore)

    let next b =
      let* s = next_slice b in
      return
        (Result.map
           (Option.map (fun { buf; off; len } ->
                Bigstringaf.substring buf ~off ~len))
           s)

    let to_string ?max b =
      let buf = Buffer.create 1024 in
      let rec loop () =
        let* s = next_slice b in
        match s with
        | Error e -> return (Error e)
        | Ok None -> return (Ok (Buffer.contents buf))
        | Ok (Some { buf = bs; off; len }) -> (
            match max with
            | Some m when Buffer.length buf + len > m ->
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

  type t = {
    handler : handler;
    tls : Tls.Config.server option;
    config : config;
    scope : R.scope;
    mutable conns : Connection.t list;
    mutable closed : bool;
  }

  let create ?tls ?(config = default_config) scope handler =
    if config.protocols = [] then invalid_arg "Httpd.Server.create: no protocol";
    { handler; tls; config; scope; conns = []; closed = false }

  let connections t = List.length t.conns

  let close t =
    t.closed <- true;
    List.iter Connection.shutdown t.conns

  (* The response's headers, with the body's length, as the server
     computes it. *)
  let head_of r (resp : response) =
    let headers = List.filter (fun (n, _) -> not (is_framing n)) resp.headers in
    let bodiless =
      resp.status / 100 = 1 || resp.status = 204 || resp.status = 304
    in
    let length n = headers @ [ ("content-length", Int64.to_string n) ] in
    match resp.body with
    | _ when bodiless -> headers
    | Empty -> length 0L
    | String s -> length (Int64.of_int (String.length s))
    | Stream { length = Some n; _ } -> length n
    | Stream { length = None; _ } -> (
        match Connection.request_protocol r with
        | `Http1 -> headers @ [ ("transfer-encoding", "chunked") ]
        | `Http2 -> headers)

  let send r ~head (resp : response) =
    let headers = head_of r resp in
    let status = resp.status in
    match resp.body with
    | Empty -> return (Connection.respond_string r ~status ~headers "")
    | String s ->
        return
          (Connection.respond_string r ~status ~headers
             (if head then "" else s))
    | Stream _ when head ->
        return (Connection.respond_string r ~status ~headers "")
    | Stream { next; _ } ->
        Connection.respond r ~status ~headers;
        let rec loop () =
          if Connection.ended r <> None then return ()
          else
            let* piece = next () in
            match piece with
            | None ->
                let* trailers = resp.trailers () in
                Connection.close_body ~trailers r;
                return ()
            | Some "" -> loop ()
            | Some s ->
                Connection.write r s;
                let* () =
                  R.wait (fun k ->
                      Connection.flush r k;
                      ignore)
                in
                loop ()
        in
        loop ()

  let handle t r =
    let body = { Body.r; eof = false } in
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
    | Error _ ->
        (* The handler failed before its response. *)
        Connection.respond_string r ~status:500
          ~headers:[ ("content-length", "0") ]
          "";
        return ()
    | Ok resp ->
        R.catch
          (fun () -> send r ~head:(meth = `HEAD) resp)
          (fun _ ->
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
              ignore)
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
        if Connection.handed_over c then
          let* () = R.yield () in
          read_loop c socket
        else read_loop c socket

  let rec write_loop c socket ~close =
    match Connection.next_write c with
    | `Close ->
        close ();
        return ()
    | `Yield ->
        let* () =
          R.wait (fun k ->
              Connection.on_writable c k;
              ignore)
        in
        write_loop c socket ~close
    | `Write strings ->
        let* () =
          R.catch
            (fun () ->
              let* () = R.write socket strings in
              Connection.write_done c;
              return ())
            (fun e ->
              Connection.write_failed c
                (match e with Failure m -> m | e -> Printexc.to_string e);
              return ())
        in
        write_loop c socket ~close

  let serve t socket =
    let c =
      Connection.create ?tls:t.tls ~protocols:t.config.protocols
        ~max_concurrent:t.config.max_concurrent_streams
        ~window:t.config.stream_window
        ~on_request:(fun r -> R.spawn t.scope (fun () -> handle t r))
        ()
    in
    if t.closed then Connection.shutdown c;
    t.conns <- c :: t.conns;
    (* The socket closes once the writing is over: a read that waits then
       ends. *)
    let closed = ref false in
    let close () =
      if not !closed then (
        closed := true;
        R.close socket)
    in
    let writer_done = ref None and writer_ended = ref false in
    R.spawn t.scope (fun () ->
        let* () = write_loop c socket ~close in
        writer_ended := true;
        Option.iter (fun k -> k ()) !writer_done;
        return ());
    let* () = read_loop c socket in
    let* () =
      if !writer_ended then return ()
      else
        R.wait (fun k ->
            writer_done := Some k;
            ignore)
    in
    close ();
    t.conns <- List.filter (fun c' -> c' != c) t.conns;
    return ()
end
