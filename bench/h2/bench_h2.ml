(* httpc under many requests at once, against bench/h2/go's server:
     bench_h2.exe DRIVER TLS PROTO WORK N [DURATION]
   DRIVER: eio or lwt. TLS: none, ocaml-tls or openssl. PROTO: h2 or h1.
   WORK: echo (POST of 100 bytes, sent back) or download (GET of 1 MiB).
   N requests are kept in flight for DURATION seconds (3 by default), after
   half a second of warm-up. Over HTTP/2 they all go on one connection;
   over HTTP/1.1 the pool has N connections. In clear, HTTP/2 is spoken
   with prior knowledge: a runner whose "TLS" leaves the socket as it is
   and says that ALPN chose h2. The environment gives the server:
   BENCH_PORT (clear; TLS on the next port) and BENCH_CA (its CA's PEM).
   Prints one line of key=value. With BENCH_MEMPROF set, then the
   allocations by site; with BENCH_TIMEOUTS=off, the requests have no
   [response_timeout] nor [read_timeout], hence no timer. *)

module C = Httpc.Client

let driver = Sys.argv.(1)
let tls = Sys.argv.(2)
let proto = Sys.argv.(3)
let work = Sys.argv.(4)
let n = int_of_string Sys.argv.(5)

let duration =
  if Array.length Sys.argv > 6 then float_of_string Sys.argv.(6) else 3.

let warmup = 0.5
let port = int_of_string (Sys.getenv "BENCH_PORT")
let ca_file = Sys.getenv "BENCH_CA"
let download_size = 1048576
let echo_body = String.make 100 'x'

let url =
  let scheme, port =
    match (tls, proto) with
    | "none", "h1" -> ("http", port)
    | "none", "h2" -> ("https", port) (* the runner's "TLS": none *)
    | _ -> ("https", port + 1)
  in
  Printf.sprintf "%s://127.0.0.1:%d/%s" scheme port
    (if work = "echo" then "echo"
     else Printf.sprintf "download?size=%d" download_size)

let expected = if work = "echo" then String.length echo_body else download_size

let client_tls =
  match tls with
  | "ocaml-tls" ->
      let ca =
        In_channel.with_open_bin ca_file In_channel.input_all
        |> X509.Certificate.decode_pem_multiple |> Result.get_ok
      in
      C.Ocaml_tls
        (X509.Authenticator.chain_of_trust
           ~time:(fun () -> Some (Ptime_clock.now ()))
           ca)
  | "none" | "openssl" -> C.Runner_tls
  | s -> failwith ("TLS: " ^ s)

let config =
  {
    C.default_config with
    http2 = proto = "h2";
    max_connections = (if proto = "h2" then 1 else n);
    proxy = No_proxy;
    (* With BENCH_TIMEOUTS=off, no timer per request: what they cost. *)
    response_timeout =
      (if Sys.getenv_opt "BENCH_TIMEOUTS" = Some "off" then infinity
       else C.default_config.response_timeout);
    read_timeout =
      (if Sys.getenv_opt "BENCH_TIMEOUTS" = Some "off" then infinity
       else C.default_config.read_timeout);
  }

(* Latencies, in seconds, of the requests measured. *)
let latencies = Float.Array.make 4_000_000 0.
let count = ref 0
let warm = ref 0 (* the requests of the warm-up *)
let errors = ref 0

let record t0 =
  let i = !count in
  if i < Float.Array.length latencies then
    Float.Array.unsafe_set latencies i (Unix.gettimeofday () -. t0);
  count := i + 1

let error e =
  incr errors;
  if !errors = 1 then prerr_endline (C.error_to_string e)

let request : _ =
  if work = "echo" then fun meth_url ->
    ( `POST,
      meth_url,
      [ ("content-type", "application/octet-stream") ],
      Some echo_body )
  else fun meth_url -> (`GET, meth_url, [], None)

(* User and system time of this process. *)
let cpu () =
  let t = Unix.times () in
  (t.tms_utime, t.tms_stime)

(* With BENCH_MEMPROF set, the allocations of the requests measured, by
   site: Gc.Memprof samples them, and each sample goes to the first frame
   of its call stack outside the code that everything shares (the
   standard library, Angstrom, Faraday, Bigstringaf, Psq, ...). Printed
   after the line of counters, in words per request. *)
module Sites = struct
  let rate = 1e-4
  let on = Sys.getenv_opt "BENCH_MEMPROF" <> None

  let sites : (string, float ref * (string, float ref) Hashtbl.t) Hashtbl.t =
    Hashtbl.create 256

  let shared file =
    let base = Filename.basename file in
    String.starts_with ~prefix:"camlinternal" (String.lowercase_ascii base)
    || List.mem (Filename.dirname file) [ "."; "stdlib" ]
       && List.mem base
            [
              "list.ml";
              "bytes.ml";
              "string.ml";
              "queue.ml";
              "hashtbl.ml";
              "array.ml";
              "buffer.ml";
              "printf.ml";
              "format.ml";
              "seq.ml";
              "option.ml";
              "fun.ml";
              "effect.ml";
              "lazy.ml";
              "int32.ml";
              "int64.ml";
              "map.ml";
              "set.ml";
              "float.ml";
              "bigarray.ml";
              "stdlib.ml";
              "domain.ml";
              "printexc.ml";
              "result.ml";
              "char.ml";
              "stack.ml";
              "obj.ml";
              "atomic.ml";
              "mutex.ml";
            ]
    || List.exists
         (fun l -> String.starts_with ~prefix:l base)
         [
           "angstrom"; "faraday"; "bigstringaf"; "psq"; "lwt_dllist"; "cstruct";
         ]
    || List.mem base
         [
           "parser.ml";
           "buffering.ml";
           "input.ml";
           "more.ml";
           "exported_state.ml";
           "unbuffered.ml";
         ]

  let record (a : Gc.Memprof.allocation) =
    let n = a.n_samples and callstack = a.callstack in
    let slots =
      Option.value ~default:[||] (Printexc.backtrace_slots callstack)
    in
    let loc i =
      match Printexc.Slot.location slots.(i) with
      | Some l -> Some l
      | None -> None
    in
    let rec first i =
      if i >= Array.length slots then None
      else
        match loc i with
        | Some l when not (shared l.filename) -> Some l
        | _ -> first (i + 1)
    in
    let key, via =
      match first 0 with
      | None -> ("?", "")
      | Some l ->
          ( Printf.sprintf "%s:%d%s" l.filename l.line_number
              (if a.source = Custom then " (out of the heap)" else ""),
            match loc 0 with
            | Some l0 when l0 != l && shared l0.filename ->
                Printf.sprintf "%s:%d" l0.filename l0.line_number
            | _ -> "" )
    in
    let total, vias =
      match Hashtbl.find_opt sites key with
      | Some x -> x
      | None ->
          let x = (ref 0., Hashtbl.create 4) in
          Hashtbl.add sites key x;
          x
    in
    total := !total +. float n;
    match Hashtbl.find_opt vias via with
    | Some r -> r := !r +. float n
    | None -> Hashtbl.add vias via (ref (float n))

  let start () =
    if on then
      ignore
        (Gc.Memprof.start ~sampling_rate:rate ~callstack_size:64
           {
             Gc.Memprof.null_tracker with
             alloc_minor =
               (fun a ->
                 record a;
                 None);
             alloc_major =
               (fun a ->
                 record a;
                 None);
           }
          : Gc.Memprof.t)

  let stop reqs =
    if on then (
      Gc.Memprof.stop ();
      let l =
        Hashtbl.fold (fun k (t, v) acc -> (k, !t, v) :: acc) sites []
        |> List.sort (fun (_, a, _) (_, b, _) -> Float.compare b a)
      in
      let per x = x /. rate /. float (max reqs 1) in
      List.iteri
        (fun i (k, t, vias) ->
          if i < 40 then
            let vias =
              Hashtbl.fold (fun k v acc -> (k, !v) :: acc) vias []
              |> List.sort (fun (_, a) (_, b) -> Float.compare b a)
              |> List.filter (fun (k, _) -> k <> "")
            in
            Printf.printf "alloc %7.0f w/req  %s%s\n" (per t) k
              (match vias with [] -> "" | (v, _) :: _ -> "  (in " ^ v ^ ")"))
        l;
      flush stdout)
end

(* The counters of the requests measured, as one line. *)
let report ~wall ~c0 ~c1 ~(g0 : Gc.stat) ~(g1 : Gc.stat) ~connections =
  let reqs = !count in
  let m = min reqs (Float.Array.length latencies) in
  let a = Float.Array.sub latencies 0 m in
  Float.Array.sort Float.compare a;
  let pct p =
    if m = 0 then 0.
    else Float.Array.get a (min (m - 1) (int_of_float (p *. float m))) *. 1e6
  in
  let per x = x /. float (max reqs 1) in
  let usr = fst c1 -. fst c0 and sys = snd c1 -. snd c0 in
  Printf.printf
    "reqs=%d all_reqs=%d errors=%d wall_s=%.3f rps=%.0f p50_us=%.0f \
     p99_us=%.0f usr_s=%.3f sys_s=%.3f cpu_us_req=%.1f minor_w_req=%.0f \
     major_w_req=%.0f minor_gcs=%d major_gcs=%d connections=%d\n\
     %!"
    reqs (reqs + !warm) !errors wall
    (float reqs /. wall)
    (pct 0.5) (pct 0.99) usr sys
    (per (usr +. sys) *. 1e6)
    (per (g1.minor_words -. g0.minor_words))
    (per (g1.major_words -. g0.major_words))
    (g1.minor_collections - g0.minor_collections)
    (g1.major_collections - g0.major_collections)
    connections

(* What [One] needs of a client: [Httpc.Client.S] without [create], which
   the OpenSSL drivers give with other arguments. *)
module type SEND = sig
  type 'a io
  type t

  type body =
    | Empty
    | String of string
    | Stream of { length : int64 option; next : unit -> string option io }

  type request = {
    meth : Httpc.Client.meth;
    url : string;
    headers : (string * string) list;
    body : body;
  }

  module Body : sig
    type t
    type slice = { buf : Bigstringaf.t; off : int; len : int }

    val next_slice : t -> (slice option, C.error) result io
  end

  type response = {
    status : int;
    headers : (string * string) list;
    body : Body.t;
  }

  val send :
    t ->
    ?timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    request ->
    (response, C.error) result io
end

module Eio_bench = struct
  (* HTTP/2 in clear: the socket as it is, and h2 as ALPN's choice. *)
  module H2c = struct
    type tag = [ `Generic ]
    type config = unit

    let connect () ~host:_ ~port:_ ~alpn:_ socket =
      ((socket :> Eio.Flow.two_way_ty Eio.Resource.t), Some "h2")
  end

  module R = Httpc_eio.Make_runner (H2c)
  module H2c_client = C.Make (R)

  (* One request, its body read and dropped: the bytes it had. *)
  module One (X : SEND with type 'a io = 'a) = struct
    let f (c : X.t) () =
      let meth, url, headers, body = request url in
      let body = match body with Some s -> X.String s | None -> X.Empty in
      match X.send c { meth; url; headers; body } with
      | Error e -> Error e
      | Ok r ->
          let rec drain k =
            match X.Body.next_slice r.X.body with
            | Ok (Some s) -> drain (k + s.len)
            | Ok None -> Ok k
            | Error e -> Error e
          in
          drain 0
  end

  let main () =
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun sw ->
    let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
    let send, opened =
      match tls with
      | "none" when proto = "h2" ->
          let c =
            H2c_client.create ~tls:client_tls ~config
              {
                R.sw;
                net :> [ `Generic ] Eio.Net.ty Eio.Resource.t;
                clock :> float Eio.Time.clock_ty Eio.Resource.t;
                tls = ();
              }
          in
          let module O = One (H2c_client) in
          (O.f c, fun () -> H2c_client.opened c)
      | "openssl" ->
          let context = Httpc_eio_ssl.context ~ca_file () in
          let c =
            Httpc_eio_ssl.create ~tls:client_tls ~config ~context ~sw ~net
              ~clock ()
          in
          let module O = One (Httpc_eio_ssl) in
          (O.f c, fun () -> Httpc_eio_ssl.opened c)
      | _ ->
          let c = Httpc_eio.create ~tls:client_tls ~config ~sw ~net ~clock () in
          let module O = One (Httpc_eio) in
          (O.f c, fun () -> Httpc_eio.opened c)
    in
    let run seconds ~measured =
      let deadline = Unix.gettimeofday () +. seconds in
      Eio.Fiber.all
        (List.init n (fun _ () ->
             while Unix.gettimeofday () < deadline do
               let t0 = Unix.gettimeofday () in
               match send () with
               | Ok k when k = expected ->
                   if measured then record t0 else incr warm
               | Ok k -> failwith (Printf.sprintf "%d bytes" k)
               | Error e -> error e
             done))
    in
    run warmup ~measured:false;
    Sites.start ();
    let g0 = Gc.quick_stat () and c0 = cpu () and t0 = Unix.gettimeofday () in
    run duration ~measured:true;
    let wall = Unix.gettimeofday () -. t0 and c1 = cpu () in
    let g1 = Gc.quick_stat () in
    report ~wall ~c0 ~c1 ~g0 ~g1 ~connections:(opened ());
    Sites.stop !count;
    Eio.Switch.fail sw Exit
end

module Lwt_bench = struct
  open Lwt.Syntax

  module H2c = struct
    type config = unit

    let connect () ~host:_ ~port:_ ~alpn:_ fd =
      let rec write s off =
        if off >= String.length s then Lwt.return ()
        else
          let* k = Lwt_unix.write_string fd s off (String.length s - off) in
          write s (off + k)
      in
      Lwt.return
        ( {
            Httpc_lwt.read = (fun buf ~off ~len -> Lwt_bytes.read fd buf off len);
            write = (fun s -> write s 0);
            shutdown = (fun () -> ());
          },
          Some "h2" )
  end

  module R = Httpc_lwt.Make_runner (H2c)
  module H2c_client = C.Make (R)

  module One (X : SEND with type 'a io = 'a Lwt.t) = struct
    let f (c : X.t) () =
      let meth, url, headers, body = request url in
      let body = match body with Some s -> X.String s | None -> X.Empty in
      let* r = X.send c { meth; url; headers; body } in
      match r with
      | Error e -> Lwt.return (Error e)
      | Ok r ->
          let rec drain k =
            let* s = X.Body.next_slice r.X.body in
            match s with
            | Ok (Some s) -> drain (k + s.len)
            | Ok None -> Lwt.return (Ok k)
            | Error e -> Lwt.return (Error e)
          in
          drain 0
  end

  let main () =
    Httpc_lwt.ignore_sigpipe ();
    let send, opened =
      match tls with
      | "none" when proto = "h2" ->
          let c = H2c_client.create ~tls:client_tls ~config { R.tls = () } in
          let module O = One (H2c_client) in
          (O.f c, fun () -> H2c_client.opened c)
      | "openssl" ->
          let context = Httpc_lwt_ssl.context ~ca_file () in
          let c = Httpc_lwt_ssl.create ~tls:client_tls ~config ~context () in
          let module O = One (Httpc_lwt_ssl) in
          (O.f c, fun () -> Httpc_lwt_ssl.opened c)
      | _ ->
          let c = Httpc_lwt.create ~tls:client_tls ~config () in
          let module O = One (Httpc_lwt) in
          (O.f c, fun () -> Httpc_lwt.opened c)
    in
    let run seconds ~measured =
      let deadline = Unix.gettimeofday () +. seconds in
      let rec loop () =
        if Unix.gettimeofday () >= deadline then Lwt.return ()
        else
          let t0 = Unix.gettimeofday () in
          let* r = send () in
          (match r with
          | Ok k when k = expected -> if measured then record t0 else incr warm
          | Ok k -> failwith (Printf.sprintf "%d bytes" k)
          | Error e -> error e);
          loop ()
      in
      Lwt.join (List.init n (fun _ -> loop ()))
    in
    Lwt_main.run
      (let* () = run warmup ~measured:false in
       Sites.start ();
       let g0 = Gc.quick_stat ()
       and c0 = cpu ()
       and t0 = Unix.gettimeofday () in
       let* () = run duration ~measured:true in
       let wall = Unix.gettimeofday () -. t0 and c1 = cpu () in
       let g1 = Gc.quick_stat () in
       report ~wall ~c0 ~c1 ~g0 ~g1 ~connections:(opened ());
       Sites.stop !count;
       Lwt.return ())
end

let () =
  match driver with
  | "eio" -> ( try Eio_bench.main () with Exit -> ())
  | "lwt" -> Lwt_bench.main ()
  | d -> failwith ("driver: " ^ d)
