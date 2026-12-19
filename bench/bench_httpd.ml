(* Throughput and latency benchmarks for httpd across Eio, Lwt, Async,
   ocaml-tls, and OpenSSL:
     dune exec --profile release bench/bench_httpd.exe -- [OPTIONS]
   Options:
     --driver all|eio|lwt|async   which drivers to run (default: all)
     --mode all|h1|h2c|h2/ocaml-tls|h2/openssl
                                  which transport(s) to run (default: all)
     --duration SEC               seconds per workload (default: 1.5)
     --quick                      short smoke run (duration 0.25s)
     --memprof                    print top allocation sites (Gc.Memprof)

   In loopback mode, client and server share one process, so CPU and
   allocation figures cover both sides. *)

module C = Httpc.Client

let small_body = String.make 1024 's'
let big_body = String.make (1024 * 1024) 'b'

type mode = H1 | H2c | H2_ocaml_tls | H2_openssl

let mode_name = function
  | H1 -> "h1"
  | H2c -> "h2c"
  | H2_ocaml_tls -> "h2/ocaml-tls"
  | H2_openssl -> "h2/openssl"

let mode_https = function
  | H1 | H2c -> false
  | H2_ocaml_tls | H2_openssl -> true

let client_protocols = function
  | H1 -> [ `Http1 ]
  | H2c -> [ `Http2_cleartext ]
  | H2_ocaml_tls | H2_openssl -> [ `Http2 ]

let server_protocols = function
  | H1 -> [ `Http1 ]
  | H2c | H2_ocaml_tls | H2_openssl -> [ `Http2 ]

(* Ephemeral CA + 127.0.0.1 leaf certificate for TLS benchmarks. *)
module Certs = struct
  let () = Mirage_crypto_rng_unix.use_default ()

  let dn cn =
    X509.Distinguished_name.
      [ Relative_distinguished_name.singleton (CN (Common_name.v cn)) ]

  let sign ~extensions key subject ~issuer_key ~issuer =
    let now = Ptime_clock.now () in
    let valid_from =
      Option.get (Ptime.sub_span now (Ptime.Span.of_int_s 3600))
    in
    let valid_until =
      Option.get (Ptime.add_span now (Ptime.Span.of_int_s 3600))
    in
    let csr = Result.get_ok (X509.Signing_request.create subject key) in
    Result.get_ok
      (X509.Signing_request.sign csr ~valid_from ~valid_until ~extensions
         issuer_key issuer)

  let ca, cert, key =
    let ca_key = X509.Private_key.generate `ED25519 in
    let ca_ext =
      X509.Extension.(
        add Basic_constraints
          (true, (true, None))
          (singleton Key_usage (true, [ `Key_cert_sign ])))
    in
    let ca =
      sign ~extensions:ca_ext ca_key (dn "Bench CA") ~issuer_key:ca_key
        ~issuer:(dn "Bench CA")
    in
    let leaf_key = X509.Private_key.generate `ED25519 in
    let leaf_ext =
      X509.Extension.(
        singleton Subject_alt_name
          ( false,
            X509.General_name.(
              add IP
                [ Ipaddr.V4.to_octets Ipaddr.V4.localhost ]
                (singleton DNS [ "localhost" ])) ))
    in
    let cert =
      sign ~extensions:leaf_ext leaf_key (dn "localhost") ~issuer_key:ca_key
        ~issuer:(X509.Certificate.subject ca)
    in
    (ca, cert, leaf_key)

  let ca_file =
    let f = Filename.temp_file "httpd_bench_ca" ".pem" in
    at_exit (fun () -> try Sys.remove f with _ -> ());
    Out_channel.with_open_bin f (fun oc ->
        output_string oc (X509.Certificate.encode_pem ca));
    f

  let ocaml_tls_client =
    C.Ocaml_tls
      (X509.Authenticator.chain_of_trust
         ~time:(fun () -> Some (Ptime_clock.now ()))
         [ ca ])

  let ocaml_tls_server =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ cert ], key))
         ~alpn_protocols:[ "h2"; "http/1.1" ] ())
end

let cpu () =
  let t = Unix.times () in
  t.tms_utime +. t.tms_stime

let percentile arr p =
  let n = Array.length arr in
  if n = 0 then 0.
  else
    let idx = min (n - 1) (int_of_float (Float.floor (float n *. p))) in
    arr.(idx)

let print_req_stats ~label ~wall ~cpu_s ~alloc ~lats =
  let n = Array.length lats in
  Array.sort Float.compare lats;
  let rps = float n /. wall in
  let p50 = percentile lats 0.50 *. 1e3 in
  let p95 = percentile lats 0.95 *. 1e3 in
  let p99 = percentile lats 0.99 *. 1e3 in
  let b_per_req = if n = 0 then 0. else alloc /. float n in
  Printf.printf
    "  %-22s %9.0f req/s  p50=%5.2fms p95=%5.2fms p99=%5.2fms  cpu=%.2fs  \
     alloc=%.0f B/req\n\
     %!"
    label rps p50 p95 p99 cpu_s b_per_req

let print_bw_stats ~label ~wall ~cpu_s ~alloc ~bytes =
  let mib_s = float bytes /. 1048576. /. wall in
  let b_per_b = if bytes = 0 then 0. else alloc /. float bytes in
  Printf.printf
    "  %-22s %9.0f MiB/s  (%d MiB in %.2fs)  cpu=%.2fs  alloc=%.2f B/B\n%!"
    label mib_s (bytes / 1048576) wall cpu_s b_per_b

let use_iter = ref false

let run_eio ~duration mode =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  let cfg =
    {
      Httpd.Server.default_config with
      protocols = server_protocols mode;
      max_concurrent_streams = 256;
    }
  in
  let handler (req : Httpd_eio_ssl.request) =
    match req.target with
    | "/big" -> Httpd_eio_ssl.response 200 (String big_body)
    | _ -> Httpd_eio_ssl.response 200 (String small_body)
  in
  let server =
    match mode with
    | H1 | H2c -> Httpd_eio_ssl.create ~config:cfg ~sw ~clock handler
    | H2_ocaml_tls ->
        Httpd_eio_ssl.create ~tls:Certs.ocaml_tls_server ~config:cfg ~sw ~clock
          handler
    | H2_openssl ->
        let context =
          Httpd_eio_ssl.context ~protocols:[ `Http2 ]
            ~certificate:([ Certs.cert ], Certs.key)
            ()
        in
        Httpd_eio_ssl.create ~context ~config:cfg ~sw ~clock handler
  in
  let sock =
    Eio.Net.listen ~sw ~backlog:128 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr sock with
    | `Tcp (_, p) -> p
    | _ -> assert false
  in
  Eio.Fiber.fork ~sw (fun () -> Httpd_eio_ssl.listen server sock);
  let ccfg =
    {
      C.default_config with
      protocols = client_protocols mode;
      max_connections = 64;
    }
  in
  let client =
    match mode with
    | H1 | H2c -> Httpc_eio_ssl.create ~config:ccfg ~sw ~net ~clock ()
    | H2_ocaml_tls ->
        Httpc_eio_ssl.create ~tls:Certs.ocaml_tls_client ~config:ccfg ~sw ~net
          ~clock ()
    | H2_openssl ->
        let context = Httpc_eio_ssl.context ~ca_file:Certs.ca_file () in
        Httpc_eio_ssl.create ~tls:C.Runner_tls ~context ~config:ccfg ~sw ~net
          ~clock ()
  in
  let scheme = if mode_https mode then "https" else "http" in
  let url path = Printf.sprintf "%s://127.0.0.1:%d%s" scheme port path in
  let get_once path =
    match
      Httpc_eio_ssl.send client
        { meth = `GET; url = url path; headers = []; body = Empty }
    with
    | Error e -> failwith (C.error_to_string e)
    | Ok resp ->
        if resp.status <> 200 then failwith (string_of_int resp.status);
        if !use_iter then
          let n = ref 0 in
          match
            Httpc_eio_ssl.Body.iter_slices resp.body (fun { len; _ } ->
                n := !n + len)
          with
          | Ok () -> !n
          | Error e -> failwith (C.error_to_string e)
        else
          let rec drain n =
            match Httpc_eio_ssl.Body.next_slice resp.body with
            | Ok (Some { len; _ }) -> drain (n + len)
            | Ok None -> n
            | Error e -> failwith (C.error_to_string e)
          in
          drain 0
  in
  (* Warmup *)
  for _ = 1 to 10 do
    ignore (get_once "/small" : int)
  done;
  let run_reqs ~label ~concurrency path =
    let deadline = Unix.gettimeofday () +. duration in
    let lats = ref [] in
    let t0 = Unix.gettimeofday ()
    and c0 = cpu ()
    and a0 = Gc.allocated_bytes () in
    Eio.Fiber.List.iter ~max_fibers:concurrency
      (fun _ ->
        let rec loop () =
          let s0 = Unix.gettimeofday () in
          if s0 < deadline then (
            ignore (get_once path : int);
            let s1 = Unix.gettimeofday () in
            lats := (s1 -. s0) :: !lats;
            loop ())
        in
        loop ())
      (List.init concurrency Fun.id);
    let wall = Unix.gettimeofday () -. t0
    and cpu_s = cpu () -. c0
    and alloc = Gc.allocated_bytes () -. a0 in
    print_req_stats ~label ~wall ~cpu_s ~alloc ~lats:(Array.of_list !lats)
  in
  let run_bw ~label ~concurrency =
    let deadline = Unix.gettimeofday () +. duration in
    let total = ref 0 in
    let t0 = Unix.gettimeofday ()
    and c0 = cpu ()
    and a0 = Gc.allocated_bytes () in
    Eio.Fiber.List.iter ~max_fibers:concurrency
      (fun _ ->
        let rec loop () =
          if Unix.gettimeofday () < deadline then (
            let n = get_once "/big" in
            total := !total + n;
            loop ())
        in
        loop ())
      (List.init concurrency Fun.id);
    let wall = Unix.gettimeofday () -. t0
    and cpu_s = cpu () -. c0
    and alloc = Gc.allocated_bytes () -. a0 in
    print_bw_stats ~label ~wall ~cpu_s ~alloc ~bytes:!total
  in
  Printf.printf "eio, %s\n%!" (mode_name mode);
  run_reqs ~label:"1 KiB GET (n=1)" ~concurrency:1 "/small";
  run_reqs ~label:"1 KiB GET (n=32)" ~concurrency:32 "/small";
  run_bw ~label:"1 MiB GET (n=8)" ~concurrency:8;
  Httpc_eio_ssl.close client;
  Httpd_eio_ssl.close server

let run_lwt ~duration mode =
  let ( let* ) = Lwt.bind in
  let cfg =
    {
      Httpd.Server.default_config with
      protocols = server_protocols mode;
      max_concurrent_streams = 256;
    }
  in
  let handler (req : Httpd_lwt_ssl.request) =
    match req.target with
    | "/big" -> Lwt.return (Httpd_lwt_ssl.response 200 (String big_body))
    | _ -> Lwt.return (Httpd_lwt_ssl.response 200 (String small_body))
  in
  let server =
    match mode with
    | H1 | H2c -> Httpd_lwt_ssl.create ~config:cfg handler
    | H2_ocaml_tls ->
        Httpd_lwt_ssl.create ~tls:Certs.ocaml_tls_server ~config:cfg handler
    | H2_openssl ->
        let context =
          Httpd_lwt_ssl.context ~protocols:[ `Http2 ]
            ~certificate:([ Certs.cert ], Certs.key)
            ()
        in
        Httpd_lwt_ssl.create ~context ~config:cfg handler
  in
  let main () =
    let sock = Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
    Lwt_unix.setsockopt sock Unix.SO_REUSEADDR true;
    let* () =
      Lwt_unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0))
    in
    Lwt_unix.listen sock 128;
    let port =
      match Lwt_unix.getsockname sock with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> assert false
    in
    let listening = Httpd_lwt_ssl.listen server sock in
    let ccfg =
      {
        C.default_config with
        protocols = client_protocols mode;
        max_connections = 64;
      }
    in
    let client =
      match mode with
      | H1 | H2c -> Httpc_lwt_ssl.create ~config:ccfg ()
      | H2_ocaml_tls ->
          Httpc_lwt_ssl.create ~tls:Certs.ocaml_tls_client ~config:ccfg ()
      | H2_openssl ->
          let context = Httpc_lwt_ssl.context ~ca_file:Certs.ca_file () in
          Httpc_lwt_ssl.create ~tls:C.Runner_tls ~context ~config:ccfg ()
    in
    let scheme = if mode_https mode then "https" else "http" in
    let url path = Printf.sprintf "%s://127.0.0.1:%d%s" scheme port path in
    let get_once path =
      let* r =
        Httpc_lwt_ssl.send client
          { meth = `GET; url = url path; headers = []; body = Empty }
      in
      match r with
      | Error e -> failwith (C.error_to_string e)
      | Ok resp ->
          if resp.status <> 200 then failwith (string_of_int resp.status);
          if !use_iter then
            let n = ref 0 in
            let* res =
              Httpc_lwt_ssl.Body.iter_slices resp.body (fun { len; _ } ->
                  n := !n + len)
            in
            match res with
            | Ok () -> Lwt.return !n
            | Error e -> failwith (C.error_to_string e)
          else
            let rec drain n =
              let* s = Httpc_lwt_ssl.Body.next_slice resp.body in
              match s with
              | Ok (Some { len; _ }) -> drain (n + len)
              | Ok None -> Lwt.return n
              | Error e -> failwith (C.error_to_string e)
            in
            drain 0
    in
    let rec warmup n =
      if n = 0 then Lwt.return ()
      else
        let* _ = get_once "/small" in
        warmup (n - 1)
    in
    let* () = warmup 10 in
    let run_reqs ~label ~concurrency path =
      let deadline = Unix.gettimeofday () +. duration in
      let lats = ref [] in
      let t0 = Unix.gettimeofday ()
      and c0 = cpu ()
      and a0 = Gc.allocated_bytes () in
      let rec worker () =
        let s0 = Unix.gettimeofday () in
        if s0 >= deadline then Lwt.return ()
        else
          let* _ = get_once path in
          let s1 = Unix.gettimeofday () in
          lats := (s1 -. s0) :: !lats;
          worker ()
      in
      let* () = Lwt.join (List.init concurrency (fun _ -> worker ())) in
      let wall = Unix.gettimeofday () -. t0
      and cpu_s = cpu () -. c0
      and alloc = Gc.allocated_bytes () -. a0 in
      print_req_stats ~label ~wall ~cpu_s ~alloc ~lats:(Array.of_list !lats);
      Lwt.return ()
    in
    let run_bw ~label ~concurrency =
      let deadline = Unix.gettimeofday () +. duration in
      let total = ref 0 in
      let t0 = Unix.gettimeofday ()
      and c0 = cpu ()
      and a0 = Gc.allocated_bytes () in
      let rec worker () =
        if Unix.gettimeofday () >= deadline then Lwt.return ()
        else
          let* n = get_once "/big" in
          total := !total + n;
          worker ()
      in
      let* () = Lwt.join (List.init concurrency (fun _ -> worker ())) in
      let wall = Unix.gettimeofday () -. t0
      and cpu_s = cpu () -. c0
      and alloc = Gc.allocated_bytes () -. a0 in
      print_bw_stats ~label ~wall ~cpu_s ~alloc ~bytes:!total;
      Lwt.return ()
    in
    Printf.printf "lwt, %s\n%!" (mode_name mode);
    let* () = run_reqs ~label:"1 KiB GET (n=1)" ~concurrency:1 "/small" in
    let* () = run_reqs ~label:"1 KiB GET (n=32)" ~concurrency:32 "/small" in
    let* () = run_bw ~label:"1 MiB GET (n=8)" ~concurrency:8 in
    Httpc_lwt_ssl.close client;
    Httpd_lwt_ssl.close server;
    let* () = listening in
    Lwt_unix.close sock
  in
  Lwt_main.run (main ())

let run_async ~duration modes =
  let module Deferred = Async_kernel.Deferred in
  let module Socket = Async_unix.Unix.Socket in
  let ( let* ) d f = Deferred.bind d ~f in
  let run_one mode =
    let cfg =
      {
        Httpd.Server.default_config with
        protocols = server_protocols mode;
        max_concurrent_streams = 256;
      }
    in
    let handler (req : Httpd_async.request) =
      match req.target with
      | "/big" -> Deferred.return (Httpd_async.response 200 (String big_body))
      | _ -> Deferred.return (Httpd_async.response 200 (String small_body))
    in
    let tls =
      match mode with H2_ocaml_tls -> Some Certs.ocaml_tls_server | _ -> None
    in
    let server = Httpd_async.create ?tls ~config:cfg handler in
    let sock =
      Socket.create Socket.Type.tcp |> fun s ->
      Socket.bind_inet s
        (Socket.Address.Inet.create Async_unix.Unix.Inet_addr.localhost ~port:0)
      |> Socket.listen ~backlog:128
    in
    let port = Socket.Address.Inet.port (Socket.getsockname sock) in
    let listening = Httpd_async.listen server sock in
    let ccfg =
      {
        C.default_config with
        protocols = client_protocols mode;
        max_connections = 64;
      }
    in
    let client =
      match mode with
      | H2_ocaml_tls ->
          Httpc_async.create ~tls:Certs.ocaml_tls_client ~config:ccfg ()
      | _ -> Httpc_async.create ~config:ccfg ()
    in
    let scheme = if mode_https mode then "https" else "http" in
    let url path = Printf.sprintf "%s://127.0.0.1:%d%s" scheme port path in
    let get_once path =
      let* r =
        Httpc_async.send client
          { meth = `GET; url = url path; headers = []; body = Empty }
      in
      match r with
      | Error e -> failwith (C.error_to_string e)
      | Ok resp ->
          if resp.status <> 200 then failwith (string_of_int resp.status);
          if !use_iter then
            let n = ref 0 in
            let* res =
              Httpc_async.Body.iter_slices resp.body (fun { len; _ } ->
                  n := !n + len)
            in
            match res with
            | Ok () -> Deferred.return !n
            | Error e -> failwith (C.error_to_string e)
          else
            let rec drain n =
              let* s = Httpc_async.Body.next_slice resp.body in
              match s with
              | Ok (Some { len; _ }) -> drain (n + len)
              | Ok None -> Deferred.return n
              | Error e -> failwith (C.error_to_string e)
            in
            drain 0
    in
    let rec warmup n =
      if n = 0 then Deferred.return ()
      else
        let* _ = get_once "/small" in
        warmup (n - 1)
    in
    let* () = warmup 10 in
    let run_reqs ~label ~concurrency path =
      let deadline = Unix.gettimeofday () +. duration in
      let lats = ref [] in
      let t0 = Unix.gettimeofday ()
      and c0 = cpu ()
      and a0 = Gc.allocated_bytes () in
      let rec worker () =
        let s0 = Unix.gettimeofday () in
        if s0 >= deadline then Deferred.return ()
        else
          let* _ = get_once path in
          let s1 = Unix.gettimeofday () in
          lats := (s1 -. s0) :: !lats;
          worker ()
      in
      let* () =
        Deferred.all_unit (List.init concurrency (fun _ -> worker ()))
      in
      let wall = Unix.gettimeofday () -. t0
      and cpu_s = cpu () -. c0
      and alloc = Gc.allocated_bytes () -. a0 in
      print_req_stats ~label ~wall ~cpu_s ~alloc ~lats:(Array.of_list !lats);
      Deferred.return ()
    in
    let run_bw ~label ~concurrency =
      let deadline = Unix.gettimeofday () +. duration in
      let total = ref 0 in
      let t0 = Unix.gettimeofday ()
      and c0 = cpu ()
      and a0 = Gc.allocated_bytes () in
      let rec worker () =
        if Unix.gettimeofday () >= deadline then Deferred.return ()
        else
          let* n = get_once "/big" in
          total := !total + n;
          worker ()
      in
      let* () =
        Deferred.all_unit (List.init concurrency (fun _ -> worker ()))
      in
      let wall = Unix.gettimeofday () -. t0
      and cpu_s = cpu () -. c0
      and alloc = Gc.allocated_bytes () -. a0 in
      print_bw_stats ~label ~wall ~cpu_s ~alloc ~bytes:!total;
      Deferred.return ()
    in
    Printf.printf "async, %s\n%!" (mode_name mode);
    let* () = run_reqs ~label:"1 KiB GET (n=1)" ~concurrency:1 "/small" in
    let* () = run_reqs ~label:"1 KiB GET (n=32)" ~concurrency:32 "/small" in
    let* () = run_bw ~label:"1 MiB GET (n=8)" ~concurrency:8 in
    Httpc_async.close client;
    Httpd_async.close server;
    let* () = listening in
    Async_unix.Fd.close (Socket.fd sock)
  in
  let rec go = function
    | [] -> Deferred.return ()
    | m :: rest ->
        let* () = run_one m in
        go rest
  in
  Deferred.upon (go modes) (fun () -> Async_unix.Shutdown.shutdown 0);
  Core.never_returns (Async_unix.Scheduler.go ())

let memprof_sites : (string, int ref) Hashtbl.t = Hashtbl.create 128

let start_memprof () =
  Hashtbl.clear memprof_sites;
  let track (a : Gc.Memprof.allocation) =
    let slots =
      Option.value ~default:[||] (Printexc.backtrace_slots a.callstack)
    in
    let key =
      let rec go i =
        if i >= Array.length slots then "?"
        else
          match Printexc.Slot.location slots.(i) with
          | Some l ->
              let base = Filename.basename l.filename in
              if
                List.mem base
                  [
                    "list.ml";
                    "bytes.ml";
                    "string.ml";
                    "buffer.ml";
                    "bigstringaf.ml";
                    "bigarray.ml";
                    "faraday.ml";
                    "angstrom.ml";
                    "cstruct.ml";
                  ]
              then go (i + 1)
              else Printf.sprintf "%s:%d" l.filename l.line_number
          | None -> go (i + 1)
      in
      go 0
    in
    let c =
      match Hashtbl.find_opt memprof_sites key with
      | Some r -> r
      | None ->
          let r = ref 0 in
          Hashtbl.add memprof_sites key r;
          r
    in
    c := !c + a.n_samples;
    None
  in
  Gc.Memprof.start ~sampling_rate:1e-3 ~callstack_size:16
    { Gc.Memprof.null_tracker with alloc_minor = track; alloc_major = track }

let stop_memprof () =
  Gc.Memprof.stop ();
  let items =
    Hashtbl.fold (fun k r acc -> (!r, k) :: acc) memprof_sites []
    |> List.sort (fun (a, _) (b, _) -> compare b a)
  in
  let total = List.fold_left (fun s (n, _) -> s + n) 0 items in
  Printf.printf "\nTop allocation sites (%d samples):\n" total;
  let rec take k = function
    | [] -> ()
    | _ when k = 0 -> ()
    | (n, site) :: rest ->
        Printf.printf "  %5.1f%%  %6d  %s\n"
          (100. *. float n /. float (max 1 total))
          n site;
        take (k - 1) rest
  in
  take 15 items

let () =
  let driver = ref "all"
  and mode_filter = ref "all"
  and duration = ref 1.5
  and use_memprof = ref false in
  let specs =
    [
      ( "--driver",
        Arg.Set_string driver,
        "all|eio|lwt|async  Driver(s) to benchmark (default: all)" );
      ( "--mode",
        Arg.Set_string mode_filter,
        "all|h1|h2c|h2/ocaml-tls|h2/openssl  Transport(s) (default: all)" );
      ( "--duration",
        Arg.Set_float duration,
        "SEC  Duration per workload in seconds (default: 1.5)" );
      ( "--quick",
        Arg.Unit (fun () -> duration := 0.25),
        "Short smoke benchmark (0.25s per workload)" );
      ( "--memprof",
        Arg.Set use_memprof,
        "Sample and print top allocation sites with Gc.Memprof" );
      ( "--iter",
        Arg.Set use_iter,
        "Read response bodies with Body.iter_slices instead of Body.next_slice"
      );
    ]
  in
  Arg.parse specs
    (fun s -> raise (Arg.Bad ("unexpected argument: " ^ s)))
    "bench_httpd.exe [--driver all|eio|lwt|async] [--mode ...] [--duration \
     SEC] [--quick] [--memprof]";
  let d = !duration in
  let filter_modes ms =
    match !mode_filter with
    | "all" -> ms
    | wanted ->
        let kept = List.filter (fun m -> mode_name m = wanted) ms in
        if kept = [] then (
          Printf.eprintf "unknown mode %S\n" wanted;
          exit 2);
        kept
  in
  let all_modes = filter_modes [ H1; H2c; H2_ocaml_tls; H2_openssl ] in
  let async_modes =
    if !mode_filter = "h2/openssl" then []
    else filter_modes [ H1; H2c; H2_ocaml_tls ]
  in
  Printf.printf
    "httpd loopback benchmark (%.2fs/workload; client+server in one process)\n\n\
     %!"
    d;
  if !use_memprof then ignore (start_memprof () : Gc.Memprof.t);
  let finish () = if !use_memprof then stop_memprof () in
  match !driver with
  | "eio" ->
      List.iter (run_eio ~duration:d) all_modes;
      finish ()
  | "lwt" ->
      List.iter (run_lwt ~duration:d) all_modes;
      finish ()
  | "async" ->
      at_exit finish;
      run_async ~duration:d async_modes
  | "all" ->
      List.iter (run_eio ~duration:d) all_modes;
      List.iter (run_lwt ~duration:d) all_modes;
      at_exit finish;
      run_async ~duration:d async_modes
  | s ->
      Printf.eprintf "unknown driver %S (expected all, eio, lwt, async)\n" s;
      exit 2
