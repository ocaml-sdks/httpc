(* httpc's two TLS, ocaml-tls (Ocaml_tls) and OpenSSL (Httpc_eio_ssl's
   Runner_tls), against a server whose own TLS stays the same:
     bench_tls.exe CA-FILE BASE-URL
   BASE-URL serves /big and /small (bench/run.sh sets one up). Each test
   gives the time it takes and the processor time of this process. Bodies
   are read with Body.next, or with Body.next_slice when the environment
   sets BENCH_READ=next_slice. *)

module C = Httpc.Client

let ca_file = Sys.argv.(1)
let base = Sys.argv.(2)

let slice =
  match Sys.getenv_opt "BENCH_READ" with
  | None | Some "next" -> false
  | Some "next_slice" -> true
  | Some s -> failwith ("BENCH_READ: " ^ s)

let get client path =
  match Httpc_eio_ssl.send client `GET (base ^ path) with
  | Error e -> failwith (C.error_to_string e)
  | Ok resp ->
      if resp.status <> 200 then failwith (string_of_int resp.status);
      (* The body is read and dropped. *)
      let rec drain n =
        match Httpc_eio_ssl.Body.next resp.body with
        | Ok (Some s) -> drain (n + String.length s)
        | Ok None -> n
        | Error e -> failwith (C.error_to_string e)
      in
      let rec drain_slices n =
        match Httpc_eio_ssl.Body.next_slice resp.body with
        | Ok (Some { len; _ }) -> drain_slices (n + len)
        | Ok None -> n
        | Error e -> failwith (C.error_to_string e)
      in
      if slice then drain_slices 0 else drain 0

let cpu () =
  let t = Unix.times () in
  t.tms_utime +. t.tms_stime

(* [f ()] gives what to print, from the time it took. [opened ()] counts
   the connections opened so far. *)
let measure ~opened name f =
  let t0 = Unix.gettimeofday () and c0 = cpu () and o0 = opened () in
  let what = f () in
  let wall = Unix.gettimeofday () -. t0 and cpu = cpu () -. c0 in
  Printf.printf "  %-26s %7.2f s %7.2f s cpu  %-18s %d connection(s)\n%!" name
    wall cpu (what ~wall)
    (opened () - o0)

let () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let ca =
    In_channel.with_open_bin ca_file In_channel.input_all
    |> X509.Certificate.decode_pem_multiple |> Result.get_ok
  in
  let ocaml_tls =
    C.Ocaml_tls
      (X509.Authenticator.chain_of_trust
         ~time:(fun () -> Some (Ptime_clock.now ()))
         ca)
  in
  let context = Httpc_eio_ssl.context ~ca_file () in
  List.iter
    (fun (protocol, http2) ->
      List.iter
        (fun (name, tls) ->
          Printf.printf "%s, %s\n%!" name protocol;
          let config =
            {
              C.default_config with
              protocols = (if http2 then [ `Http1; `Http2 ] else [ `Http1 ]);
            }
          in
          let client () =
           fun sw ->
            Httpc_eio_ssl.create ~tls ~config ~context ~sw ~net ~clock ()
          in
          Eio.Switch.run (fun sw ->
              let c = client () sw in
              let measure =
                measure ~opened:(fun () ->
                    (Httpc_eio_ssl.stats c).Httpc.Client.opened)
              in
              ignore (get c "/small" : int);
              measure "256 MiB, one connection" (fun () ->
                  let n = ref 0 and a0 = Gc.allocated_bytes () in
                  for _ = 1 to 4 do
                    n := !n + get c "/big"
                  done;
                  (* What reading allocates, for each byte of the body. *)
                  let per_byte = (Gc.allocated_bytes () -. a0) /. float !n in
                  fun ~wall ->
                    Printf.sprintf "%.0f MiB/s, %.2f B alloc/B"
                      (float !n /. 1048576. /. wall)
                      per_byte);
              measure "5000 small, one by one" (fun () ->
                  for _ = 1 to 5000 do
                    ignore (get c "/small" : int)
                  done;
                  fun ~wall -> Printf.sprintf "%.0f requests/s" (5000. /. wall));
              measure "5000 small, 50 at once" (fun () ->
                  Eio.Fiber.List.iter ~max_fibers:50
                    (fun _ -> ignore (get c "/small" : int))
                    (List.init 5000 Fun.id);
                  fun ~wall -> Printf.sprintf "%.0f requests/s" (5000. /. wall));
              Httpc_eio_ssl.close c);
          let total = ref 0 in
          measure
            ~opened:(fun () -> !total)
            "500 new connections"
            (fun () ->
              for _ = 1 to 500 do
                Eio.Switch.run (fun sw ->
                    let c = client () sw in
                    ignore (get c "/small" : int);
                    total :=
                      !total + (Httpc_eio_ssl.stats c).Httpc.Client.opened;
                    Httpc_eio_ssl.close c)
              done;
              fun ~wall -> Printf.sprintf "%.0f handshakes/s" (500. /. wall));
          (* One client: its connections resume the session (ocaml-tls). *)
          Eio.Switch.run (fun sw ->
              let c = client () sw in
              measure
                ~opened:(fun () -> (Httpc_eio_ssl.stats c).Httpc.Client.opened)
                "500 new connections, one client"
                (fun () ->
                  for _ = 1 to 500 do
                    ignore (get c "/small" : int);
                    Httpc_eio_ssl.close c
                  done;
                  fun ~wall -> Printf.sprintf "%.0f handshakes/s" (500. /. wall))))
        [ ("ocaml-tls", ocaml_tls); ("OpenSSL", C.Runner_tls) ])
    [ ("HTTP/1.1", false); ("HTTP/2", true) ]
