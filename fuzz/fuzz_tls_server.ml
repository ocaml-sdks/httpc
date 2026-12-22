(* Fuzzing ocaml-tls's server (Tls.Engine.server) together with
   Httpd.Server.ticket_cache.

   Byte 0 selects the server mode (mod 4):
   - 0: TLS 1.2 + 1.3, Ed25519 cert, ALPN ["h2"; "http/1.1"], ticket_cache
   - 1: TLS 1.2 + 1.3, RSA cert, ALPN ["h2"; "http/1.1"], ticket_cache
   - 2: TLS 1.2 + 1.3, Ed25519 cert, client cert auth (CA of tls_fixed.ml)
   - 3: TLS 1.3 only, P256 cert, two sequential connections sharing one
        Httpd.Server.ticket_cache (input split on "\xfe\xfd") to exercise
        PSK ticket issuance, lookup, and resumption.

   Byte 1 selects the split point for the two-piece chunking invariance run;
   byte 2 selects the chunk size for the small-pieces run.

   Invariants:
   - No exception escapes (except [Tls_fixed.known_bug] for ocaml-x509#202).
   - Once established, version, ciphersuite, ALPN, and (in mode 2) any peer
     certificate chain satisfy the server's configuration; sending data and
     close_notify succeeds.
   - Whole, two-piece, and chunked delivery yield the same outcome. *)

let current = Fuzz_main.current

let abort fmt =
  Printf.ksprintf
    (fun m ->
      prerr_endline m;
      if !current <> "" then prerr_endline ("in " ^ !current);
      flush stderr;
      Unix.kill (Unix.getpid ()) Sys.sigabrt;
      exit 3)
    fmt

let input = ref ""

let guard name f =
  try f () with
  | e when Tls_fixed.known_bug !input e -> raise Tls_fixed.Known_bug
  | e -> abort "%s: exception %s" name (Printexc.to_string e)

type outcome = {
  failure : string option;
  established : bool;
  eof : bool;
  data : string;
  sent : string;
}

let show o =
  Printf.sprintf "%s, %d bytes of data, %d bytes sent%s"
    (match o.failure with
    | Some f -> "failure: " ^ List.hd (String.split_on_char '\n' f)
    | None -> if o.established then "established" else "handshaking")
    (String.length o.data) (String.length o.sent)
    (if o.eof then ", end of file" else "")

let check_session ~mode ~config st =
  match Tls.Engine.epoch st with
  | Error () -> abort "established, without an epoch"
  | Ok e -> (
      let allowed_versions =
        if mode = 3 then [ `TLS_1_3 ] else [ `TLS_1_2; `TLS_1_3 ]
      in
      if not (List.mem e.protocol_version allowed_versions) then
        abort "established with disallowed protocol version";
      if not (List.mem e.ciphersuite (Tls.Config.of_server config).ciphers) then
        abort "established with ciphersuite not offered";
      (match e.alpn_protocol with
      | None | Some ("h2" | "http/1.1") -> ()
      | Some p -> abort "established with unexpected ALPN %S" p);
      if mode = 2 && e.peer_certificate_chain <> [] then
        match
          X509.Validation.verify_chain_of_trust ~host:None ~time:Tls_fixed.time
            ~anchors:[ Tls_fixed.ca ] e.peer_certificate_chain
        with
        | Ok _ -> ()
        | Error err ->
            abort "established with unverified client cert chain: %s"
              (Fmt.to_to_string X509.Validation.pp_validation_error err))

let response = "HTTP/1.1 200 OK\r\ncontent-length: 2\r\n\r\nhi"

let run_one ~mode ~config pieces =
  let st = guard "server" (fun () -> Tls.Engine.server config) in
  let data = Buffer.create 64 and sent = Buffer.create 1024 in
  let add b = Option.iter (Buffer.add_string b) in
  let finish ?failure ?(eof = false) st =
    let established =
      failure = None && not (Tls.Engine.handshake_in_progress st)
    in
    if established then (
      check_session ~mode ~config st;
      (match
         guard "send" (fun () ->
             Tls.Engine.send_application_data st [ response ])
       with
      | Some (_, out) -> Buffer.add_string sent out
      | None -> abort "established, but sending fails");
      let _, out = guard "close" (fun () -> Tls.Engine.send_close_notify st) in
      Buffer.add_string sent out);
    {
      failure;
      established;
      eof;
      data = Buffer.contents data;
      sent = Buffer.contents sent;
    }
  in
  let rec go st = function
    | [] -> finish st
    | piece :: rest -> (
        match guard "handle_tls" (fun () -> Tls.Engine.handle_tls st piece) with
        | Ok (st, eof, `Response r, `Data d) ->
            add sent r;
            add data d;
            if eof = Some `Eof then finish ~eof:true st else go st rest
        | Error (f, `Response r) ->
            Buffer.add_string sent r;
            finish ~failure:(Tls.Engine.string_of_failure f) st)
  in
  go st pieces

let pieces size s =
  let n = String.length s in
  List.init
    ((n + size - 1) / size)
    (fun i -> String.sub s (i * size) (min size (n - (i * size))))

let split_once s sep =
  let n = String.length s and m = String.length sep in
  let rec find i =
    if i + m > n then (s, "")
    else if String.sub s i m = sep then
      (String.sub s 0 i, String.sub s (i + m) (n - i - m))
    else find (i + 1)
  in
  find 0

let same_outcome reference o =
  match (reference.failure, o.failure) with
  | Some _, Some _ -> true
  | None, None -> reference = o
  | Some _, None -> o.eof
  | _ -> false

let base_time = Ptime.to_float_s Tls_fixed.now

let run_mode ~mode ~cut ~size data =
  let make_cache clock =
    Httpd.Server.ticket_cache ~max_tickets:4 ~lifetime:300l
      ~now:(fun () -> !clock)
      ()
  in
  if mode <> 3 then (
    let run_with ps =
      Tls_fixed.reset_server_rng ();
      let clock = ref base_time in
      let config =
        Tls_fixed.server_config ~ticket_cache:(make_cache clock) mode
      in
      run_one ~mode ~config (List.filter (fun p -> p <> "") ps)
    in
    let n = String.length data in
    let reference = run_with [ data ] in
    if Sys.getenv_opt "SHOW" <> None then print_endline (show reference);
    List.iter
      (fun (name, ps) ->
        let o = run_with ps in
        if not (same_outcome reference o) then
          abort "%s: %s; at once: %s" name (show o) (show reference))
      [
        ("in two", [ String.sub data 0 cut; String.sub data cut (n - cut) ]);
        (Printf.sprintf "in pieces of %d" size, pieces size data);
      ])
  else
    (* Mode 3: two sequential connections sharing one ticket_cache. *)
    let c1, c2 = split_once data "\xfe\xfd" in
    let run_pair ps1 ps2 =
      Tls_fixed.reset_server_rng ();
      let clock = ref base_time in
      let config = Tls_fixed.server_config ~ticket_cache:(make_cache clock) 3 in
      let o1 = run_one ~mode:3 ~config (List.filter (fun p -> p <> "") ps1) in
      clock := !clock +. 10.;
      Tls_fixed.reset_server_rng2 ();
      let o2 = run_one ~mode:3 ~config (List.filter (fun p -> p <> "") ps2) in
      (o1, o2)
    in
    let n1 = String.length c1 and n2 = String.length c2 in
    let cut1 = if n1 = 0 then 0 else cut mod (n1 + 1) in
    let cut2 = if n2 = 0 then 0 else cut mod (n2 + 1) in
    let r1, r2 = run_pair [ c1 ] [ c2 ] in
    if Sys.getenv_opt "SHOW" <> None then
      Printf.printf "conn1: %s | conn2: %s\n" (show r1) (show r2);
    let check_pair name ps1 ps2 =
      let o1, o2 = run_pair ps1 ps2 in
      if not (same_outcome r1 o1) then
        abort "conn1 %s: %s; at once: %s" name (show o1) (show r1);
      (* A first connection that fails may have given a ticket before, or not:
         the engine reads the headers of all the records it is given before it
         handles any. The second one then resumes a session, or cannot. *)
      if r1.failure = None && o1.failure = None && not (same_outcome r2 o2) then
        abort "conn2 %s: %s; at once: %s" name (show o2) (show r2)
    in
    check_pair "in two"
      [ String.sub c1 0 cut1; String.sub c1 cut1 (n1 - cut1) ]
      [ String.sub c2 0 cut2; String.sub c2 cut2 (n2 - cut2) ];
    check_pair
      (Printf.sprintf "in pieces of %d" size)
      (pieces size c1) (pieces size c2)

let check s =
  if String.length s >= 3 then
    let mode = Char.code s.[0] land 3 in
    let data = String.sub s 3 (String.length s - 3) in
    let n = String.length data in
    let cut = Char.code s.[1] * 257 mod (n + 1) in
    let size = Char.code s.[2] + 1 in
    run_mode ~mode ~cut ~size data

let check_input s =
  input := s;
  try check s with
  | Tls_fixed.Known_bug ->
      if Sys.getenv_opt "SHOW" <> None then print_endline "known bug"
  | e -> abort "exception %s" (Printexc.to_string e)

(* The certificates are made before the first input, not by it: AFL would see
   that input run code that no other does. *)
let () =
  Tls_fixed.reset_server_rng ();
  ignore (Lazy.force Tls_fixed.server_materials);
  Fuzz_main.run check_input
