(* Fuzzing ocaml-tls's client (Tls.Engine), with its default suites and
   versions, for example.test, offering h2 and http/1.1, and trusting the
   CA of tls_fixed.ml. Its random bytes come from a fixed seed, so its
   hello is the same on every run, and the corpus holds what servers
   answered to it. The input's first byte says where to cut the rest in
   two, and its second byte the size of the pieces of a third run; the
   rest is what the server sends. See README.md here. *)

(* The file being replayed, if any. *)
let current = ref ""

(* AFL counts a crash when the process dies of a signal. *)
let abort fmt =
  Printf.ksprintf
    (fun m ->
      prerr_endline m;
      if !current <> "" then prerr_endline ("in " ^ !current);
      flush stderr;
      Unix.kill (Unix.getpid ()) Sys.sigabrt;
      exit 3)
    fmt

(* The input being checked. *)
let input = ref ""

(* An exception is a crash, but for a known bug (tls_fixed.ml), which
   ends the check of the input. *)
let guard name f =
  try f () with
  | e when Tls_fixed.known_bug !input e -> raise Tls_fixed.Known_bug
  | e -> abort "%s: exception %s" name (Printexc.to_string e)

type outcome = {
  failure : string option;
  established : bool;
  eof : bool;
  data : string;
  sent : string;  (** What the client sends, its hello first. *)
}

let show o =
  Printf.sprintf "%s, %d bytes of data, %d bytes sent%s"
    (match o.failure with
    | Some f -> "failure: " ^ List.hd (String.split_on_char '\n' f)
    | None -> if o.established then "established" else "handshaking")
    (String.length o.data) (String.length o.sent)
    (if o.eof then ", end of file" else "")

(* Once established, the session is with the server that the CA vouches
   for: its chain verifies, for example.test, up to the CA. The version,
   the suite and the protocol are among those offered. *)
let check_session st =
  match Tls.Engine.epoch st with
  | Error () -> abort "established, without an epoch"
  | Ok e -> (
      let ca = X509.Certificate.encode_der Tls_fixed.ca in
      (match e.trust_anchor with
      | Some a when X509.Certificate.encode_der a = ca -> ()
      | _ -> abort "established, without the CA as anchor");
      (match
         X509.Validation.verify_chain_of_trust ~host:(Some Tls_fixed.host)
           ~time:Tls_fixed.time ~anchors:[ Tls_fixed.ca ]
           e.peer_certificate_chain
       with
      | Ok _ -> ()
      | Error err ->
          abort "established with a chain that does not verify: %s"
            (Fmt.to_to_string X509.Validation.pp_validation_error err));
      if
        not
          (List.mem e.protocol_version [ `TLS_1_2; `TLS_1_3 ]
          && List.mem e.ciphersuite
               (Tls.Config.of_client Tls_fixed.client_config).ciphers)
      then abort "established with a version or a suite not offered";
      match e.alpn_protocol with
      | None | Some ("h2" | "http/1.1") -> ()
      | Some p -> abort "established with protocol %S, not offered" p)

(* A client, from the same random bytes, given [pieces] in turn until it
   fails or the server closes. Once established, it sends a request and
   closes, which encrypts. *)
let run pieces =
  Tls_fixed.reset_rng ();
  let st, hello =
    guard "client" (fun () -> Tls.Engine.client Tls_fixed.client_config)
  in
  let data = Buffer.create 64 and sent = Buffer.create 1024 in
  Buffer.add_string sent hello;
  let add b = Option.iter (Buffer.add_string b) in
  let finish ?failure ?(eof = false) st =
    let established =
      failure = None && not (Tls.Engine.handshake_in_progress st)
    in
    if established then (
      check_session st;
      (match
         guard "send" (fun () ->
             Tls.Engine.send_application_data st [ "GET / HTTP/1.1\r\n\r\n" ])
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

(* The pieces of [s], [size] bytes each. *)
let pieces size s =
  let n = String.length s in
  List.init
    ((n + size - 1) / size)
    (fun i -> String.sub s (i * size) (min size (n - (i * size))))

(* At once, in two, and in pieces, the client fails, or does not fail and
   gives and sends the same bytes. Which failure may differ: the engine
   reads the headers of all the records of a piece before it handles any,
   so that a bad header can come before a bad record in one piece and
   after it in pieces. What the client got before it failed is not
   compared either: a failure drops what came in the same piece. Given in
   pieces, the client stops reading once the server closes, before bytes
   that would fail if they came with the close. *)
let check input =
  if String.length input >= 2 then (
    let data = String.sub input 2 (String.length input - 2) in
    let n = String.length data in
    let cut = Char.code input.[0] * 257 mod (n + 1) in
    let size = Char.code input.[1] + 1 in
    let reference = run [ data ] in
    if Sys.getenv_opt "SHOW" <> None then print_endline (show reference);
    List.iter
      (fun (name, pieces) ->
        let o = run (List.filter (fun p -> p <> "") pieces) in
        let same =
          match (reference.failure, o.failure) with
          | Some _, Some _ -> true
          | None, None -> reference = o
          | Some _, None -> o.eof
          | _ -> false
        in
        if not same then
          abort "%s: %s; at once: %s" name (show o) (show reference))
      [
        ("in two", [ String.sub data 0 cut; String.sub data cut (n - cut) ]);
        (Printf.sprintf "in pieces of %d" size, pieces size data);
      ])

let check_input s =
  input := s;
  try check s with
  | Tls_fixed.Known_bug ->
      if Sys.getenv_opt "SHOW" <> None then print_endline "known bug"
  | e -> abort "exception %s" (Printexc.to_string e)

(* Without arguments, as AFL runs it: the input on stdin. With
   arguments, files or directories of files, each checked in turn, which
   replays a corpus. *)
let () =
  match List.tl (Array.to_list Sys.argv) with
  | [] -> check_input (In_channel.input_all stdin)
  | paths ->
      let files p =
        if Sys.is_directory p then
          List.map (Filename.concat p)
            (List.sort compare (Array.to_list (Sys.readdir p)))
        else [ p ]
      in
      List.iter
        (fun f ->
          current := f;
          check_input (In_channel.with_open_bin f In_channel.input_all))
        (List.concat_map files paths)
