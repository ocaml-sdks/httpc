(* Fuzzing ocaml-tls's parsers (Tls.Reader), which fuzz_tls_client cannot
   reach past TLS 1.3's ServerHello: what follows is encrypted. The
   input's first byte chooses what the rest is: records, as they come from
   the network; one handshake message; or the payload of a message, given
   to each parser of payloads. See README.md here. *)

module R = Tls.Reader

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

let guard name f =
  try f () with e -> abort "%s: exception %s" name (Printexc.to_string e)

let show = Sys.getenv_opt "SHOW" <> None

(* A parser's result is dropped: what matters is that it returns. *)
let parse name f x = ignore (guard name (fun () -> f x))

(* A ServerKeyExchange: the parameters, then their signature, in TLS 1.2
   and before. *)
let key_exchange p =
  let signed rest =
    parse "parse_digitally_signed" R.parse_digitally_signed rest;
    parse "parse_digitally_signed_1_2" R.parse_digitally_signed_1_2 rest
  in
  (match guard "parse_dh_parameters" (fun () -> R.parse_dh_parameters p) with
  | Ok (_, _, rest) -> signed rest
  | Error _ -> ());
  match guard "parse_ec_parameters" (fun () -> R.parse_ec_parameters p) with
  | Ok (_, _, _, rest) -> signed rest
  | Error _ -> ()

let certificate_request p =
  parse "parse_certificate_request" R.parse_certificate_request p;
  parse "parse_certificate_request_1_2" R.parse_certificate_request_1_2 p;
  parse "parse_certificate_request_1_3" R.parse_certificate_request_1_3 p

let certificates p =
  parse "parse_certificates" R.parse_certificates p;
  parse "parse_certificates_1_3" R.parse_certificates_1_3 p

(* Every parser of payloads. *)
let payload p =
  key_exchange p;
  certificate_request p;
  certificates p;
  parse "parse_digitally_signed" R.parse_digitally_signed p;
  parse "parse_digitally_signed_1_2" R.parse_digitally_signed_1_2 p;
  parse "parse_client_dh_key_exchange" R.parse_client_dh_key_exchange p;
  parse "parse_client_ec_key_exchange" R.parse_client_ec_key_exchange p;
  parse "parse_alert" R.parse_alert p;
  parse "parse_change_cipher_spec" R.parse_change_cipher_spec p;
  parse "parse_version" R.parse_version p;
  parse "parse_any_version" R.parse_any_version p

(* A handshake message, and its payload given to the parsers that the
   engine gives it to, and the checks of hellos that it makes. *)
let handshake m =
  match guard "parse_handshake" (fun () -> R.parse_handshake m) with
  | Error (`Decode e) -> if show then Printf.printf "handshake: %s\n" e
  | Ok h -> (
      if show then
        Printf.printf "handshake: %s\n"
          (Fmt.to_to_string Tls.Core.pp_handshake h);
      match h with
      | ClientHello ch ->
          List.iter
            (fun v ->
              ignore
                (guard "client_hello_valid" (fun () ->
                     Tls.Handshake_common.client_hello_valid v ch)))
            [ `TLS_1_2; `TLS_1_3 ]
      | ServerHello sh ->
          ignore
            (guard "server_hello_valid" (fun () ->
                 Tls.Handshake_common.server_hello_valid sh))
      | Certificate p -> certificates p
      | ServerKeyExchange p -> key_exchange p
      | CertificateRequest p -> certificate_request p
      | CertificateVerify p ->
          parse "parse_digitally_signed" R.parse_digitally_signed p;
          parse "parse_digitally_signed_1_2" R.parse_digitally_signed_1_2 p
      | ClientKeyExchange p ->
          parse "parse_client_dh_key_exchange" R.parse_client_dh_key_exchange p;
          parse "parse_client_ec_key_exchange" R.parse_client_ec_key_exchange p
      | _ -> ())

(* Records, as the engine reads them: handshake messages may span
   records, and a record may hold several. *)
let records s =
  let n = String.length s in
  let rec messages buf off =
    match
      guard "parse_handshake_frame" (fun () -> R.parse_handshake_frame buf off)
    with
    | Some m, off' ->
        if
          off' <> off + String.length m
          || String.length m < 4
          || off' > String.length buf
        then
          abort "parse_handshake_frame: a frame of %d bytes from %d to %d"
            (String.length m) off off';
        handshake m;
        messages buf off'
    | None, off' ->
        if off' <> off then abort "parse_handshake_frame: no frame, yet moved";
        String.sub buf off (String.length buf - off)
  in
  let rec go off pending =
    match guard "parse_record" (fun () -> R.parse_record s off) with
    | Ok (`Record (({ Tls.Core.content_type; _ }, payload), off')) ->
        if off' <= off || off' > n then
          abort "parse_record: from %d to %d of %d" off off' n;
        let pending =
          match content_type with
          | Tls.Packet.HANDSHAKE -> messages (pending ^ payload) 0
          | ALERT ->
              parse "parse_alert" R.parse_alert payload;
              pending
          | CHANGE_CIPHER_SPEC ->
              parse "parse_change_cipher_spec" R.parse_change_cipher_spec
                payload;
              pending
          | _ -> pending
        in
        go off' pending
    | Ok (`Fragment _) | Error _ -> ()
  in
  go 0 ""

let check input =
  if input <> "" then
    let data = String.sub input 1 (String.length input - 1) in
    match Char.code input.[0] mod 3 with
    | 0 -> records data
    | 1 -> handshake data
    | _ -> payload data

(* Without arguments, as AFL runs it: the input on stdin. With
   arguments, files or directories of files, each checked in turn, which
   replays a corpus. *)
let () =
  match List.tl (Array.to_list Sys.argv) with
  | [] -> check (In_channel.input_all stdin)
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
          check (In_channel.with_open_bin f In_channel.input_all))
        (List.concat_map files paths)
