(* Fuzzing x509: the input is decoded as a certificate, in DER and in PEM,
   as DER certificates one after the other, and as a revocation list, a
   signing request and a key. What decodes is printed, encoded again and
   validated, as of the time of tls_fixed.ml, against its CA and against
   itself. See README.md here. *)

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

let show = Sys.getenv_opt "SHOW" <> None
let time = Tls_fixed.time
let host = Some Tls_fixed.host

(* What [decode] decodes from [encode]'s output decodes again. *)
let again name encode decode v =
  match guard (name ^ " encode_der") (fun () -> decode (encode v)) with
  | Ok _ -> ()
  | Error (`Msg m) -> abort "%s: its encoding does not decode: %s" name m

let validate name chain =
  let r =
    guard name (fun () ->
        X509.Validation.verify_chain_of_trust ~host ~time
          ~anchors:[ Tls_fixed.ca ] chain)
  in
  (* Only the start of the error: it may print a whole certificate. *)
  (if show then
     match r with
     | Ok _ -> Printf.printf "%s: valid\n" name
     | Error e ->
         let m = Fmt.to_to_string X509.Validation.pp_validation_error e in
         Printf.printf "%s: %s\n" name (List.hd (String.split_on_char '\n' m)));
  (* The last certificate as the anchor: its own signature is checked
     when it is the only one. *)
  let last = List.nth chain (List.length chain - 1) in
  ignore
    (guard (name ^ ", anchored at the last") (fun () ->
         X509.Validation.verify_chain_of_trust ~host:None ~time
           ~anchors:[ last ] chain));
  ignore
    (guard (name ^ ", build_paths") (fun () ->
         X509.Validation.build_paths (List.hd chain) (List.tl chain)))

let check_certificate c =
  let open X509.Certificate in
  guard "certificate" (fun () ->
      ignore (Fmt.to_to_string pp c);
      ignore (Fmt.to_to_string X509.Distinguished_name.pp (subject c));
      ignore (Fmt.to_to_string X509.Distinguished_name.pp (issuer c));
      ignore (Fmt.to_to_string X509.Extension.pp (extensions c));
      ignore (hostnames c);
      ignore (ips c);
      ignore (supports_hostname c Tls_fixed.host);
      ignore (supports_ip c (Ipaddr.V4 Ipaddr.V4.localhost));
      ignore (fingerprint `SHA256 c);
      ignore (validity c);
      ignore (signature_algorithm c);
      let key = public_key c in
      ignore (Fmt.to_to_string X509.Public_key.pp key);
      ignore (X509.Public_key.fingerprint key);
      ignore (X509.Validation.valid_ca ~time:Tls_fixed.now c));
  again "certificate" encode_der decode_der c;
  again "its key" X509.Public_key.encode_der X509.Public_key.decode_der
    (public_key c);
  validate "certificate" [ c ]

(* The DER values one after the other in [s], as long as their lengths
   hold. *)
let rec split s =
  let n = String.length s in
  if n < 2 then []
  else
    let b = Char.code s.[1] in
    let header, len =
      if b < 0x80 then (2, b)
      else
        let k = b land 0x7f in
        if k = 0 || k > 3 || n < 2 + k then (0, 0)
        else
          ( 2 + k,
            List.fold_left
              (fun l i -> (l lsl 8) lor Char.code s.[2 + i])
              0 (List.init k Fun.id) )
    in
    if header = 0 || header + len > n then []
    else
      String.sub s 0 (header + len)
      :: split (String.sub s (header + len) (n - header - len))

let check_chain name certs =
  List.iter check_certificate certs;
  if List.length certs > 1 then validate name certs

let check input =
  let decode s = guard "decode_der" (fun () -> X509.Certificate.decode_der s) in
  (match decode input with Ok c -> check_certificate c | Error _ -> ());
  (match split input with
  | _ :: _ :: _ as parts ->
      let decoded = List.map decode parts in
      if List.for_all Result.is_ok decoded then
        check_chain "chain" (List.map Result.get_ok decoded)
  | _ -> ());
  (match
     guard "decode_pem_multiple" (fun () ->
         X509.Certificate.decode_pem_multiple input)
   with
  | Ok certs -> check_chain "PEM chain" certs
  | Error _ -> ());
  let decoded name = if show then Printf.printf "%s: decoded\n" name in
  (match guard "CRL" (fun () -> X509.CRL.decode_der input) with
  | Ok crl ->
      decoded "CRL";
      guard "CRL" (fun () ->
          let ca = Tls_fixed.ca in
          ignore (X509.CRL.validate crl (X509.Certificate.public_key ca));
          ignore (X509.CRL.verify crl ~time:Tls_fixed.now ca);
          ignore (X509.CRL.is_revoked ~issuer:ca ~cert:ca [ crl ]);
          ignore (X509.CRL.revoked_certificates crl);
          ignore (X509.CRL.crl_number crl);
          ignore (Fmt.to_to_string X509.Extension.pp (X509.CRL.extensions crl)));
      again "CRL" X509.CRL.encode_der X509.CRL.decode_der crl
  | Error _ -> ());
  (match guard "CSR" (fun () -> X509.Signing_request.decode_der input) with
  | Ok csr ->
      decoded "CSR";
      guard "CSR" (fun () ->
          ignore (X509.Signing_request.hostnames csr);
          let info = X509.Signing_request.info csr in
          ignore (Fmt.to_to_string X509.Distinguished_name.pp info.subject);
          ignore (X509.Signing_request.signature_algorithm csr));
      again "CSR" X509.Signing_request.encode_der
        (fun s -> X509.Signing_request.decode_der s)
        csr
  | Error _ -> ());
  (match guard "public key" (fun () -> X509.Public_key.decode_der input) with
  | Ok k ->
      decoded "public key";
      again "public key" X509.Public_key.encode_der X509.Public_key.decode_der k
  | Error _ -> ());
  match guard "private key" (fun () -> X509.Private_key.decode_der input) with
  | Ok k ->
      decoded "private key";
      guard "private key" (fun () -> ignore (X509.Private_key.public k));
      again "private key" X509.Private_key.encode_der
        X509.Private_key.decode_der k
  | Error _ -> ()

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
