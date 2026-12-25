(* The CA certificates that the drivers trust by default: the system's,
   as ca-certs finds them, and those of the directories in SSL_CERT_DIR,
   which OpenSSL reads and ca-certs does not. *)

(* The certificates of a PEM text, skipping those that x509 does not
   read, as ca-certs does: a trust store may hold one that an old or a new
   x509 refuses, and it should not cost the others. *)
let certificates pem =
  let begin_ = "-----BEGIN CERTIFICATE-----" in
  let end_ = "-----END CERTIFICATE-----" in
  let find sub from =
    let n = String.length pem and m = String.length sub in
    let rec matches i j =
      j = m || (pem.[i + j] = sub.[j] && matches i (j + 1))
    in
    let rec at i =
      if i + m > n then None else if matches i 0 then Some i else at (i + 1)
    in
    at from
  in
  let rec loop from acc =
    match find begin_ from with
    | None -> List.rev acc
    | Some b -> (
        match find end_ b with
        | None -> List.rev acc
        | Some e -> (
            (* If another BEGIN appears before END, the first BEGIN was
               unclosed; restart from the inner BEGIN so valid certs after it
               are not skipped. *)
            match find begin_ (b + String.length begin_) with
            | Some b' when b' < e -> loop b' acc
            | _ ->
                let stop = e + String.length end_ in
                let acc =
                  match
                    X509.Certificate.decode_pem (String.sub pem b (stop - b))
                  with
                  | Ok c -> c :: acc
                  | Error _ -> acc
                in
                loop stop acc))
  in
  loop 0 []

(* The files of a directory, in the order of their names. OpenSSL's
   hashed names (abcd1234.0) are often links to the same files under
   their own names: a certificate trusted twice is still one anchor. *)
let files dir =
  match Sys.readdir dir with
  | exception Sys_error _ -> []
  | names ->
      Array.sort String.compare names;
      Array.to_list names
      |> List.filter_map (fun name ->
          let path = Filename.concat dir name in
          match Sys.is_directory path with
          | false -> Some path
          | true | (exception Sys_error _) -> None)

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | s -> s
  | exception Sys_error _ -> ""

let ssl_cert_dirs () =
  match Sys.getenv_opt "SSL_CERT_DIR" with
  | None -> []
  | Some s ->
      String.split_on_char (if Sys.win32 then ';' else ':') s
      |> List.filter (fun d -> d <> "")

let dedup_certs cas =
  let seen = Hashtbl.create (List.length cas) in
  List.filter
    (fun c ->
      let der = X509.Certificate.encode_der c in
      if Hashtbl.mem seen der then false
      else (
        Hashtbl.add seen der ();
        true))
    cas

let authenticator ~trust_anchors ~now () =
  let dirs = ssl_cert_dirs () in
  let from_dirs =
    List.concat_map
      (fun d ->
        List.concat_map (fun path -> certificates (read path)) (files d))
      dirs
  in
  let store = trust_anchors () in
  let from_store =
    match store with Ok pem -> certificates pem | Error _ -> []
  in
  match (dedup_certs (from_store @ from_dirs), store) with
  | [], Error (`Msg m) when dirs = [] -> Error (`Msg m)
  | [], Error (`Msg m) ->
      Error
        (`Msg
           (Printf.sprintf "%s, and none in SSL_CERT_DIR (%s)" m
              (String.concat ", " dirs)))
  | [], Ok _ ->
      Error
        (`Msg
           (if dirs = [] then "no CA certificate in the system's store"
            else
              Printf.sprintf
                "no CA certificate in the system's store nor in SSL_CERT_DIR \
                 (%s)"
                (String.concat ", " dirs)))
  | cas, _ -> Ok (X509.Authenticator.chain_of_trust ~time:now cas)
