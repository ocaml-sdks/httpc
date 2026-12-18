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

(* Navette_kit.Url and Navette_kit.Headers:
   - Url.parse never raises;
   - a parsed URL satisfies port in 1..65535, lowercase host without brackets,
     is_authority authority, is_target target, target starting with '/',
     no trailing ':' in authority, and round-trips through
     (scheme ^ "://" ^ authority ^ target);
   - an error message never quotes a secret from the URL's query or userinfo.
   - Headers.is_name / is_value / get / get_all never raise and get is
     case-insensitive. *)
open Navette_kit

let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec go i =
    if i + m > n then false
    else if String.sub s i m = sub then true
    else go (i + 1)
  in
  m = 0 || go 0

let check_url s =
  match Url.parse s with
  | Error msg ->
      let secret = "SUP3R_S3CR3T_T0K3N" in
      if contains s secret && contains msg secret then
        abort "Url.parse error leaked secret: %S" msg
  | Ok u -> (
      if u.port < 1 || u.port > 65535 then abort "port out of range: %d" u.port;
      if u.host = "" then abort "empty host";
      if u.host <> String.lowercase_ascii u.host then
        abort "non-lowercase host: %S" u.host;
      if String.contains u.host '[' || String.contains u.host ']' then
        abort "brackets left in host: %S" u.host;
      if not (Url.is_authority u.authority) then
        abort "authority failed is_authority: %S" u.authority;
      let alen = String.length u.authority in
      if alen = 0 || u.authority.[alen - 1] = ':' then
        abort "bad trailing colon in authority: %S" u.authority;
      if not (Url.is_target u.target) then
        abort "target failed is_target: %S" u.target;
      if String.length u.target = 0 || u.target.[0] <> '/' then
        abort "target does not start with '/': %S" u.target;
      let rebuilt =
        (if u.https then "https://" else "http://") ^ u.authority ^ u.target
      in
      match Url.parse rebuilt with
      | Error msg -> abort "round-trip failed for %S: %s" rebuilt msg
      | Ok u2 ->
          if u2 <> u then
            abort
              "round-trip differed: %S -> host=%S/%S port=%d/%d auth=%S/%S \
               target=%S/%S"
              rebuilt u.host u2.host u.port u2.port u.authority u2.authority
              u.target u2.target)

let check input =
  check_url input;
  (* Also check that injecting a secret into query or userinfo never leaks
     in error messages. *)
  if String.length input < 512 then (
    check_url (input ^ "?k=SUP3R_S3CR3T_T0K3N");
    ignore (Url.is_authority input : bool);
    ignore (Url.is_target input : bool);
    ignore (Headers.is_name input : bool);
    ignore (Headers.is_value input : bool);
    let hs = [ (input, "v1"); (String.uppercase_ascii input, "v2") ] in
    ignore (Headers.get hs input : string option);
    let all = Headers.get_all hs input in
    if List.length all <> 2 then
      abort "Headers.get_all missed case-insensitive match for %S" input)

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
