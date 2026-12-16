(* Fuzzing httpc's proxy code, which does no I/O: the reader of a proxy's
   answer to CONNECT, the proxy URL's parser, and the NO_PROXY matcher. The
   first byte of an input chooses which, and where to cut it; the rest is
   the data. See README.md here. *)

module Proxy = Httpc.Proxy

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

let show = function
  | `More -> "more"
  | `Established -> "established"
  | `Refused s -> Printf.sprintf "refused %d" s
  | `Malformed m -> "malformed: " ^ m

(* The answer, given in [pieces] until the reader decides: the outcome,
   and how many bytes it had been given then. *)
let answer data pieces =
  let r = Proxy.reader () in
  let rec go given = function
    | [] -> (`More, given)
    | (off, len) :: rest -> (
        match Proxy.feed r (String.sub data off len) with
        | `More -> go (given + len) rest
        | outcome -> (outcome, given + len))
  in
  guard "feed" (fun () -> go 0 pieces)

(* Whole, in two pieces, and one byte at a time, the reader decides the
   same. A 2xx whose head ends where a piece ends is established, where
   the same bytes with more after them, at once, are not: the client stops
   reading at the head, and the bytes after it go to TLS. *)
let check_answer cut data =
  let n = String.length data in
  let cut = if n = 0 then 0 else cut mod (n + 1) in
  let reference, _ = answer data [ (0, n) ] in
  if Sys.getenv_opt "SHOW" <> None then print_endline (show reference);
  (match reference with
  | `Refused s when s < 0 || s > 999 -> abort "status %d" s
  | `More when n > Proxy.max_head -> abort "%d bytes, still more" n
  | _ -> ());
  List.iter
    (fun (name, pieces) ->
      let outcome, given = answer data pieces in
      let same =
        outcome = reference
        ||
        match (outcome, reference) with
        | `Established, `Malformed _ -> given < n
        | _ -> false
      in
      if not same then
        abort "%s: %s; at once: %s" name (show outcome) (show reference))
    [
      ("in two pieces", [ (0, cut); (cut, n - cut) ]);
      ("byte by byte", List.init n (fun i -> (i, 1)));
    ]

(* A line of the CONNECT request: no CR or LF in it, which would let the
   proxy's URL add headers. *)
let check_request req =
  let lines = String.split_on_char '\n' req in
  match List.rev lines with
  | "" :: "\r" :: rest ->
      List.iter
        (fun l ->
          let k = String.length l in
          if
            k = 0
            || l.[k - 1] <> '\r'
            || String.contains (String.sub l 0 (k - 1)) '\r'
          then abort "the CONNECT request has a bad line: %S" l)
        rest
  | _ -> abort "the CONNECT request does not end with an empty line: %S" req

(* The proxy's URL parses or gives an error, which does not quote the
   password; the CONNECT request built with it is well formed. *)
let check_url url =
  match guard "of_url" (fun () -> Proxy.of_url url) with
  | Ok p ->
      if Sys.getenv_opt "SHOW" <> None then
        Printf.printf "%s port %d%s\n" p.host p.port
          (if p.authorization = None then "" else ", credentials");
      if p.port < 0 || p.port > 65535 then abort "port %d" p.port;
      if p.host = "" then abort "an empty host";
      check_request
        (guard "connect_request" (fun () ->
             Proxy.connect_request p ~host:"example.com" ~port:443));
      check_request
        (guard "connect_request" (fun () ->
             Proxy.connect_request p ~host:"::1" ~port:8443))
  | Error m -> (
      if Sys.getenv_opt "SHOW" <> None then print_endline ("error: " ^ m);
      (* The same URL, with a marker for its user and password: the error
         that follows does not quote it. *)
      let start =
        match String.index_opt url '/' with
        | Some i
          when i > 0
               && url.[i - 1] = ':'
               && i + 1 < String.length url
               && url.[i + 1] = '/' ->
            i + 2
        | _ -> 0
      in
      match String.rindex_opt url '@' with
      | Some j when j >= start -> (
          let marker = "Zq9secret" in
          let url' =
            String.sub url 0 start ^ marker ^ ":" ^ marker
            ^ String.sub url j (String.length url - j)
          in
          match guard "of_url" (fun () -> Proxy.of_url url') with
          | Ok _ -> ()
          | Error m' ->
              let n = String.length m' and k = String.length marker in
              let rec at i =
                i + k <= n && (String.sub m' i k = marker || at (i + 1))
              in
              if at 0 then abort "the error quotes the credentials: %s" m')
      | _ -> ())

(* NO_PROXY: the list, a newline, then the host. Names match in any case,
   and IPv6 addresses' hexadecimal digits too: the answer does not change
   with the case of the host or of the list. *)
let check_no_proxy data =
  let list, host =
    match String.index_opt data '\n' with
    | Some i ->
        ( String.sub data 0 i,
          String.sub data (i + 1) (String.length data - i - 1) )
    | None -> (data, "example.com")
  in
  let ask list host = guard "no_proxy" (fun () -> Proxy.no_proxy list ~host) in
  let r = ask list host in
  if Sys.getenv_opt "SHOW" <> None then Printf.printf "%b\n" r;
  List.iter
    (fun (name, list, host) ->
      if ask list host <> r then abort "%s changes the answer" name)
    [
      ("an uppercase host", list, String.uppercase_ascii host);
      ("an uppercase list", String.uppercase_ascii list, host);
    ]

let check input =
  if input <> "" then
    let c = Char.code input.[0] in
    let data = String.sub input 1 (String.length input - 1) in
    match c mod 3 with
    | 0 -> check_answer (c / 3 * 257) data
    | 1 -> check_url data
    | _ -> check_no_proxy data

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
