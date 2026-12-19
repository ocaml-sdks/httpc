(* The file being replayed, if any. *)
let current = ref ""

(* AFL counts a crash when the process dies of a signal. *)
let abort () =
  if !current <> "" then prerr_endline ("in " ^ !current);
  flush stderr;
  Unix.kill (Unix.getpid ()) Sys.sigabrt;
  exit 3

(* h2's client, given the server's bytes after its SETTINGS frame, for a
   GET: no exception; every header it delivers is valid (RFC 9113 §8.2);
   and the same trace whether the bytes come at once, in two pieces cut
   where the input's first byte says, or one at a time. *)
open H2

let settings = "\x00\x00\x00\x04\x00\x00\x00\x00\x00"

(* RFC 9113 §8.2: a name of lowercase token characters, a value without
   NUL, CR or LF. *)
let valid_name n =
  n <> ""
  && String.for_all
       (function
         | 'a' .. 'z' | '0' .. '9' -> true
         | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^'
         | '_' | '`' | '|' | '~' ->
             true
         | _ -> false)
       n

let valid_value v =
  String.for_all (function '\000' | '\r' | '\n' -> false | _ -> true) v

let check_headers what hs =
  List.iter
    (fun (n, v) ->
      (* h2 keeps the response's pseudo-header among its headers. *)
      let name_ok = valid_name n || (what = "response" && n = ":status") in
      if not (name_ok && valid_value v) then (
        Printf.eprintf "%s: invalid header %S: %S\n" what n v;
        abort ()))
    (Headers.to_list hs)

let trace ~in_place ?(post_body = None) ?(max_write = max_int) pieces =
  let log = Buffer.create 256 in
  let add fmt = Printf.bprintf log (fmt ^^ "\n") in
  let error what = function
    | `Malformed_response m -> add "%s: malformed %s" what m
    | `Invalid_response_body_length _ -> add "%s: invalid body length" what
    | `Protocol_error (code, m) ->
        add "%s: protocol error %s %s" what (Error_code.to_string code) m
    | `Exn e -> add "%s: exn %s" what (Printexc.to_string e)
  in
  let t = Client_connection.create ~error_handler:(error "connection") () in
  let body_bytes = Buffer.create 64 in
  let schedule =
    if in_place then Body.Reader.schedule_read_in_place
    else Body.Reader.schedule_read
  in
  let response_handler (r : Response.t) body =
    check_headers "response" r.headers;
    add "response %d %s" (Status.to_code r.status)
      (String.concat "|"
         (List.map (fun (n, v) -> n ^ ":" ^ v) (Headers.to_list r.headers)));
    let rec go () =
      schedule body
        ~on_eof:(fun () ->
          if Sys.getenv_opt "STACK" <> None then
            Printexc.print_raw_backtrace stderr (Printexc.get_callstack 30);
          add "body %S" (Buffer.contents body_bytes))
        ~on_read:(fun bs ~off ~len ->
          Buffer.add_string body_bytes (Bigstringaf.substring bs ~off ~len);
          go ())
    in
    go ()
  in
  let trailers_handler hs =
    check_headers "trailers" hs;
    add "trailers %d" (List.length (Headers.to_list hs))
  in
  (match post_body with
  | None ->
      let req = Request.create ~scheme:"https" `GET "/" in
      let w =
        Client_connection.request t req ~flush_headers_immediately:true
          ~trailers_handler ~error_handler:(error "stream") ~response_handler
      in
      Body.Writer.close w
  | Some payload ->
      let req = Request.create ~scheme:"https" `POST "/" in
      let w =
        Client_connection.request_with_string t req payload
          ~flush_headers_immediately:true ~trailers_handler
          ~error_handler:(error "stream") ~response_handler
      in
      Body.Writer.close w);
  let pending = ref "" and pieces = ref pieces and eof = ref false in
  let rec loop n =
    if n < 100_000 then (
      let wrote =
        match Client_connection.next_write_operation t with
        | `Write iovecs ->
            let avail = IOVec.lengthv iovecs in
            let step = min max_write avail in
            Client_connection.report_write_result t (`Ok step);
            true
        | `Yield | `Close _ -> false
      in
      let op = Client_connection.next_read_operation t in
      if Sys.getenv_opt "OPS" <> None then
        prerr_endline
          (match op with
          | `Read ->
              Printf.sprintf "read (%d pieces left)" (List.length !pieces)
          | `Close -> "close"
          | `Yield -> "yield");
      match op with
      | `Read -> (
          match !pieces with
          | p :: rest ->
              pieces := rest;
              pending := !pending ^ p;
              let s = !pending in
              let bs = Bigstringaf.of_string s ~off:0 ~len:(String.length s) in
              let c =
                Client_connection.read t bs ~off:0 ~len:(String.length s)
              in
              pending := String.sub s c (String.length s - c);
              loop (n + 1)
          | [] ->
              if not !eof then (
                eof := true;
                let s = !pending in
                let bs =
                  Bigstringaf.of_string s ~off:0 ~len:(String.length s)
                in
                ignore
                  (Client_connection.read_eof t bs ~off:0 ~len:(String.length s));
                pending := "";
                loop (n + 1))
              else add "read after eof")
      | `Close -> add "close"
      | `Yield -> if wrote then loop (n + 1) else add "yield")
  in
  loop 0;
  Buffer.contents log

let payload_20k = String.make 20_000 'a'

let check input =
  if String.length input > 0 then (
    let wire = settings ^ String.sub input 1 (String.length input - 1) in
    let n = String.length wire in
    let b0 = Char.code input.[0] in
    let k = b0 * n / 256 in
    let two_pieces = [ String.sub wire 0 k; String.sub wire k (n - k) ] in
    let byte_pieces = List.init n (fun i -> String.make 1 wire.[i]) in
    let whole = trace ~in_place:false [ wire ] in
    if Sys.getenv_opt "SHOW" <> None then prerr_string whole;
    let two = trace ~in_place:false two_pieces in
    let bytes = trace ~in_place:false byte_pieces in
    let whole_ip = trace ~in_place:true [ wire ] in
    let two_ip = trace ~in_place:true two_pieces in
    let bytes_ip = trace ~in_place:true byte_pieces in
    if
      whole <> two || whole <> bytes || whole <> whole_ip || whole <> two_ip
      || whole <> bytes_ip
    then (
      prerr_string
        ("whole:\n" ^ whole ^ "two pieces:\n" ^ two ^ "bytes:\n" ^ bytes
       ^ "whole_ip:\n" ^ whole_ip ^ "two_ip:\n" ^ two_ip ^ "bytes_ip:\n"
       ^ bytes_ip);
      abort ());
    (* Exercise [request_with_string] (including >16 KiB multi-frame DATA
       splitting and [Serialize.Writer]'s reusable data buffer under partial
       writes interleaved with server frames). *)
    let payload =
      match b0 land 3 with
      | 0 -> ""
      | 1 -> "hello"
      | 2 -> String.make 16_384 'b'
      | _ -> payload_20k
    in
    ignore
      (trace ~in_place:true ~post_body:(Some payload) ~max_write:512 two_pieces))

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
