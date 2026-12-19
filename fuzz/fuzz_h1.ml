(* The file being replayed, if any. *)
let current = ref ""

(* AFL counts a crash when the process dies of a signal. *)
let abort () =
  if !current <> "" then prerr_endline ("in " ^ !current);
  flush stderr;
  Unix.kill (Unix.getpid ()) Sys.sigabrt;
  exit 3

(* httpun's client, given the bytes of a GET's (or POST's) response: no
   exception, the same trace whether the bytes come at once, in two pieces
   cut where the input's first byte says, or one at a time, and the same
   trace with [Body.Reader.schedule_read] as with [schedule_read_in_place].
   Also exercises [Client_connection.request_with_string]. *)
open Httpun

let trace ~in_place ~with_string pieces =
  let log = Buffer.create 256 in
  let add fmt = Printf.bprintf log (fmt ^^ "\n") in
  let t = Client_connection.create () in
  let body_bytes = Buffer.create 64 in
  let req =
    if with_string then
      Request.create
        ~headers:(Headers.of_list [ ("host", "x"); ("content-length", "5") ])
        `POST "/"
    else Request.create ~headers:(Headers.of_list [ ("host", "x") ]) `GET "/"
  in
  let error = function
    | `Malformed_response m -> add "malformed %s" m
    | `Invalid_response_body_length _ -> add "invalid body length"
    | `Exn e -> add "exn %s" (Printexc.to_string e)
  in
  let schedule =
    if in_place then Body.Reader.schedule_read_in_place
    else Body.Reader.schedule_read
  in
  let response_handler (r : Response.t) body =
    add "response %d %s" (Status.to_code r.status)
      (String.concat "|"
         (List.map (fun (n, v) -> n ^ ":" ^ v) (Headers.to_list r.headers)));
    let rec go () =
      schedule body
        ~on_eof:(fun () -> add "body %S" (Buffer.contents body_bytes))
        ~on_read:(fun bs ~off ~len ->
          Buffer.add_string body_bytes (Bigstringaf.substring bs ~off ~len);
          go ())
    in
    go ()
  in
  (if with_string then
     Client_connection.request_with_string t req "hello"
       ~flush_headers_immediately:true ~error_handler:error ~response_handler
   else
     let w =
       Client_connection.request t req ~flush_headers_immediately:true
         ~error_handler:error ~response_handler
     in
     Body.Writer.close w);
  let pending = ref "" and pieces = ref pieces and eof = ref false in
  let rec loop n =
    if n < 100_000 then
      let wrote =
        match Client_connection.next_write_operation t with
        | `Write iovecs ->
            Client_connection.report_write_result t (`Ok (IOVec.lengthv iovecs));
            true
        | `Yield | `Close _ -> false
      in
      match Client_connection.next_read_operation t with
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
      | `Yield -> if wrote then loop (n + 1) else add "yield"
  in
  loop 0;
  Buffer.contents log

let check input =
  if String.length input > 0 then (
    let wire = String.sub input 1 (String.length input - 1) in
    let n = String.length wire in
    let k = Char.code input.[0] * n / 256 in
    let two_pieces = [ String.sub wire 0 k; String.sub wire k (n - k) ] in
    let byte_pieces = List.init n (fun i -> String.make 1 wire.[i]) in
    let whole = trace ~in_place:false ~with_string:false [ wire ] in
    if Sys.getenv_opt "SHOW" <> None then prerr_string whole;
    let two = trace ~in_place:false ~with_string:false two_pieces in
    let bytes = trace ~in_place:false ~with_string:false byte_pieces in
    let whole_ip = trace ~in_place:true ~with_string:false [ wire ] in
    let two_ip = trace ~in_place:true ~with_string:false two_pieces in
    let bytes_ip = trace ~in_place:true ~with_string:false byte_pieces in
    if
      whole <> two || whole <> bytes || whole <> whole_ip || whole <> two_ip
      || whole <> bytes_ip
    then (
      prerr_string
        ("whole:\n" ^ whole ^ "two pieces:\n" ^ two ^ "bytes:\n" ^ bytes
       ^ "whole_ip:\n" ^ whole_ip ^ "two_ip:\n" ^ two_ip ^ "bytes_ip:\n"
       ^ bytes_ip);
      abort ());
    let ws_whole = trace ~in_place:true ~with_string:true [ wire ] in
    let ws_two = trace ~in_place:false ~with_string:true two_pieces in
    if ws_whole <> ws_two then (
      prerr_string
        ("request_with_string whole:\n" ^ ws_whole ^ "two:\n" ^ ws_two);
      abort ()))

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
