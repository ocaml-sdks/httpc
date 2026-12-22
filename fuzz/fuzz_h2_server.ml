(* The file being replayed, if any. *)
let current = ref ""

(* AFL counts a crash when the process dies of a signal. *)
let abort () =
  if !current <> "" then prerr_endline ("in " ^ !current);
  flush stderr;
  Unix.kill (Unix.getpid ()) Sys.sigabrt;
  exit 3

(* h2's server, given client bytes after the HTTP/2 connection preface and
   initial SETTINGS frame: no exception; every header delivered is valid
   (RFC 9113 §8.2); connection-window WINDOW_UPDATEs never exceed DATA
   received; and the same trace whether the bytes come at once, in two
   pieces cut where the input's first byte says, or one at a time. *)
open H2

let preface =
  "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n\x00\x00\x00\x04\x00\x00\x00\x00\x00"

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
      let name_ok =
        valid_name n
        || what = "request"
           && (n = ":method" || n = ":path" || n = ":scheme" || n = ":authority")
      in
      if not (name_ok && valid_value v) then (
        Printf.eprintf "%s: invalid header %S: %S\n" what n v;
        abort ()))
    (Headers.to_list hs)

(* Sum of connection-level (stream 0) WINDOW_UPDATE increments in written
   frames, skipping the server's initial preface SETTINGS if any. *)
let conn_window_updates_in s =
  let len = String.length s in
  let rec go off acc =
    if off + 9 > len then acc
    else
      let flen =
        (Char.code s.[off] lsl 16)
        lor (Char.code s.[off + 1] lsl 8)
        lor Char.code s.[off + 2]
      in
      if off + 9 + flen > len then acc
      else
        let typ = Char.code s.[off + 3] in
        let stream =
          Int32.logand (String.get_int32_be s (off + 5)) 0x7fffffffl
        in
        let acc =
          if typ = 8 && flen = 4 && stream = 0l then
            let inc =
              Int32.logand (String.get_int32_be s (off + 9)) 0x7fffffffl
            in
            Int64.add acc (Int64.of_int32 inc)
          else acc
        in
        go (off + 9 + flen) acc
  in
  go 0 0L

(* Total payload_length of DATA frames in client wire bytes after the
   24-byte preface. *)
let client_data_bytes wire =
  let len = String.length wire in
  let rec go off acc =
    if off + 9 > len then acc
    else
      let flen =
        (Char.code wire.[off] lsl 16)
        lor (Char.code wire.[off + 1] lsl 8)
        lor Char.code wire.[off + 2]
      in
      if off + 9 + flen > len then acc
      else
        let typ = Char.code wire.[off + 3] in
        let acc = if typ = 0 then Int64.add acc (Int64.of_int flen) else acc in
        go (off + 9 + flen) acc
  in
  go 24 0L

let large_body = String.make 90_000 'x'

let headers_size l =
  List.fold_left
    (fun n (name, v) -> n + String.length name + String.length v + 32)
    0 l

let trace ~initial_window ~interleave_writes ~in_place ?(max_write = max_int)
    ?(large = false) ?max_headers pieces =
  let log = Buffer.create 256 in
  let add fmt = Printf.bprintf log (fmt ^^ "\n") in
  let written = Buffer.create 256 in
  let error_handler ?request:_ err start_response =
    let label =
      match err with
      | `Bad_request -> "bad_request"
      | `Request_header_fields_too_large -> "request_header_fields_too_large"
      | `Internal_server_error -> "internal_server_error"
      | `Exn e -> "exn " ^ Printexc.to_string e
    in
    add "error %s" label;
    let body = start_response Headers.empty in
    Body.Writer.close body
  in
  let schedule =
    if in_place then Body.Reader.schedule_read_in_place
    else Body.Reader.schedule_read
  in
  let req_n = ref 0 in
  let request_handler reqd =
    incr req_n;
    let id = !req_n in
    let req = Reqd.request reqd in
    check_headers "request" req.headers;
    Option.iter
      (fun max ->
        if headers_size (Headers.to_list req.headers) > max then (
          prerr_endline "a request over max_header_list_size";
          abort ()))
      max_headers;
    add "req %d %s %s %s" id
      (Method.to_string req.meth)
      req.target
      (String.concat "|"
         (List.map (fun (n, v) -> n ^ ":" ^ v) (Headers.to_list req.headers)));
    let body = Reqd.request_body reqd in
    (* Exercise early-response-without-reading, large >80 KiB responses (to
       stress [Serialize.Writer]'s reusable [data_buf] and [Scheduler.write]
       budget cap), and reading the request body to EOF. *)
    if String.starts_with ~prefix:"/early" req.target then
      Reqd.respond_with_string reqd (Response.create `OK)
        (if large then large_body else "ok")
    else if String.starts_with ~prefix:"/empty" req.target then
      Reqd.respond_with_string reqd (Response.create `OK) ""
    else if String.starts_with ~prefix:"/large" req.target then
      Reqd.respond_with_string reqd (Response.create `OK) large_body
    else
      let buf = Buffer.create 64 in
      let rec go () =
        schedule body
          ~on_eof:(fun () ->
            add "body %d %S" id (Buffer.contents buf);
            try
              Reqd.respond_with_string reqd (Response.create `OK)
                (if large then large_body else "ok")
            with Failure _ -> ())
          ~on_read:(fun bs ~off ~len ->
            Buffer.add_string buf (Bigstringaf.substring bs ~off ~len);
            go ())
      in
      go ()
  in
  let config =
    {
      Config.default with
      initial_window_size = Int32.of_int initial_window;
      max_concurrent_streams = 16l;
      enable_server_push = false;
      max_header_list_size = max_headers;
    }
  in
  let t = Server_connection.create ~config ~error_handler request_handler in
  let take_iovecs iovecs limit =
    let rec go rem = function
      | [] -> ()
      | _ when rem <= 0 -> ()
      | { IOVec.buffer; off; len } :: rest ->
          let n = min rem len in
          Buffer.add_string written (Bigstringaf.substring buffer ~off ~len:n);
          go (rem - n) rest
    in
    go limit iovecs
  in
  let drain_one_write () =
    match Server_connection.next_write_operation t with
    | `Write iovecs ->
        let avail = IOVec.lengthv iovecs in
        let step = min max_write avail in
        take_iovecs iovecs step;
        Server_connection.report_write_result t (`Ok step);
        true
    | `Yield | `Close _ -> false
  in
  let rec drain_writes k =
    if k < 10_000 && drain_one_write () then drain_writes (k + 1)
  in
  let pending = ref "" and pieces = ref pieces and eof = ref false in
  let rec loop n =
    if n < 100_000 then
      let wrote = if interleave_writes then drain_one_write () else false in
      match Server_connection.next_read_operation t with
      | `Read -> (
          match !pieces with
          | p :: rest ->
              pieces := rest;
              pending := !pending ^ p;
              let s = !pending in
              let bs = Bigstringaf.of_string s ~off:0 ~len:(String.length s) in
              let c =
                Server_connection.read t bs ~off:0 ~len:(String.length s)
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
                  (Server_connection.read_eof t bs ~off:0 ~len:(String.length s));
                pending := "";
                loop (n + 1))
              else add "read after eof")
      | `Close ->
          drain_writes 0;
          add "close"
      | `Yield -> if wrote then loop (n + 1) else add "yield"
  in
  loop 0;
  drain_writes 0;
  (Buffer.contents log, Buffer.contents written)

let check_frames input =
  if String.length input > 0 then (
    let wire = preface ^ String.sub input 1 (String.length input - 1) in
    let n = String.length wire in
    let k = Char.code input.[0] * n / 256 in
    let initial_window = 65535 in
    let sent_data = client_data_bytes wire in
    let check_window written =
      let credited = conn_window_updates_in written in
      if credited > sent_data then (
        Printf.eprintf
          "connection window over-credited: credited=%Ld > data=%Ld\n" credited
          sent_data;
        abort ())
    in
    let pieces_two = [ String.sub wire 0 k; String.sub wire k (n - k) ] in
    let pieces_bytes = List.init n (fun i -> String.make 1 wire.[i]) in
    (* 1. Interleaved read+write runs: stress early responses, stream resets,
       and connection-window refunds across chunking boundaries. *)
    let _, w1 =
      trace ~initial_window ~interleave_writes:true ~in_place:false [ wire ]
    in
    check_window w1;
    let _, w2 =
      trace ~initial_window ~interleave_writes:true ~in_place:true pieces_two
    in
    check_window w2;
    let _, w3 =
      trace ~initial_window ~interleave_writes:true ~in_place:false pieces_bytes
    in
    check_window w3;
    (* 2. Partial-write + large-response pass: stress [Serialize.Writer]'s
       80 KiB reusable [data_buf], [Faraday.flush_with_reason], and
       [Scheduler.write] budget cap while client frames arrive interleaved. *)
    let _, w4 =
      trace ~initial_window ~interleave_writes:true ~in_place:true
        ~max_write:1024 ~large:true pieces_two
    in
    check_window w4;
    (* 3. Deterministic reader chunking-invariance & [schedule_read_in_place]
       equivalence check without writer-flush interleaving races. *)
    let whole, _ =
      trace ~initial_window ~interleave_writes:false ~in_place:false [ wire ]
    in
    if Sys.getenv_opt "SHOW" <> None then prerr_string whole;
    let two, _ =
      trace ~initial_window ~interleave_writes:false ~in_place:false pieces_two
    in
    let bytes, _ =
      trace ~initial_window ~interleave_writes:false ~in_place:false
        pieces_bytes
    in
    let whole_ip, _ =
      trace ~initial_window ~interleave_writes:false ~in_place:true [ wire ]
    in
    let two_ip, _ =
      trace ~initial_window ~interleave_writes:false ~in_place:true pieces_two
    in
    (* 4. The same with a limit that a few headers pass. *)
    let limited pieces =
      fst
        (trace ~initial_window ~interleave_writes:false ~in_place:false
           ~max_headers:200 pieces)
    in
    let l_whole = limited [ wire ] in
    let l_two = limited pieces_two and l_bytes = limited pieces_bytes in
    if l_whole <> l_two || l_whole <> l_bytes then (
      prerr_string
        ("limited headers, whole:\n" ^ l_whole ^ "two pieces:\n" ^ l_two
       ^ "bytes:\n" ^ l_bytes);
      abort ());
    if whole <> two || whole <> bytes || whole <> whole_ip || whole <> two_ip
    then (
      prerr_string
        ("whole:\n" ^ whole ^ "two pieces:\n" ^ two ^ "bytes:\n" ^ bytes
       ^ "whole_ip:\n" ^ whole_ip ^ "two_ip:\n" ^ two_ip);
      abort ()))

let frame ~typ ~flags ~stream payload =
  let b = Bytes.create 9 in
  Bytes.set_int32_be b 0 (Int32.of_int (String.length payload lsl 8));
  Bytes.set_uint8 b 3 typ;
  Bytes.set_uint8 b 4 flags;
  Bytes.set_int32_be b 5 (Int32.of_int stream);
  Bytes.to_string b ^ payload

(* The streams that the server ended, in the frames it wrote. *)
let ended_streams wire =
  let rec go off acc =
    if off + 9 > String.length wire then List.rev acc
    else
      let len = Int32.to_int (String.get_int32_be wire off) lsr 8 in
      let typ = Char.code wire.[off + 3] and flags = Char.code wire.[off + 4] in
      let stream = Int32.to_int (String.get_int32_be wire (off + 5)) in
      go
        (off + 9 + len)
        (if typ <= 1 && flags land 1 <> 0 then stream :: acc else acc)
  in
  go 0 []

(* A client that sends GOAWAY without an error still sends the request it
   has begun, and gets its response; a request it opens after that is not
   answered. The input is the request's body, in two pieces, and its first
   byte says where GOAWAY comes. *)
let check_goaway input =
  let n = min 16_000 (String.length input) in
  let k = Char.code input.[0] * n / 256 in
  let post ~stream ~flags =
    (* :method POST, :scheme http, :path / *)
    frame ~typ:1 ~flags:(4 lor flags) ~stream "\x83\x86\x84"
  in
  let goaway = frame ~typ:7 ~flags:0 ~stream:0 (String.make 8 '\000') in
  let first = frame ~typ:0 ~flags:0 ~stream:1 (String.sub input 0 k)
  and last = frame ~typ:0 ~flags:1 ~stream:1 (String.sub input k (n - k)) in
  let late = post ~stream:3 ~flags:1 in
  let wire =
    preface ^ post ~stream:1 ~flags:0
    ^
    if Char.code input.[0] land 1 = 0 then goaway ^ late ^ first ^ last
    else first ^ goaway ^ late ^ last
  in
  let cut = Char.code input.[n - 1] * String.length wire / 256 in
  let expected =
    Printf.sprintf "req 1 POST / :method:POST|:scheme:http|:path:/\nbody 1 %S\n"
      (String.sub input 0 n)
  in
  List.iter
    (fun pieces ->
      let log, written =
        trace ~initial_window:65535 ~interleave_writes:true ~in_place:false
          pieces
      in
      if
        (not (String.starts_with ~prefix:expected log))
        || ended_streams written <> [ 1 ]
      then (
        prerr_string ("after GOAWAY:\n" ^ log);
        abort ()))
    [
      [ wire ];
      [ String.sub wire 0 cut; String.sub wire cut (String.length wire - cut) ];
    ]

let check input =
  check_frames input;
  if input <> "" then check_goaway input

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
