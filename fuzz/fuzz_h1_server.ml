(* The file being replayed, if any. *)
let current = ref ""

(* AFL counts a crash when the process dies of a signal. *)
let abort () =
  if !current <> "" then prerr_endline ("in " ^ !current);
  flush stderr;
  Unix.kill (Unix.getpid ()) Sys.sigabrt;
  exit 3

(* httpun's server, given raw client bytes: no exception, the same trace
   whether the bytes come at once, in two pieces cut where the input's first
   byte says, or one at a time, and the same trace with [schedule_read] as
   with [schedule_read_in_place] (exercising the [Fixed_body] fast path), and
   with [stop_between_requests], where a read takes one request at most. *)
open Httpun

(* [on_head] is given the number of bytes fed when a request comes, and
   [on_read] what each read took: from where, to where. *)
let trace ?(stop = false) ?(on_head = ignore) ?(on_read = fun _ _ -> ())
    ~in_place pieces =
  let log = Buffer.create 256 in
  let add fmt = Printf.bprintf log (fmt ^^ "\n") in
  let error_handler ?request:_ err start_response =
    let label =
      match err with
      | `Bad_request -> "bad_request"
      | `Bad_gateway -> "bad_gateway"
      | `Internal_server_error -> "internal_server_error"
      | `Exn e -> "exn " ^ Printexc.to_string e
    in
    add "error %s" label;
    let body = start_response (Headers.of_list [ ("content-length", "0") ]) in
    Body.Writer.close body
  in
  let schedule =
    if in_place then Body.Reader.schedule_read_in_place
    else Body.Reader.schedule_read
  in
  let req_n = ref 0 and fed = ref 0 in
  let request_handler reqd =
    incr req_n;
    let id = !req_n in
    on_head !fed;
    let req = Reqd.request reqd in
    add "req %d %s %s %s" id
      (Method.to_string req.meth)
      req.target
      (String.concat "|"
         (List.map (fun (n, v) -> n ^ ":" ^ v) (Headers.to_list req.headers)));
    let body = Reqd.request_body reqd in
    let buf = Buffer.create 64 in
    if String.starts_with ~prefix:"/early" req.target then
      Reqd.respond_with_string reqd
        (Response.create
           ~headers:(Headers.of_list [ ("content-length", "2") ])
           `OK)
        "ok"
    else
      let rec go () =
        schedule body
          ~on_eof:(fun () ->
            let trailers = Headers.to_list (Body.Reader.trailers body) in
            add "body %d %S trailers %d" id (Buffer.contents buf)
              (List.length trailers);
            let resp_body = if req.meth = `HEAD then "" else "ok" in
            try
              Reqd.respond_with_string reqd
                (Response.create
                   ~headers:
                     (Headers.of_list
                        [
                          ( "content-length",
                            string_of_int (String.length resp_body) );
                        ])
                   `OK)
                resp_body
            with Failure _ -> ())
          ~on_read:(fun bs ~off ~len ->
            Buffer.add_string buf (Bigstringaf.substring bs ~off ~len);
            go ())
      in
      go ()
  in
  let config = { Config.default with stop_between_requests = stop } in
  let t = Server_connection.create ~config ~error_handler request_handler in
  let pending = ref "" and pieces = ref pieces and eof = ref false in
  let rec loop n =
    if n < 100_000 then
      let wrote =
        match Server_connection.next_write_operation t with
        | `Write iovecs ->
            Server_connection.report_write_result t (`Ok (IOVec.lengthv iovecs));
            true
        | `Yield | `Close _ -> false
      in
      match Server_connection.next_read_operation t with
      | `Read -> (
          match !pieces with
          | p :: rest ->
              pieces := rest;
              pending := !pending ^ p;
              let s = !pending in
              let bs = Bigstringaf.of_string s ~off:0 ~len:(String.length s) in
              fed := !fed + String.length p;
              let c =
                Server_connection.read t bs ~off:0 ~len:(String.length s)
              in
              let start = !fed - String.length s in
              on_read start (start + c);
              pending := String.sub s c (String.length s - c);
              (* It may have stopped at the end of a request: the rest is
                 given again. *)
              if stop && c > 0 && !pending <> "" then pieces := "" :: !pieces;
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
    let whole = trace ~in_place:false [ wire ] in
    if Sys.getenv_opt "SHOW" <> None then prerr_string whole;
    let two = trace ~in_place:false two_pieces in
    let heads = ref [] in
    let bytes =
      trace ~on_head:(fun n -> heads := n :: !heads) ~in_place:false byte_pieces
    in
    let whole_ip = trace ~in_place:true [ wire ] in
    let two_ip = trace ~in_place:true two_pieces in
    let bytes_ip = trace ~in_place:true byte_pieces in
    (* A read that took the end of two heads went on past a request. The
       requests are queued: counting the handler's calls would not tell. *)
    let on_read start stop =
      if List.length (List.filter (fun n -> n > start && n <= stop) !heads) > 1
      then (
        prerr_endline "a read went on with the next request";
        abort ())
    in
    let stop = trace ~stop:true ~on_read ~in_place:false [ wire ] in
    let stop_two = trace ~stop:true ~in_place:true two_pieces in
    let stop_bytes = trace ~stop:true ~in_place:false byte_pieces in
    if whole <> stop || whole <> stop_two || whole <> stop_bytes then (
      prerr_string
        ("whole:\n" ^ whole ^ "stop between requests:\n" ^ stop
       ^ "in two pieces:\n" ^ stop_two ^ "bytes:\n" ^ stop_bytes);
      abort ());
    if
      whole <> two || whole <> bytes || whole <> whole_ip || whole <> two_ip
      || whole <> bytes_ip
    then (
      prerr_string
        ("whole:\n" ^ whole ^ "two pieces:\n" ^ two ^ "bytes:\n" ^ bytes
       ^ "whole_ip:\n" ^ whole_ip ^ "two_ip:\n" ^ two_ip ^ "bytes_ip:\n"
       ^ bytes_ip);
      abort ()))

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
