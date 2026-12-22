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

(* Httpd.Server (with Httpd.Connection, H2_tap, Httpun, H2) over Vrun,
   fed raw client bytes in cleartext (HTTP/1.1, HTTP/2 prior knowledge, or
   restricted protocol configs).
   Byte 0 selects:
   - bits 0..1: protocols config (0/3 = both, 1 = Http1 only, 2 = Http2 only)
   - bit 2: prepend HTTP/2 client preface + empty SETTINGS
   - bit 3: split client input into chunks using byte 1
   - bit 4: close server mid-run via a timer
   Whatever the bytes: no exception escapes; every delivered request obeys
   config.protocols and https = false, and names one host over HTTP/2; the run finishes without hanging;
   and no connection or timer is left after the connection closes. *)

open Httpc_test_support
module S = Httpd.Server.Make (Vrun)

let ( let* ) = Vrun.bind
let return = Vrun.return

let preface =
  "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n\x00\x00\x00\x04\x00\x00\x00\x00\x00"

let run ~protocols ~close_mid ~chunks =
  let errors = ref 0 in
  let handler (req : S.request) =
    if req.https then abort "cleartext request marked https=true";
    if not (List.mem req.protocol protocols) then
      abort "request protocol not allowed by config";
    (if req.protocol = `Http2 then
       match Navette_kit.Headers.get_all req.headers "host" with
       | [] -> ()
       | host :: others ->
           let name h =
             let h = String.lowercase_ascii h in
             if String.ends_with ~suffix:":80" h then
               String.sub h 0 (String.length h - 3)
             else if String.ends_with ~suffix:":443" h then
               String.sub h 0 (String.length h - 4)
             else h
           in
           if List.exists (fun h -> name h <> name host) others then
             abort "an HTTP/2 request with two hosts");
    match req.target with
    | "/early" -> return (S.response 200 (String "early"))
    | "/empty" -> return (S.response 204 Empty)
    | "/abort" ->
        S.Body.abort req.body;
        return (S.response 200 Empty)
    | "/fail" -> failwith "handler boom"
    | "/stream" ->
        let pieces = ref [ "aa"; ""; "bb" ] in
        let next () =
          match !pieces with
          | [] -> return None
          | x :: rest ->
              pieces := rest;
              return (Some x)
        in
        return
          (S.response
             ~trailers:(fun () -> return [ ("x-trailer", "1") ])
             200
             (Stream { length = None; next }))
    | "/small" -> (
        let* b = S.Body.to_string ~max:8 req.body in
        match b with
        | Ok s -> return (S.response 200 (String s))
        | Error `Too_large -> return (S.response 413 (String "too large"))
        | Error (`Ended _) -> return (S.response 400 Empty))
    | _ -> (
        let* b = S.Body.to_string ~max:65536 req.body in
        match b with
        | Ok s -> return (S.response 200 (String s))
        | Error `Too_large -> return (S.response 413 Empty)
        | Error (`Ended _) -> return (S.response 400 Empty))
  in
  let config : Httpd.Server.config =
    {
      Httpd.Server.default_config with
      protocols;
      max_concurrent_streams = 16;
      stream_window = 65535;
    }
  in
  Vrun.reset ();
  Vrun.pipe_capacity := 1024 * 1024;
  let finished = ref false in
  Vrun.run ~max_time:60. (fun () ->
      let server =
        S.create ~config ~on_error:(fun _ -> incr errors) () handler
      in
      let up : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      and down : Vrun.pipe =
        { data = Buffer.create 64; eof = false; gone = false }
      in
      let placeholder = Server.raw ignore in
      let sock : Vrun.socket =
        { server = placeholder; closed = false; link = Some (up, down) }
      in
      let rec feed t = function
        | [] -> Vrun.after t (fun () -> up.eof <- true)
        | c :: rest ->
            Vrun.after t (fun () -> Buffer.add_string up.data c);
            feed (t +. 0.01) rest
      in
      feed 0.0 chunks;
      if close_mid then Vrun.after 0.03 (fun () -> S.close server);
      let* () = S.serve server sock in
      if S.connections server <> 0 then
        abort "connections left open: %d" (S.connections server);
      S.close server;
      finished := true;
      return ());
  Vrun.settle ~d:10. ();
  if not !finished then abort "server run did not finish"

let check input =
  let n = String.length input in
  if n >= 2 then
    let flags = Char.code input.[0] in
    let cut_byte = Char.code input.[1] in
    let body = String.sub input 2 (n - 2) in
    let wire = if flags land 4 <> 0 then preface ^ body else body in
    let protocols =
      match flags land 3 with
      | 1 -> [ `Http1 ]
      | 2 -> [ `Http2 ]
      | _ -> [ `Http1; `Http2 ]
    in
    let close_mid = flags land 16 <> 0 in
    let m = String.length wire in
    let chunks =
      if flags land 8 = 0 || m <= 1 then [ wire ]
      else
        let k = max 1 (min (m - 1) (cut_byte * m / 256)) in
        [ String.sub wire 0 k; String.sub wire k (m - k) ]
    in
    try run ~protocols ~close_mid ~chunks
    with e -> abort "exception %s" (Printexc.to_string e)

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
