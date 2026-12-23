(* Fuzz harness for Navette_kit parsers and decision rules:
   Pct, Query, Url.resolve, Media_type, Date, retry_after, Link, Auth,
   Content_disposition, Form, Multipart, Cookie (+ Jar), and Redirect. *)

open Navette_kit

let current = Fuzz_main.current

let abort fmt =
  Printf.ksprintf
    (fun m ->
      prerr_endline m;
      if !current <> "" then prerr_endline ("in " ^ !current);
      flush stderr;
      Unix.kill (Unix.getpid ()) Sys.sigabrt;
      exit 3)
    fmt

let check input =
  (* 1. Pct round-trip and decode safety *)
  let enc = Pct.encode Pct.unreserved input in
  (match Pct.decode enc with
  | Some d when d = input -> ()
  | _ -> abort "Pct unreserved roundtrip failed for %S" input);
  let enc_f = Pct.encode ~space_as_plus:true Pct.form input in
  (match Pct.decode ~plus_as_space:true enc_f with
  | Some d when d = input -> ()
  | _ -> abort "Pct form roundtrip failed for %S" input);
  ignore (Pct.decode input : string option);
  ignore (Pct.decode ~plus_as_space:true input : string option);

  (* 2. Query & Form *)
  ignore (Query.decode input : (string * string) list option);
  ignore (Query.of_target input : (string * string) list);
  ignore (Form.decode input : (string * string) list option);

  (* 3. Url.resolve *)
  let base = "https://example.test/a/b/c?x=1" in
  (match Url.resolve ~base input with
  | None -> ()
  | Some u -> (
      if not (Url.is_target u) then
        abort "Url.resolve produced control/space chars in %S" u;
      match Url.parse u with
      | Ok _ -> ()
      | Error m -> abort "Url.resolve produced invalid URL %S: %s" u m));

  (* 4. Media_type *)
  (match Media_type.parse input with
  | None -> ()
  | Some mt -> (
      if
        mt.typ <> String.lowercase_ascii mt.typ
        || mt.subtype <> String.lowercase_ascii mt.subtype
      then abort "Media_type not lowercase: %s/%s" mt.typ mt.subtype;
      ignore (Media_type.charset mt : string option);
      ignore (Media_type.is_json mt : bool);
      let s = Media_type.to_string mt in
      if not (Headers.is_value s) then
        abort "Media_type.to_string produced invalid header value: %S" s;
      match Media_type.parse s with
      | Some mt2 when mt2 = mt -> ()
      | _ -> abort "Media_type roundtrip failed: %S -> %S" input s));

  (* 5. Date & retry_after *)
  (match Date.parse input with
  | None -> ()
  | Some ts -> (
      if not (Float.is_finite ts) then abort "Date.parse non-finite: %f" ts;
      let fmt = Date.to_string ts in
      if not (Headers.is_value fmt) then
        abort "Date.to_string invalid header value: %S" fmt;
      match Date.parse fmt with
      | Some ts2 when ts2 = ts -> ()
      | _ -> abort "Date roundtrip failed: %S -> %.0f -> %S" input ts fmt));
  (if String.length input >= 8 then
     let bits = String.get_int64_le input 0 in
     let f = Int64.float_of_bits bits in
     try
       let s = Date.to_string f in
       if not (Headers.is_value s) then
         abort "Date.to_string arbitrary float invalid: %S" s
     with Invalid_argument _ -> ());
  (match Date.retry_after ~now:1700000000. input with
  | None -> ()
  | Some d ->
      if (not (Float.is_finite d)) || d < 0. then
        abort "retry_after invalid delay: %f" d);
  (match Retry.retry_after_ms input with
  | None -> ()
  | Some d ->
      if (not (Float.is_finite d)) || d < 0. then
        abort "retry_after_ms invalid delay: %f" d);

  (* 5b. Sse parser whole vs chunked invariance + roundtrip *)
  let run_sse ~chunk_size s =
    let p = Sse.Parser.create ~max_event_size:4096 () in
    let len = String.length s in
    let acc = ref [] in
    let rec go i =
      if i >= len then
        match Sse.Parser.finish p with
        | Ok tail -> Ok (List.rev !acc, tail, Sse.Parser.last_event_id p)
        | Error e -> Error e
      else
        let n = min chunk_size (len - i) in
        match Sse.Parser.feed p (String.sub s i n) with
        | Error e -> Error e
        | Ok evs ->
            acc := List.rev_append evs !acc;
            go (i + n)
    in
    go 0
  in
  let sse_whole = run_sse ~chunk_size:(max 1 (String.length input)) input in
  let sse_split = run_sse ~chunk_size:3 input in
  if sse_whole <> sse_split then abort "Sse whole vs chunked mismatch";
  (if String.length input <= 1024 then
     let enc = Sse.encode input in
     match run_sse ~chunk_size:7 enc with
     | Ok ([ _ ], None, _) -> ()
     | Error (`Too_large _) -> ()
     | _ -> abort "Sse.encode roundtrip did not produce single event");

  (* 6. Link *)
  let links = Link.parse input in
  ignore (Link.find ~rel:"next" links : string option);
  let link_s = Link.to_string links in
  if not (Headers.is_value link_s) then
    abort "Link.to_string produced invalid header value: %S" link_s;

  (* 7. Auth *)
  ignore (Auth.parse_basic input : (string * string) option);
  ignore (Auth.parse_bearer input : string option);
  (try
     let bh = Auth.bearer input in
     if not (Headers.is_value bh) then
       abort "Auth.bearer produced invalid header value: %S" bh
   with Invalid_argument _ -> ());
  let chs = Auth.challenges input in
  List.iter
    (fun c ->
      let cs = Auth.challenge_to_string c in
      if not (Headers.is_value cs) then
        abort "Auth.challenge_to_string produced invalid header value: %S" cs)
    chs;
  if not (String.contains input ':') then (
    let hdr = Auth.basic ~user:input ~password:"pw" in
    if not (Headers.is_value hdr) then
      abort "Auth.basic produced invalid header value: %S" hdr;
    match Auth.parse_basic hdr with
    | Some (u, "pw") when u = input -> ()
    | _ -> abort "Auth.basic roundtrip failed for %S" input);

  (* 8. Content_disposition *)
  ignore (Content_disposition.filename input : string option);
  let att = Content_disposition.attachment ~filename:input () in
  if not (Headers.is_value att) then
    abort "Content_disposition.attachment invalid header value: %S" att;
  let inl = Content_disposition.inline ~filename:input () in
  if not (Headers.is_value inl) then
    abort "Content_disposition.inline invalid header value: %S" inl;

  (* 9. Multipart *)
  (match Multipart.boundary_of_content_type input with
  | None -> ()
  | Some b ->
      let ct, body =
        try
          Multipart.encode ~boundary:b
            [
              {
                Multipart.name = "f";
                filename = Some "x";
                content_type = None;
                data = "ok";
              };
            ]
        with Invalid_argument _ -> ("", "")
      in
      if ct <> "" then (
        if not (Headers.is_value ct) then
          abort "Multipart.encode invalid CT: %S" ct;
        if Multipart.boundary_of_content_type ct <> Some b then
          abort "Multipart boundary_of_content_type roundtrip failed: %S -> %S"
            b ct;
        match Multipart.parse ~boundary:b body with
        | Ok [ { name = "f"; data = "ok"; _ } ] -> ()
        | _ -> abort "Multipart encode/parse roundtrip failed for boundary %S" b));
  (try
     let ct, body =
       Multipart.encode ~boundary:"BOUND"
         [
           {
             Multipart.name = input;
             filename = Some input;
             content_type = None;
             data = input;
           };
         ]
     in
     if not (Headers.is_value ct) then
       abort "Multipart.encode invalid CT: %S" ct;
     match Multipart.parse ~boundary:"BOUND" body with
     | Ok [ p ] when p.data = input ->
         (* Browsers' escapes are exact when the name has no '%'. *)
         if
           (not (String.contains input '%'))
           && (p.name <> input || p.filename <> Some input)
         then abort "Multipart name roundtrip failed for input %S" input
     | _ -> abort "Multipart data roundtrip failed for input %S" input
   with Invalid_argument _ -> ());
  (* A client that writes quotes and backslashes with a backslash. *)
  (if not (String.exists (fun c -> c = '%' || c = '\r' || c = '\n') input) then
     let escaped =
       String.concat ""
         (List.map
            (function
              | ('"' | '\\') as c -> Printf.sprintf "\\%c" c
              | c -> String.make 1 c)
            (List.of_seq (String.to_seq input)))
     in
     match
       Multipart.parse ~boundary:"BOUND"
         (Printf.sprintf
            "--BOUND\r\n\
             Content-Disposition: form-data; name=\"\\\"\"; filename=\"%s\"\r\n\
             \r\n\
             v\r\n\
             --BOUND--\r\n"
            escaped)
     with
     | Ok [ { name = "\""; filename = Some f; data = "v"; _ } ] when f = input
       ->
         ()
     | _ -> abort "Multipart: escaped filename lost for %S" input);
  (* The parser that takes pieces finds the parts that [parse] finds. *)
  (let whole = Multipart.parse ~boundary:"BOUND" input in
   let p =
     Multipart.Parser.create ~max_header_size:max_int ~boundary:"BOUND" ()
   in
   let parts = ref [] and buf = Buffer.create 16 in
   let event = function
     | Multipart.Parser.Part { name; filename; content_type } ->
         Buffer.clear buf;
         parts :=
           { Multipart.name; filename; content_type; data = "" } :: !parts
     | Data s -> Buffer.add_string buf s
     | Part_end ->
         parts :=
           { (List.hd !parts) with data = Buffer.contents buf }
           :: List.tl !parts
   in
   let rec go off =
     if off >= String.length input then Multipart.Parser.finish p
     else
       let n = min 3 (String.length input - off) in
       match Multipart.Parser.feed p (String.sub input off n) with
       | Error _ as e -> Result.map ignore e
       | Ok l ->
           List.iter event l;
           go (off + n)
   in
   match (whole, go 0) with
   | Ok l, Ok () when l = List.rev !parts -> ()
   | Error _, Error _ -> ()
   | Ok _, Error "multipart delimiter line too long" -> ()
   | _ -> abort "Multipart.Parser differs from parse for input %S" input);

  (* 10. Cookie & Jar *)
  ignore (Cookie.parse ~now:1700000000. ~url:base input : Cookie.t option);
  ignore (Cookie.parse_header input : (string * string) list);
  (try
     let sc = Cookie.set_cookie ~path:"/" "k" input in
     if not (Headers.is_value sc) then
       abort "Cookie.set_cookie invalid header value: %S" sc
   with Invalid_argument _ -> ());
  let jar = Cookie.Jar.create () in
  Cookie.Jar.store jar ~now:1700000000. ~url:base [ ("Set-Cookie", input) ];
  (match
     Cookie.Jar.header jar ~now:1700000000. ~url:"https://example.test/a/b"
   with
  | None -> ()
  | Some h ->
      if not (Headers.is_value h) then
        abort "Cookie.Jar.header produced invalid header value: %S" h);
  let jar_psl =
    Cookie.Jar.create ~public_suffix:(fun d -> d = "co.uk" || d = "com") ()
  in
  Cookie.Jar.store jar_psl ~now:1700000000. ~url:base [ ("Set-Cookie", input) ];
  (match
     Cookie.Jar.header jar_psl ~now:1700000000.
       ~url:"https://sub.example.test/a"
   with
  | None -> ()
  | Some h ->
      if not (Headers.is_value h) then
        abort "Cookie.Jar (psl) header invalid: %S" h);
  (* Secure cookie must never be sent over http:// or overwritten from http:// *)
  let jar_sec = Cookie.Jar.create () in
  Cookie.Jar.store jar_sec ~now:1700000000. ~url:base
    [ ("Set-Cookie", "sec=1; Path=/; Secure") ];
  Cookie.Jar.store jar_sec ~now:1700000000. ~url:"http://example.test/"
    [ ("Set-Cookie", "sec=evil; Path=/") ];
  (match
     Cookie.Jar.header jar_sec ~now:1700000000. ~url:"http://example.test/"
   with
  | Some _ -> abort "Secure cookie leaked over http://"
  | None -> ());
  (match
     Cookie.Jar.header jar_sec ~now:1700000000. ~url:"https://example.test/"
   with
  | Some "sec=1" -> ()
  | other ->
      abort "Secure cookie overwritten by http://: %s"
        (Option.value other ~default:"None"));

  (* 10b. Conditions and ranges *)
  List.iter
    (fun length ->
      match Range.parse ~length input with
      | `Full | `Unsatisfiable -> ()
      | `Partial r ->
          if not (0L <= r.first && r.first <= r.last && r.last < length) then
            abort "Range.parse out of bounds for %S" input)
    [ 0L; 1L; 100L; Int64.max_int ];
  List.iter
    (fun name ->
      let headers = [ (name, input) ] in
      let etag = "\"v1\"" in
      ignore (Conditional.if_range ~etag ~last_modified:0. headers : bool);
      match Conditional.check ~etag ~last_modified:0. `PUT headers with
      | `Not_modified -> abort "304 for a PUT, with %s: %S" name input
      | `Proceed | `Precondition_failed -> ())
    [ "If-Match"; "If-None-Match"; "If-Unmodified-Since"; "If-Range" ];
  let passed =
    Headers.without_hop_by_hop
      [ ("Connection", input); ("Host", "a"); ("Content-Length", "0") ]
  in
  if passed <> [ ("Host", "a"); ("Content-Length", "0") ] then
    abort "Headers.without_hop_by_hop with Connection: %S" input;

  (* 11. Redirect safety invariants *)
  let req : string Redirect.request =
    {
      meth = `POST;
      url = base;
      headers =
        [
          ("Host", "example.test");
          ("Authorization", "Bearer topsecret");
          ("X-Api-Key", "k");
          ("Cookie", "sid=1");
          ("X-Keep", "ok");
          ("Content-Type", "text/plain");
          ("Content-Length", "4");
        ];
      body = Some "body";
    }
  in
  List.iter
    (fun status ->
      match
        Redirect.next Redirect.default req ~status
          ~headers:[ ("Location", input) ]
      with
      | Error (`Downgrade | `Bad_location _ | `Cross_origin_body) | Ok None ->
          ()
      | Ok (Some next) ->
          (match Url.origin next.url with
          | Some ("http", _, _) ->
              abort "Redirect allowed https->http downgrade to %S" next.url
          | _ -> ());
          if not (Url.same_origin req.url next.url) then
            if
              Headers.mem next.headers "authorization"
              || Headers.mem next.headers "x-api-key"
              || Headers.mem next.headers "cookie"
            then abort "Redirect leaked credential across origin to %S" next.url)
    [ 301; 302; 303; 307; 308 ]

let () = Fuzz_main.run check
