(* Fuzz harness for Navette_kit parsers and decision rules:
   Pct, Query, Url.resolve, Media_type, Date, retry_after, Link, Auth,
   Content_disposition, Form, Multipart, Cookie (+ Jar), and Redirect. *)

open Navette_kit

let current = ref ""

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
      match Media_type.parse s with
      | Some mt2 when mt2 = mt -> ()
      | _ -> abort "Media_type roundtrip failed: %S -> %S" input s));

  (* 5. Date & retry_after *)
  (match Date.parse input with
  | None -> ()
  | Some ts -> (
      if not (Float.is_finite ts) then abort "Date.parse non-finite: %f" ts;
      let fmt = Date.to_string ts in
      match Date.parse fmt with
      | Some ts2 when ts2 = ts -> ()
      | _ -> abort "Date roundtrip failed: %S -> %.0f -> %S" input ts fmt));
  (match retry_after ~now:1700000000. input with
  | None -> ()
  | Some d ->
      if (not (Float.is_finite d)) || d < 0. then
        abort "retry_after invalid delay: %f" d);

  (* 6. Link *)
  let links = Link.parse input in
  ignore (Link.find ~rel:"next" links : string option);
  ignore (Link.to_string links : string);

  (* 7. Auth *)
  ignore (Auth.parse_basic input : (string * string) option);
  ignore (Auth.parse_bearer input : string option);
  let chs = Auth.challenges input in
  List.iter (fun c -> ignore (Auth.challenge_to_string c : string)) chs;
  (if not (String.contains input ':') then
     let hdr = Auth.basic ~user:input ~password:"pw" in
     match Auth.parse_basic hdr with
     | Some (u, "pw") when u = input -> ()
     | _ -> abort "Auth.basic roundtrip failed for %S" input);

  (* 8. Content_disposition *)
  ignore (Content_disposition.filename input : string option);

  (* 9. Multipart *)
  ignore (Multipart.boundary_of_content_type input : string option);
  ignore
    (Multipart.parse ~boundary:"BOUND" input
      : (Multipart.part list, string) result);

  (* 10. Cookie & Jar *)
  ignore (Cookie.parse ~now:1700000000. ~url:base input : Cookie.t option);
  ignore (Cookie.parse_header input : (string * string) list);
  let jar = Cookie.Jar.create () in
  Cookie.Jar.store jar ~now:1700000000. ~url:base [ ("Set-Cookie", input) ];
  ignore
    (Cookie.Jar.header jar ~now:1700000000. ~url:"https://example.test/a/b"
      : string option);
  (* Secure cookie must never be sent over http:// *)
  let jar_sec = Cookie.Jar.create () in
  Cookie.Jar.store jar_sec ~now:1700000000. ~url:base
    [ ("Set-Cookie", "sec=1; Path=/; Secure") ];
  (match
     Cookie.Jar.header jar_sec ~now:1700000000. ~url:"http://example.test/"
   with
  | Some _ -> abort "Secure cookie leaked over http://"
  | None -> ());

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
      | Error (`Downgrade | `Bad_location _) | Ok None -> ()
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
