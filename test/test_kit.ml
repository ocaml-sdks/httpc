(* Navette_kit: methods, headers and URLs. *)

open Navette_kit

let print fmt = Printf.printf (fmt ^^ "\n")

let show h =
  "[" ^ String.concat "; " (List.map (fun (n, v) -> n ^ ": " ^ v) h) ^ "]"

let () =
  print "== methods";
  List.iter
    (fun s ->
      let m = Method.of_string s in
      print "%s: %s, safe %b, idempotent %b" s
        (match m with `Other _ -> "other" | _ -> "known")
        (Method.is_safe m) (Method.is_idempotent m))
    [
      "GET";
      "HEAD";
      "POST";
      "PUT";
      "DELETE";
      "PATCH";
      "OPTIONS";
      "TRACE";
      "get";
      "PROPFIND";
    ];
  print "`Other \"GET\" is idempotent: %b" (Method.is_idempotent (`Other "GET"));
  print "`Other \"GET\" is safe: %b" (Method.is_safe (`Other "GET"));
  List.iter
    (fun s ->
      let m = Method.of_string s in
      let s' = Method.to_string m in
      if s <> s' then print "roundtrip mismatch: %S -> %S" s s')
    [
      "GET";
      "HEAD";
      "POST";
      "PUT";
      "DELETE";
      "PATCH";
      "OPTIONS";
      "TRACE";
      "CONNECT";
      "PROPFIND";
      "get";
    ];
  print "method to_string roundtrip: ok"

let () =
  print "== headers";
  let h =
    [ ("Accept", "a"); ("X-One", "1"); ("accept", "b"); ("X-Two", "2") ]
  in
  print "get accept: %s" (Option.value (Headers.get h "ACCEPT") ~default:"-");
  print "get missing: %s" (Option.value (Headers.get h "missing") ~default:"-");
  print "get_all accept: %s" (String.concat ", " (Headers.get_all h "accept"));
  print "get_all empty: %d" (List.length (Headers.get_all [] "accept"));
  print "mem x-two: %b, mem x-three: %b" (Headers.mem h "x-two")
    (Headers.mem h "x-three");
  print "set accept: %s" (show (Headers.set h "accept" "c"));
  print "set x-three: %s" (show (Headers.set h "X-Three" "3"));
  print "set on empty: %s" (show (Headers.set [] "Host" "a"));
  print "add accept: %s" (show (Headers.add h "Accept" "d"));
  print "remove ACCEPT: %s" (show (Headers.remove h "ACCEPT"));
  print "remove missing: %s" (show (Headers.remove [ ("A", "1") ] "B"));
  List.iter
    (fun n -> print "is_name %S: %b" n (Headers.is_name n))
    [
      "x-api-key";
      "!#$%&'*+-.^_`|~09AZaz";
      "";
      "a b";
      "a:b";
      "a\tb";
      "é";
      "\127";
    ];
  List.iter
    (fun v -> print "is_value %S: %b" v (Headers.is_value v))
    [
      "a b\tc";
      "";
      " ";
      "\t";
      "a\r\nb";
      "a\rb";
      "a\nb";
      "a\000";
      "\031";
      "caf\195\169";
      "\127";
      "\128";
    ]

let () =
  print "== URL helpers";
  List.iter
    (fun a -> print "is_authority %S: %b" a (Url.is_authority a))
    [ ""; "example.test:443"; "[::1]:80"; "a@b"; "a b"; "exämple.test" ];
  List.iter
    (fun t -> print "is_target %S: %b" t (Url.is_target t))
    [ "/"; "/a?b=c"; ""; "/a b"; "/a\tb"; "/a\r\nb"; "/a\127b"; "/caf\195\169" ];
  print "== URLs";
  List.iter
    (fun s ->
      let label = if String.contains s '\n' then String.escaped s else s in
      match Url.parse s with
      | Ok u ->
          print "%s: https %b, host %s, port %d, target %s, authority %s" label
            u.https u.host u.port u.target u.authority
      | Error m -> print "%s: %s" label m)
    [
      "https://Example.TEST";
      "http://example.test:8080/a%7Cb?q=a|b#frag";
      "HTTPS://[::1]:8443?x";
      "http://[2001:DB8::1]";
      "http://[::ffff:127.0.0.1]:1/";
      "https://example.test:65535#onlyfrag";
      "https://example.test:0/";
      "https://example.test:65536/";
      "https://example.test:abc/";
      "https://user:secret@example.test/";
      "ftp://example.test/";
      "ws://example.test/chat";
      "example.test/path";
      "bad scheme://secret/token";
      "https://exämple.test/";
      "https://example.test/a b";
      "https://example.test/a\r\nb";
      "https://example.test:99999/";
      "https://:443/";
      "http://example.test:/";
      "http://[::1]:/";
      "http://[::1/";
      "http://[::1]extra/";
      "http://[foo!bar]/";
      "http://::1/";
      "https://";
    ]

let () =
  print "== Headers.with_defaults";
  let h = [ ("Accept", "application/json"); ("X-Custom", "1") ] in
  let defaults =
    [ ("accept", "text/plain"); ("User-Agent", "navette"); ("X-Default", "2") ]
  in
  print "with_defaults: %s" (show (Headers.with_defaults ~defaults h));

  print "== Pct";
  print "unreserved: %s" (Pct.encode Pct.unreserved "a-z._~ 1/2?3=4&5+6%");
  print "path_segment: %s" (Pct.encode Pct.path_segment "a/b c:d@e");
  print "form: %s" (Pct.encode ~space_as_plus:true Pct.form "a b+c*d~e");
  print "decode ok: %s"
    (Option.value (Pct.decode "hello%20world%2F%2f") ~default:"NONE");
  print "decode plus: %s"
    (Option.value (Pct.decode ~plus_as_space:true "a+b%2Bb") ~default:"NONE");
  print "decode bad1: %b, bad2: %b"
    (Pct.decode "a%2" = None)
    (Pct.decode "a%ZZ" = None);

  print "== Query";
  print "encode pct: %s" (Query.encode [ ("a b", "1/2"); ("k", "v+1") ]);
  print "encode plus: %s"
    (Query.encode ~space_as_plus:true [ ("a b", "1 2"); ("k", "v+1") ]);
  (match Query.decode "?a=1+2&b=3%204&flag" with
  | Some ps ->
      print "decode: %s"
        (String.concat ", " (List.map (fun (k, v) -> k ^ "=" ^ v) ps))
  | None -> print "decode: NONE");
  print "decode bad: %b" (Query.decode "a=%ZZ" = None);
  print "of_target, a bad pair left out: %s"
    (String.concat " "
       (List.map
          (fun (k, v) -> k ^ "=" ^ v)
          (Query.of_target "/q?a=1&b=100%&%zz=2&&c=x+y&d")));
  print "append no-q: %s"
    (Query.append "https://example.test/p#frag" [ ("a", "1") ]);
  print "append existing-q: %s"
    (Query.append "https://example.test/p?raw=a|b#frag" [ ("c", "2") ]);
  let p, q = Query.split_target "/users?a=1&b=2" in
  print "split_target: path=%s q=%s" p (Option.value q ~default:"-");

  print "== Url origin & resolve";
  print "same_origin default port: %b"
    (Url.same_origin "https://Example.COM:443/a" "https://example.com/b");
  print "same_origin diff scheme: %b"
    (Url.same_origin "https://example.com/a" "http://example.com/a");
  List.iter
    (fun (base, ref_) ->
      print "resolve %s + %s = %s" base ref_
        (Option.value (Url.resolve ~base ref_) ~default:"NONE"))
    [
      ("https://example.test/a/b/c?x=1", "d");
      ("https://example.test/a/b/c?x=1", "../d");
      ("https://example.test/a/b/c?x=1", "/root?y=2");
      ("https://example.test/a/b/c?x=1", "?y=2");
      ("https://example.test/a/b/c?x=1", "//other.test/p");
      ("https://example.test/a/b/c?x=1", "http://other.test:8080/x");
      ("https://example.test/a/b/c?x=1", "ftp://other.test/x");
    ];

  print "== Media_type";
  List.iter
    (fun s ->
      match Media_type.parse s with
      | Some mt ->
          print "%s -> %s/%s charset=%s json=%b fmt=%s" s mt.typ mt.subtype
            (Option.value (Media_type.charset mt) ~default:"-")
            (Media_type.is_json mt) (Media_type.to_string mt)
      | None -> print "%s -> NONE" s)
    [
      "application/json; charset=utf-8";
      "application/problem+json; charset=\"UTF-8\"";
      "text/plain; note=\"a; b\\\"c\"";
      "not-a-media-type";
    ];

  print "== Date & retry_after";
  List.iter
    (fun s ->
      match Date.parse s with
      | Some ts -> print "%s -> %.0f -> %s" s ts (Date.to_string ts)
      | None -> print "%s -> NONE" s)
    [
      "Sun, 06 Nov 1994 08:49:37 GMT";
      "Sunday, 06-Nov-94 08:49:37 GMT";
      "Sun Nov  6 08:49:37 1994";
      "Thu, 01 Jan 1970 00:00:00 GMT";
      "Sun, 31 Feb 2024 00:00:00 GMT";
    ];
  print "retry_after delta: %s"
    (Option.fold ~none:"-" ~some:(Printf.sprintf "%.0f")
       (Date.retry_after ~now:1000. "120"));
  print "retry_after date: %s"
    (Option.fold ~none:"-" ~some:(Printf.sprintf "%.0f")
       (Date.retry_after ~now:784111700. "Sun, 06 Nov 1994 08:49:37 GMT"));
  print "retry_after past: %s"
    (Option.fold ~none:"-" ~some:(Printf.sprintf "%.0f")
       (Date.retry_after ~now:800000000. "Sun, 06 Nov 1994 08:49:37 GMT"));
  print "retry_after decimals: %s"
    (String.concat " "
       (List.map
          (fun v ->
            Option.fold ~none:"-" ~some:(Printf.sprintf "%.2f")
              (Date.retry_after ~now:1000. v))
          [ "1.5"; " 2.25 "; "3."; ".5"; "1.2.3"; "-1.5"; "1e3"; "0x10" ]));
  print "retry_after date without now: %s"
    (Option.fold ~none:"-" ~some:(Printf.sprintf "%.0f")
       (Date.retry_after ~now:Float.nan "Sun, 06 Nov 1994 08:49:37 GMT"));

  print "== Link";
  let links =
    Link.parse
      "<https://api.example/items?page=2>; rel=\"next\", \
       <https://api.example/items?page=5>; rel=\"last prev\"; title=\"end, \
       page\""
  in
  print "link next=%s last=%s prev=%s count=%d"
    (Option.value (Link.find ~rel:"next" links) ~default:"-")
    (Option.value (Link.find ~rel:"LAST" links) ~default:"-")
    (Option.value (Link.find ~rel:"prev" links) ~default:"-")
    (List.length links);
  print "link fmt: %s" (Link.to_string links);

  print "== Auth";
  let b = Auth.basic ~user:"alice" ~password:"s:ecret" in
  print "basic: %s -> %s" b
    (match Auth.parse_basic b with
    | Some (u, p) -> u ^ "/" ^ p
    | None -> "NONE");
  let br = Auth.bearer "tok123" in
  print "bearer: %s -> %s" br
    (Option.value (Auth.parse_bearer br) ~default:"NONE");
  let chs =
    Auth.challenges
      "Basic realm=\"api\", Bearer realm=\"oauth\", error=\"invalid_token\", \
       Custom abc123=="
  in
  List.iter
    (fun (c : Auth.challenge) ->
      print "challenge: %s (%s) -> %s" c.scheme
        (String.concat "; " (List.map (fun (k, v) -> k ^ "=" ^ v) c.params))
        (Auth.challenge_to_string c))
    chs;

  print "== Content_disposition";
  List.iter
    (fun s ->
      print "%s -> %s" s
        (Option.value (Content_disposition.filename s) ~default:"-"))
    [
      "attachment; filename=\"report.pdf\"";
      "attachment; filename=\"fallback.txt\"; filename*=UTF-8''caf%C3%A9.txt";
      "inline";
    ];
  print "cd build ascii: %s"
    (Content_disposition.attachment ~filename:"a.txt" ());
  print "cd build utf8: %s"
    (Content_disposition.attachment ~filename:"caf\195\169.txt" ());

  print "== Form & Multipart";
  let fenc = Form.encode [ ("name", "Jane Doe"); ("q", "a+b") ] in
  print "form: %s -> %s" fenc
    (match Form.decode fenc with
    | Some ps -> String.concat ", " (List.map (fun (k, v) -> k ^ "=" ^ v) ps)
    | None -> "NONE");
  let ct, mbody =
    Multipart.encode ~boundary:"BOUND123"
      [
        { name = "field"; filename = None; content_type = None; data = "val" };
        {
          name = "file";
          filename = Some "doc.txt";
          content_type = Some "text/plain";
          data = "hello\r\nworld";
        };
      ]
  in
  print "multipart boundary: %s"
    (Option.value (Multipart.boundary_of_content_type ct) ~default:"-");
  (match Multipart.parse ~boundary:"BOUND123" mbody with
  | Ok parts ->
      List.iter
        (fun (p : Multipart.part) ->
          print "part: name=%s fn=%s ct=%s data=%S" p.name
            (Option.value p.filename ~default:"-")
            (Option.value p.content_type ~default:"-")
            p.data)
        parts
  | Error m -> print "multipart error: %s" m);

  print "== Cookie & Jar";
  let jar = Cookie.Jar.create () in
  Cookie.Jar.store jar ~now:1000. ~url:"https://app.example.test/api/v1"
    [
      ("Set-Cookie", "sid=abc; Path=/api; HttpOnly; Secure");
      ("Set-Cookie", "dom=ignored; Domain=example.test; Path=/");
      ("Set-Cookie", "short=1; Max-Age=10; Path=/");
    ];
  print "jar https /api/x @1005: %s"
    (Option.value
       (Cookie.Jar.header jar ~now:1005. ~url:"https://app.example.test/api/x")
       ~default:"-");
  print "jar http /api/x @1005: %s"
    (Option.value
       (Cookie.Jar.header jar ~now:1005. ~url:"http://app.example.test/api/x")
       ~default:"-");
  print "jar other host @1005: %s"
    (Option.value
       (Cookie.Jar.header jar ~now:1005. ~url:"https://other.example.test/api/x")
       ~default:"-");
  print "jar expired @1020: %s"
    (Option.value
       (Cookie.Jar.header jar ~now:1020. ~url:"https://app.example.test/api/x")
       ~default:"-");
  let psl_jar =
    Cookie.Jar.create ~public_suffix:(fun d -> d = "co.uk" || d = "test") ()
  in
  Cookie.Jar.store psl_jar ~now:1000. ~url:"https://a.example.test/"
    [
      ("Set-Cookie", "ok=1; Domain=example.test; Path=/");
      ("Set-Cookie", "bad=2; Domain=test; Path=/");
    ];
  print "psl_jar sub.example.test: %s"
    (Option.value
       (Cookie.Jar.header psl_jar ~now:1001. ~url:"https://b.example.test/")
       ~default:"-");
  print "parse_header: %s"
    (String.concat ", "
       (List.map (fun (k, v) -> k ^ "=" ^ v) (Cookie.parse_header "a=1; b=two")));
  print "set_cookie, by default: %s" (Cookie.set_cookie "k" "v");
  print "set_cookie, neither: %s"
    (Cookie.set_cookie ~secure:false ~http_only:false "k" "v");
  print "set_cookie: %s"
    (Cookie.set_cookie ~max_age:3600 ~path:"/" ~secure:true ~http_only:true
       ~same_site:`Lax "sid" "xyz");

  print "== Redirect & Retry";
  let rreq : string Redirect.request =
    {
      meth = `POST;
      url = "https://a.example.test/submit";
      headers =
        [
          ("Host", "a.example.test");
          ("Authorization", "Bearer s3cr3t");
          ("X-Api-Key", "k");
          ("X-Trace", "t1");
          ("Content-Type", "application/json");
          ("Content-Length", "2");
        ];
      body = Some "{}";
    }
  in
  (match
     Redirect.next Redirect.default rreq ~status:303
       ~headers:[ ("Location", "https://b.example.test/done") ]
   with
  | Ok (Some n) ->
      print "303 cross-origin: %s %s body=%b hdrs=%s" (Method.to_string n.meth)
        n.url (n.body <> None) (show n.headers)
  | _ -> print "303 unexpected");
  (match
     Redirect.next Redirect.default rreq ~status:307
       ~headers:[ ("Location", "/other") ]
   with
  | Ok (Some n) ->
      print "307 same-origin: %s %s body=%b hdrs=%s" (Method.to_string n.meth)
        n.url (n.body <> None) (show n.headers)
  | _ -> print "307 unexpected");
  List.iter
    (fun status ->
      match
        Redirect.next Redirect.default
          {
            rreq with
            headers = ("Content-Range", "bytes 0-1/2") :: rreq.headers;
          }
          ~status
          ~headers:[ ("Location", "/moved") ]
      with
      | Ok (Some n) ->
          print "%d after POST: %s body=%b hdrs=%s" status
            (Method.to_string n.meth) (n.body <> None) (show n.headers)
      | _ -> print "%d unexpected" status)
    [ 301; 302; 308 ];
  let elsewhere = [ ("Location", "https://b.example.test/collect") ] in
  List.iter
    (fun status ->
      let refused =
        Redirect.next Redirect.default rreq ~status ~headers:elsewhere
        = Error `Cross_origin_body
      in
      let allowed =
        match
          Redirect.next
            { Redirect.default with cross_origin_body = true }
            rreq ~status ~headers:elsewhere
        with
        | Ok (Some n) ->
            Printf.sprintf "%s body=%b hdrs=%s" (Method.to_string n.meth)
              (n.body <> None) (show n.headers)
        | _ -> "unexpected"
      in
      print "%d cross-origin with a body: refused %b; if allowed: %s" status
        refused allowed)
    [ 301; 302; 307; 308 ];
  (match
     Redirect.next Redirect.default
       { rreq with meth = `POST; body = None }
       ~status:307 ~headers:elsewhere
   with
  | Ok (Some n) ->
      print "307 cross-origin, no body: %s %s" (Method.to_string n.meth) n.url
  | _ -> print "307 cross-origin, no body: unexpected");
  print "downgrade refused: %b"
    (Redirect.next Redirect.default rreq ~status:302
       ~headers:[ ("Location", "http://a.example.test/insec") ]
    = Error `Downgrade);
  print "retry backoff deterministic: %.2f %.2f %.2f %.2f"
    (Retry.backoff ~jitter:Fun.id ~initial:0.5 ~max_delay:1.5 1)
    (Retry.backoff ~jitter:Fun.id ~initial:0.5 ~max_delay:1.5 2)
    (Retry.backoff ~jitter:Fun.id ~initial:0.5 ~max_delay:1.5 3)
    (Retry.backoff ~jitter:Fun.id ~initial:0.5 ~max_delay:1.5 1000);
  print "retry backoff x1.5: %.2f %.2f %.2f"
    (Retry.backoff ~jitter:Fun.id ~multiplier:1.5 ~initial:1. ~max_delay:20. 1)
    (Retry.backoff ~jitter:Fun.id ~multiplier:1.5 ~initial:1. ~max_delay:20. 2)
    (Retry.backoff ~jitter:Fun.id ~multiplier:1.5 ~initial:1. ~max_delay:20. 3);
  (* The default jitter keeps 75% to 100% of the delay. *)
  let draws =
    List.init 200 (fun _ -> Retry.backoff ~initial:4. ~max_delay:10. 1)
  in
  print "retry jitter within [3, 4]: %b, varies: %b"
    (List.for_all (fun d -> d >= 3. && d <= 4.) draws)
    (List.exists (fun d -> d <> List.hd draws) draws);
  print "retry delay ra: %.1f"
    (Retry.delay ~jitter:Fun.id ~retry_after:4.0 ~initial:0.5 ~max_delay:10. 1);

  print "== security & RFC edge cases";
  let raises_invalid f =
    try
      ignore (f ());
      false
    with Invalid_argument _ -> true
  in
  print "reject crlf bearer=%b challenge=%b mt=%b link=%b sc_semi=%b"
    (raises_invalid (fun () -> Auth.bearer "a\r\nb"))
    (raises_invalid (fun () ->
         Auth.challenge_to_string
           { scheme = "bearer"; params = [ ("realm", "a\r\nb") ] }))
    (raises_invalid (fun () ->
         Media_type.to_string
           { typ = "text"; subtype = "plain"; params = [ ("a", "x\r\ny") ] }))
    (raises_invalid (fun () ->
         Link.to_string
           [ { target = "https://a.test/>;x"; rel = []; params = [] } ]))
    (raises_invalid (fun () -> Cookie.set_cookie "k" "v; Domain=evil.test"));
  print "reject ctl mt_parse=%b cookie_parse=%b url_frag=%b"
    (Media_type.parse "text/plain; a=\"x\r\ny\"" = None)
    (Cookie.parse ~now:0. ~url:"https://a.test/" "a=1\r\nX: 2" = None)
    (Url.resolve ~base:"https://a.test/x" "/y#a\r\nb" = None);
  print "url resolve dots //=%s abs=%s"
    (Option.value (Url.resolve ~base:"http://a/b" "//g/a/b/../c") ~default:"-")
    (Option.value
       (Url.resolve ~base:"http://a/b" "http://g/a/../b")
       ~default:"-");
  print "date to_string rejects nan=%b inf=%b y10000=%b"
    (raises_invalid (fun () -> Date.to_string Float.nan))
    (raises_invalid (fun () -> Date.to_string Float.infinity))
    (raises_invalid (fun () -> Date.to_string 253402300800.));
  print "auth pad_bits=%b bearer_sp=%b ct_eq=%b/%b ch_nocomma=%d"
    (Auth.parse_basic "Basic YTq=" = None)
    (Auth.parse_bearer "Bearer a b" = None)
    (Auth.constant_time_equal "secret" "secret")
    (Auth.constant_time_equal "secret" "secreX")
    (List.length
       (match Auth.challenges "Bearer a=1 b=2" with
       | [ c ] -> c.params
       | _ -> []));
  print "cd iso8859-1=%s ascii_hi=%b"
    (Option.value
       (Content_disposition.filename
          "attachment; filename*=ISO-8859-1''%A3%20rates.pdf")
       ~default:"-")
    (Content_disposition.filename "attachment; filename*=us-ascii''%A3" = None);
  print "form leading-q=%s query_of_target=%s"
    (match Form.decode "?a=1" with
    | Some [ (k, v) ] -> k ^ "=" ^ v
    | _ -> "ERR")
    (match Query.of_target "/items??a=1" with
    | [ (k, v) ] -> k ^ "=" ^ v
    | _ -> "ERR");
  print "mp collision=%b slash_boundary=%b"
    (raises_invalid (fun () ->
         Multipart.encode ~boundary:"B"
           [
             {
               name = "a";
               filename = None;
               content_type = None;
               data = "x\r\n--B\r\n";
             };
           ]))
    (let ct, body =
       Multipart.encode ~boundary:"a/b"
         [
           {
             name = "k\\";
             filename = Some "f.txt";
             content_type = None;
             data = "ok";
           };
         ]
     in
     Multipart.boundary_of_content_type ct = Some "a/b"
     &&
     match Multipart.parse ~boundary:"a/b" body with
     | Ok [ p ] -> p.filename = Some "f.txt" && p.data = "ok"
     | _ -> false);
  (* Names and filenames as browsers write and read them. *)
  let _, browser =
    Multipart.encode ~boundary:"B"
      [
        {
          name = "a\\b \"q\"";
          filename = Some "C:\\dir\\f\r\n.txt";
          content_type = None;
          data = "d";
        };
      ]
  in
  print "mp as browsers write: %S" browser;
  print "mp as browsers read: %s"
    (match Multipart.parse ~boundary:"B" browser with
    | Ok [ p ] ->
        Printf.sprintf "name=%S filename=%S" p.name
          (Option.value p.filename ~default:"-")
    | _ -> "ERR");
  print "mp filename* ignored, %%41 kept: %s"
    (match
       Multipart.parse ~boundary:"B"
         "--B\r\n\
          Content-Disposition: form-data; name=\"n%41\"; filename=\"a\\\"; \
          filename*=UTF-8''other\r\n\
          \r\n\
          d\r\n\
          --B--\r\n"
     with
    | Ok [ p ] ->
        Printf.sprintf "name=%S filename=%S" p.name
          (Option.value p.filename ~default:"-")
    | Ok _ -> "parts?"
    | Error m -> "ERR " ^ m);
  print "mp prefix+lwsp+valueless=%b"
    (let raw =
       "--abc \t\r\n\
        Content-Disposition: form-data; flag; name=\"x\"\r\n\
        \r\n\
        hi\r\n\
        --abcdef\r\n\
        bye\r\n\
        --abc--\r\n"
     in
     match Multipart.parse ~boundary:"abc" raw with
     | Ok [ p ] -> p.name = "x" && p.data = "hi\r\n--abcdef\r\nbye"
     | _ -> false);
  let ck_del =
    Cookie.parse ~now:1700000000. ~url:"https://a.test/"
      "sid=; Expires=Thu, 01-Jan-1970 00:00:00 GMT; Path=/"
  in
  let ck_huge_neg =
    Cookie.parse ~now:1700000000. ~url:"https://a.test/"
      "sid=1; Max-Age=-99999999999999999999; Path=/"
  in
  print "cookie rfc6265 exp=%.0f huge_neg_exp=%b"
    (Option.value (Option.bind ck_del Cookie.expires) ~default:(-1.))
    (Option.bind ck_huge_neg Cookie.expires = Some Float.neg_infinity);
  let ip_jar = Cookie.Jar.create ~public_suffix:(fun _ -> false) () in
  Cookie.Jar.store ip_jar ~now:1000. ~url:"https://127.0.0.1/"
    [ ("Set-Cookie", "sid=secret; Domain=127.0.0.1; Path=/") ];
  Cookie.Jar.store ip_jar ~now:1000. ~url:"https://a.example.test/"
    [
      ("Set-Cookie", "sec=1; Path=/; Secure");
      ("Set-Cookie", "bad=1; Domain=unrelated.org; Path=/");
    ];
  Cookie.Jar.store ip_jar ~now:1000. ~url:"http://a.example.test/"
    [ ("Set-Cookie", "sec=evil; Path=/") ];
  print "jar ip_sub=%b unrelated=%b sec_kept=%s"
    (Cookie.Jar.header ip_jar ~now:1001. ~url:"https://evil.127.0.0.1/" = None)
    (Cookie.Jar.header ip_jar ~now:1001. ~url:"https://a.example.test/"
    = Some "sec=1")
    (Option.value
       (Cookie.Jar.header ip_jar ~now:1001. ~url:"https://a.example.test/")
       ~default:"-");
  print "redirect empty_loc=%b other_post_302=%s auth_host_strip=%b"
    (Redirect.next Redirect.default rreq ~status:302
       ~headers:[ ("Location", "   ") ]
    = Error (`Bad_location ""))
    (match
       Redirect.next Redirect.default
         { rreq with meth = `Other "POST" }
         ~status:302
         ~headers:[ ("Location", "/x") ]
     with
    | Ok (Some n) -> Method.to_string n.meth
    | _ -> "ERR")
    (match
       Redirect.next Redirect.default
         {
           rreq with
           url = "https://a.test:443/x";
           headers = [ ("Host", "a.test:443") ];
         }
         ~status:307
         ~headers:[ ("Location", "https://a.test/y") ]
     with
    | Ok (Some n) -> not (Headers.mem n.headers "host")
    | _ -> false);
  print "retry nan=%.1f"
    (Retry.backoff ~jitter:Fun.id ~initial:Float.nan ~max_delay:10. 1);

  print "== Cookie.Jar caps, creation order, and 32-bit-safe values";
  let ord_jar = Cookie.Jar.create () in
  Cookie.Jar.store ord_jar ~now:1000. ~url:"https://ord.test/"
    [ ("Set-Cookie", "first=1; Path=/"); ("Set-Cookie", "second=2; Path=/") ];
  (* Updating [first] must preserve its original creation order before [second]. *)
  Cookie.Jar.store ord_jar ~now:1005. ~url:"https://ord.test/"
    [ ("Set-Cookie", "first=updated; Path=/") ];
  print "jar order preserved: %s"
    (Option.value
       (Cookie.Jar.header ord_jar ~now:1006. ~url:"https://ord.test/")
       ~default:"-");
  (* 4096-byte cookie limit *)
  let big_val = String.make 4096 'a' in
  Cookie.Jar.store ord_jar ~now:1006. ~url:"https://ord.test/"
    [ ("Set-Cookie", "k=" ^ big_val ^ "; Path=/") ];
  print "jar oversize rejected: %b"
    (Cookie.Jar.header ord_jar ~now:1007. ~url:"https://ord.test/"
    = Some "first=updated; second=2");
  (* 50 cookies per domain cap: storing 65 leaves the newest 50 *)
  let cap_jar = Cookie.Jar.create () in
  let set_cookies =
    List.init 65 (fun i ->
        ("Set-Cookie", Printf.sprintf "c%02d=%d; Path=/" i i))
  in
  Cookie.Jar.store cap_jar ~now:1000. ~url:"https://cap.test/" set_cookies;
  let cap_pairs =
    match Cookie.Jar.header cap_jar ~now:1001. ~url:"https://cap.test/" with
    | Some h -> Cookie.parse_header h
    | None -> []
  in
  print "jar per-domain cap: count=%d first=%s last=%s" (List.length cap_pairs)
    (fst (List.hd cap_pairs))
    (fst (List.hd (List.rev cap_pairs)));
  (* 3000 total cookies cap across 70 domains x 50 cookies = 3500 *)
  let total_jar = Cookie.Jar.create () in
  for d = 0 to 69 do
    let url = Printf.sprintf "https://d%02d.cap.test/" d in
    let hdrs =
      List.init 50 (fun i ->
          ("Set-Cookie", Printf.sprintf "k%02d=%d; Path=/" i i))
    in
    Cookie.Jar.store total_jar ~now:1000. ~url hdrs
  done;
  let total_kept = ref 0 in
  for d = 0 to 69 do
    let url = Printf.sprintf "https://d%02d.cap.test/" d in
    match Cookie.Jar.header total_jar ~now:1001. ~url with
    | Some h -> total_kept := !total_kept + List.length (Cookie.parse_header h)
    | None -> ()
  done;
  print "jar total cap: kept=%d oldest_evicted=%b newest_kept=%b" !total_kept
    (Cookie.Jar.header total_jar ~now:1001. ~url:"https://d00.cap.test/" = None)
    (Cookie.Jar.header total_jar ~now:1001. ~url:"https://d69.cap.test/" <> None);
  (* 32-bit int safety (JSOO / Wasm): Max-Age and Retry-After > 2^31 - 1 *)
  let ck_100y =
    Cookie.parse ~now:1000. ~url:"https://a.test/"
      "long=1; Max-Age=3153600000; Path=/"
  in
  print "32bit-safe max_age=%.0f retry_after=%.0f"
    (Option.value (Option.bind ck_100y Cookie.expires) ~default:(-1.))
    (Option.value (Date.retry_after ~now:0. "3153600000") ~default:(-1.));

  print "== Retry.retry_after_ms & headers";
  let show_opt = function
    | None -> "none"
    | Some x -> Printf.sprintf "%.3f" x
  in
  print "ms: 250=%s 1500.5=%s neg=%s bad=%s"
    (show_opt (Retry.retry_after_ms " 250 "))
    (show_opt (Retry.retry_after_ms "1500.5"))
    (show_opt (Retry.retry_after_ms "-10"))
    (show_opt (Retry.retry_after_ms "1e5"));
  print "hdrs: ms_wins=%s fallback=%s"
    (show_opt
       (Retry.retry_after_headers ~now:100.
          [ ("Retry-After", "5"); ("retry-after-ms", "250") ]))
    (show_opt
       (Retry.retry_after_headers ~now:100.
          [ ("retry-after-ms", "bogus"); ("Retry-After", "3") ]));

  print "== Sse";
  let sse_wire =
    "\xEF\xBB\xBF: keepalive comment\r\n\
     event: delta\r\n\
     id: 42\r\n\
     retry: 1500\r\n\
     data: line 1\r\n\
     data:  line 2\r\n\
     \r\n\
     id: bad\x00id\n\
     retry: abc\n\
     data:second\r\rdata: trailing"
  in
  let run_sse ~chunk_size s =
    let p = Sse.Parser.create ~max_event_size:1024 () in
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
  let r_whole = run_sse ~chunk_size:(String.length sse_wire) sse_wire in
  let r_byte = run_sse ~chunk_size:1 sse_wire in
  print "sse whole=byte: %b" (r_whole = r_byte);
  (match r_whole with
  | Ok (evs, tail, last_id) ->
      List.iter
        (fun (e : Sse.event) ->
          print "  ev type=%s id=%s retry=%s data=%S"
            (Option.value e.event_type ~default:"-")
            (Option.value e.id ~default:"-")
            (match e.retry with Some r -> string_of_int r | None -> "-")
            e.data)
        evs;
      print "  tail=%s last_id=%s"
        (match tail with Some e -> e.data | None -> "-")
        (Option.value last_id ~default:"-")
  | Error (`Too_large n) -> print "  sse err too_large %d" n);
  let enc = Sse.encode ~event_type:"msg" ~id:"7" ~retry:500 "a\nb\nc" in
  (match run_sse ~chunk_size:4 enc with
  | Ok ([ ev ], None, Some "7") ->
      print "sse roundtrip: ok=%b"
        (ev.event_type = Some "msg" && ev.id = Some "7" && ev.retry = Some 500
       && ev.data = "a\nb\nc")
  | _ -> print "sse roundtrip: FAIL");
  let p_cap = Sse.Parser.create ~max_event_size:10 () in
  print "sse cap: %b"
    (Sse.Parser.feed p_cap "data: 0123456789abcdef\n\n" = Error (`Too_large 10));
  let mt_sse =
    Option.get (Media_type.parse "Text/Event-Stream; charset=utf-8")
  in
  print "media_type essence=%s is_sse=%b"
    (Media_type.essence mt_sse)
    (Media_type.is_event_stream mt_sse)

let () =
  print "== events before one too large, long attributes, jitter";
  let p = Sse.Parser.create ~max_event_size:20 () in
  let show = function
    | Ok l -> String.concat "," (List.map (fun (e : Sse.event) -> e.data) l)
    | Error (`Too_large n) -> Printf.sprintf "too large (%d)" n
  in
  let big = "data: one\n\ndata: two\n\ndata: " ^ String.make 50 'x' in
  print "feed: %s" (show (Sse.Parser.feed p big));
  print "then: %s" (show (Sse.Parser.feed p "data: three\n\n"));
  print "finish fails: %b" (Result.is_error (Sse.Parser.finish p));
  let url = "http://a.example.test/dir/page" in
  let path n = "/" ^ String.make (n - 1) 'x' in
  let cookie_path n =
    match Cookie.parse ~now:0. ~url ("a=b; Path=" ^ path n) with
    | Some c -> Cookie.path c
    | None -> "refused"
  in
  print "cookie path: 1024 kept=%b, 1025 ignored: %s"
    (cookie_path 1024 = path 1024)
    (cookie_path 1025);
  let stored url =
    let jar = Cookie.Jar.create () in
    Cookie.Jar.store jar ~now:0. ~url [ ("Set-Cookie", "a=b") ];
    Cookie.Jar.header jar ~now:0. ~url <> None
  in
  print "long default path: 1024 stored=%b, 1025 stored=%b"
    (stored ("http://a.example.test" ^ path 1024 ^ "/p"))
    (stored ("http://a.example.test" ^ path 1025 ^ "/p"));
  (* The default jitter does not start from [Random]'s fixed seed, the same
     in every program. *)
  let draw () =
    Random.init 42;
    Retry.backoff ~initial:1. ~max_delay:1. 1
  in
  let l = List.init 5 (fun _ -> draw ()) in
  print "jitter within bounds: %b, not from a fixed seed: %b"
    (List.for_all (fun x -> x >= 0. && x <= 1.) l)
    (List.length (List.sort_uniq compare l) = 5)

let () =
  let print fmt = Printf.printf (fmt ^^ "\n%!") in
  let now = 1_700_000_000. in
  let show (t : Rate_limit.t) =
    let f = function Some x -> Printf.sprintf "%.12g" x | None -> "-" in
    Printf.sprintf "remaining=%s reset=%s" (f t.remaining)
      (match t.reset with
      | Some r -> Printf.sprintf "now+%.12g" (r -. now)
      | None -> "-")
  in
  print "== Rate_limit";
  List.iter
    (fun (what, headers) ->
      let t = Rate_limit.of_headers ~now headers in
      print "%s: %s exhausted=%b" what (show t) (Rate_limit.exhausted t))
    [
      ( "github",
        [ ("X-RateLimit-Remaining", "0"); ("X-RateLimit-Reset", "1700000060") ]
      );
      ("draft", [ ("RateLimit-Remaining", "12"); ("RateLimit-Reset", "30") ]);
      ( "field, two policies",
        [ ("RateLimit", "\"day\";r=900;t=3600, \"minute\";r=0;t=20") ] );
      ("field, quoted ; and ,", [ ("RateLimit", "\"a;b,c\";r=5;t=1") ]);
      ( "dictionary, the middle drafts",
        [ ("RateLimit", "limit=100, remaining=50, reset=30") ] );
      ( "reset in milliseconds",
        [
          ("X-RateLimit-Remaining", "0"); ("X-RateLimit-Reset", "1764670030000");
        ] );
      ("not decimal", [ ("X-RateLimit-Remaining", "0x10") ]);
      ("none", [ ("Content-Type", "text/plain") ]);
    ];
  print "reported: %s"
    (String.concat ", "
       (List.map fst
          (Rate_limit.reported
             [
               ("X-RateLimit-Limit", "1");
               ("anthropic-ratelimit-tokens-remaining", "2");
               ("Retry-After", "3");
               ("x-github-request-id", "4");
               ("CF-Ray", "5");
               ("Content-Type", "6");
             ])));
  print "== Conditional";
  let stored =
    [
      ("ETag", "\"v1\"");
      ("Last-Modified", "Tue, 15 Nov 1994 08:12:31 GMT");
      ("Content-Length", "5");
      ("X-Old", "o");
    ]
  in
  print "validators: %s"
    (String.concat "; "
       (List.map (fun (k, v) -> k ^ ": " ^ v) (Conditional.validators stored)));
  print "validators, date only: %s"
    (String.concat "; "
       (List.map
          (fun (k, v) -> k ^ ": " ^ v)
          (Conditional.validators [ List.nth stored 1 ])));
  print "refresh: %s"
    (String.concat "; "
       (List.map
          (fun (k, v) -> k ^ ": " ^ v)
          (Conditional.refresh ~stored
             [ ("etag", "\"v1\""); ("Content-Length", "0"); ("X-New", "n") ])));
  print "revalidates: %b %b"
    (Conditional.revalidates [ ("If-None-Match", "\"x\"") ])
    (Conditional.revalidates [ ("Accept", "*/*") ]);
  print "storable: %b, no-store %b, 404 %b, no validator %b"
    (Conditional.storable ~status:200 stored)
    (Conditional.storable ~status:200
       (("Cache-Control", "max-age=60, No-Store") :: stored))
    (Conditional.storable ~status:404 stored)
    (Conditional.storable ~status:200 [ ("X-Old", "o") ]);
  print "== Url.redact";
  List.iter
    (fun u -> print "%s -> %s" u (Url.redact u))
    [
      "https://u:p@h.test/a?key=s1&x=1&API%5FKEY=s2&Token=s3#f";
      "https://h.test/a?x=1";
      "https://u@h.test";
      "not a url?password=p";
      "https://h.test/cb?code=c1;state=s&refresh_token=r1&id_token=i1";
      "https://h.test/cb#access_token=abc&token_type=bearer";
      "https://h.test/a?secret=s&api-key=k&auth=a&jwt=j#section";
      "//u:p@h.test/a@b?x=1";
      "//h.test/a@b";
    ];
  print "custom params: %s"
    (Url.redact ~params:[ "x" ] "https://h.test/a?x=1&key=k")

(* A full jar: cookies from http, however many, push no Secure one out. *)
let () =
  print "== Cookie jar, Secure cookies in a full jar";
  let jar = Cookie.Jar.create () in
  let set url v = Cookie.Jar.store jar ~now:1000. ~url [ ("Set-Cookie", v) ] in
  let count url =
    match Cookie.Jar.header jar ~now:1001. ~url with
    | None -> 0
    | Some h -> List.length (String.split_on_char ';' h)
  in
  let sid url =
    match Cookie.Jar.header jar ~now:1001. ~url with
    | None -> false
    | Some h ->
        List.exists
          (fun c -> String.trim c = "sid=s")
          (String.split_on_char ';' h)
  in
  set "https://a.test/" "sid=s; Secure";
  for i = 1 to 60 do
    set "http://a.test/" (Printf.sprintf "c%d=x" i)
  done;
  print "one domain: %d cookies, sid kept: %b" (count "https://a.test/")
    (sid "https://a.test/");
  for i = 1 to 3100 do
    set (Printf.sprintf "http://h%d.test/" i) "c=x"
  done;
  print "the whole jar: sid kept: %b" (sid "https://a.test/")

(* The jar: no cookie from http in front of a Secure one; the __Secure- and
   __Host- prefixes; no Domain with a final dot. *)
let () =
  print "== Cookie jar, secure cookies and prefixes";
  let header jar url =
    Option.value (Cookie.Jar.header jar ~now:1001. ~url) ~default:"(none)"
  in
  let set jar url v =
    Cookie.Jar.store jar ~now:1000. ~url [ ("Set-Cookie", v) ]
  in
  let jar = Cookie.Jar.create () in
  set jar "https://a.test/" "sid=secure; Secure; Path=/";
  set jar "http://a.test/login/x" "sid=evil; Path=/login";
  set jar "http://a.test/login/x" "other=fine; Path=/login";
  print "http in front of a Secure cookie: %s"
    (header jar "https://a.test/login/y");
  set jar "https://a.test/login/x" "sid=newer; Secure; Path=/login";
  print "https may: %s" (header jar "https://a.test/login/y");
  List.iter
    (fun (url, v) ->
      let jar = Cookie.Jar.create () in
      set jar url v;
      print "%s from %s: %s" v url (header jar "https://a.test/"))
    [
      ("http://a.test/", "__Host-id=1");
      ("https://a.test/", "__Host-id=1");
      ("https://a.test/", "__Host-id=1; Secure; Path=/");
      ("https://a.test/", "__host-id=1; Secure; Path=/");
      ("https://a.test/", "__Host-id=1; Secure; Path=/; Domain=a.test");
      ("https://a.test/x/", "__Host-id=1; Secure; Path=/x");
      ("https://a.test/", "__Host-id=1; Secure");
      ("http://a.test/", "__Secure-id=1");
      ("https://a.test/", "__Secure-id=1");
      ("https://a.test/", "__Secure-id=1; Secure");
    ];
  let jar = Cookie.Jar.create ~public_suffix:(fun d -> d = "test") () in
  set jar "https://www.a.test./" "e=1; Domain=test.";
  set jar "https://www.a.test./" "f=1; Domain=a.test";
  print "Domain with a final dot, to another host: %s"
    (header jar "https://b.test./");
  print "and the host itself: %s" (header jar "https://www.a.test./")

let () =
  print "== Content_disposition.basename";
  List.iter
    (fun h ->
      let f = Content_disposition.filename h in
      print "%S -> %s" h
        (match f with
        | None -> "no filename"
        | Some f ->
            Printf.sprintf "%S, basename %s" f
              (match Content_disposition.basename f with
              | Some b -> Printf.sprintf "%S" b
              | None -> "refused")))
    [
      "attachment; filename*=UTF-8''..%2F..%2Fetc%2Fpasswd%00%0D%0Ax";
      "attachment; filename=\"C:\\\\x\\\\y.txt\"";
      "attachment; filename*=UTF-8''..%2F..%2Fetc%2Fpasswd";
      "attachment; filename=\"report.pdf\"";
      "attachment; filename*=utf-8''%ff";
      "attachment; filename=\"a/..\"";
      "attachment; filename*=UTF-8''r%C3%A9sum%C3%A9.txt";
    ]

let () =
  print "== Cookie names that are not tokens";
  List.iter
    (fun v ->
      print "%S: %s" v
        (match Cookie.parse ~now:0. ~url:"https://a.test/" v with
        | Some c -> Printf.sprintf "%S=%S" (Cookie.name c) (Cookie.value c)
        | None -> "refused"))
    [ "a[b]=1"; "a:b=2"; "a b=3"; "a\001b=4"; "=5"; "c=6" ]

(* The multipart parser that takes the body piece by piece gives what [parse]
   gives, wherever the body is cut. *)
let () =
  print "== Multipart.Parser";
  let run ?max_header_size ~cut body =
    let p = Multipart.Parser.create ?max_header_size ~boundary:"b-b" () in
    let parts = ref [] and buf = Buffer.create 16 in
    let event = function
      | Multipart.Parser.Part { name; filename; content_type } ->
          Buffer.clear buf;
          parts :=
            { Multipart.name; filename; content_type; data = "" } :: !parts
      | Data "" -> failwith "empty data"
      | Data s -> Buffer.add_string buf s
      | Part_end ->
          parts :=
            { (List.hd !parts) with data = Buffer.contents buf }
            :: List.tl !parts
    in
    let len = String.length body in
    let rec go off =
      if off >= len then
        Result.map (fun () -> List.rev !parts) (Multipart.Parser.finish p)
      else
        let n = min (max 1 (cut ())) (len - off) in
        match Multipart.Parser.feed p (String.sub body off n) with
        | Error m -> Error m
        | Ok l ->
            List.iter event l;
            go (off + n)
    in
    go 0
  in
  let rng = Random.State.make [| 7 |] in
  let int n = Random.State.int rng n in
  (* Bodies made of what parsers trip on. *)
  let bits =
    [|
      "\r\n";
      "--b-b";
      "\r\n--b-b";
      "--";
      "\r";
      "\n";
      "-";
      " ";
      "\t";
      "x";
      "--b-";
      "Content-Disposition: form-data; name=\"a\"";
      "\r\n\r\n";
      "a: b";
      "\r\n\
       --b-b\r\n\
       Content-Disposition: form-data; name=\"f\"; filename=\"g\"\r\n\
       Content-Type: text/plain\r\n\
       \r\n";
      "\r\n--b-b--";
      "\r\n--b-b--\r\n";
    |]
  in
  let same = ref 0 and valid = ref 0 in
  let total = 40_000 in
  for i = 1 to total do
    let body =
      (if i mod 2 = 0 then
         "--b-b\r\nContent-Disposition: form-data; name=\"a\"\r\n\r\n"
       else "")
      ^ String.concat "" (List.init (int 12) (fun _ -> bits.(int 17)))
      ^ if i mod 4 = 0 then "\r\n--b-b--" else ""
    in
    let whole = Multipart.parse ~boundary:"b-b" body in
    let pieces = run ~cut:(fun () -> 1 + int 9) body in
    let bytes = run ~cut:(fun () -> 1) body in
    let agree p =
      match (whole, p) with
      | Ok a, Ok b -> a = b
      | Error _, Error _ -> true
      | _ -> false
    in
    if Result.is_ok whole then incr valid;
    if agree pieces && agree bytes then incr same
    else
      print "%S: whole %b, pieces %b, bytes %b" body (Result.is_ok whole)
        (Result.is_ok pieces) (Result.is_ok bytes)
  done;
  print "the same as parse: %b, some valid: %b" (!same = total) (!valid > 1000);
  let show = function
    | Ok l -> Printf.sprintf "%d parts" (List.length l)
    | Error m -> m
  in
  let part = "--b-b\r\nContent-Disposition: form-data; name=\"a\"\r\n\r\n" in
  let cut () = 5 in
  print "cut short: %s" (show (run ~cut (part ^ "data")));
  print "no part: %s" (show (run ~cut "data"));
  print "headers too long: %s" (show (run ~cut ~max_header_size:10 part));
  print "padding too long: %s"
    (show (run ~cut ("--b-b" ^ String.make 2000 ' ' ^ "\r\n")));
  let p = Multipart.Parser.create ~boundary:"b-b" () in
  let feed s =
    match Multipart.Parser.feed p s with
    | Ok l -> Printf.sprintf "%d events" (List.length l)
    | Error m -> m
  in
  let a = feed (part ^ "x\r\n--b-b\r\nbad\r\n\r\n") in
  let b = feed "more" in
  print "events before an error: %s, then: %s" a b

let () =
  print "== the conditions of a request";
  let etag = "\"v1\"" and last_modified = 784111777.5 in
  let date = "Sun, 06 Nov 1994 08:49:37 GMT"
  and before = "Sun, 06 Nov 1994 08:49:36 GMT"
  and after = "Sun, 06 Nov 1994 08:49:38 GMT" in
  let check ?exists ?(etag = Some etag) ?(last_modified = Some last_modified)
      meth headers =
    print "%s %s%s: %s" (Method.to_string meth) (show headers)
      (if exists = Some false then ", nothing there" else "")
      (match Conditional.check ?exists ?etag ?last_modified meth headers with
      | `Proceed -> "proceed"
      | `Not_modified -> "304"
      | `Precondition_failed -> "412")
  in
  let inm v = [ ("If-None-Match", v) ] and im v = [ ("If-Match", v) ] in
  let ims v = [ ("If-Modified-Since", v) ]
  and ius v = [ ("If-Unmodified-Since", v) ] in
  check `GET [];
  List.iter
    (fun v -> check `GET (inm v))
    [ etag; "W/" ^ etag; "\"a,\", \"v1\""; "\"v2\""; "*"; "v1"; "" ];
  check `GET (inm "\"v2\"" @ inm etag);
  check `HEAD (inm etag);
  check `PUT (inm etag);
  check `PUT (inm "*");
  check ~exists:false `PUT (inm "*");
  check `OPTIONS (inm "*");
  List.iter (fun v -> check `GET (ims v)) [ before; date; after; "no date" ];
  check `PUT (ims after);
  check ~last_modified:None `GET (ims after);
  print "If-None-Match wins over the date";
  check `GET (inm "\"v2\"" @ ims after);
  List.iter
    (fun v -> check `PUT (im v))
    [ etag; "W/" ^ etag; "\"v2\", \"v1\""; "\"v2\""; "*"; "" ];
  print "a weak tag is never the same for If-Match";
  check ~etag:(Some "W/\"v1\"") `PUT (im "W/\"v1\"");
  check ~etag:None `PUT (im "\"v1\"");
  check ~exists:false `PUT (im "*");
  List.iter (fun v -> check `PUT (ius v)) [ before; date; after; "no date" ];
  print "If-Match wins over the date, and comes before If-None-Match";
  check `PUT (im etag @ ius before);
  check `GET (im etag @ inm etag);
  check `GET (im "\"v2\"" @ inm etag)

let () =
  print "== ranges";
  let result ~length = function
    | `Full -> "all"
    | `Unsatisfiable -> Range.unsatisfiable ~length
    | `Partial r ->
        Printf.sprintf "%s, %Ld bytes"
          (Range.content_range ~length r)
          (Range.length r)
  in
  let parse length v =
    print "%S of %Ld: %s" v length (result ~length (Range.parse ~length v))
  in
  List.iter (parse 100L)
    [
      "bytes=0-9";
      "bytes=90-";
      "bytes=90-200";
      "bytes=99-99";
      "bytes=100-";
      "bytes=-10";
      "bytes=-200";
      "bytes=-0";
      "Bytes= 0-0 ";
      "bytes=9-0";
      "bytes=0-1,5-6";
      "bytes=-";
      "bytes=";
      "bytes=a-b";
      "bytes=+1-2";
      "bytes=0x1-2";
      "bytes=--1";
      "lines=0-9";
      "0-9";
      "";
      "bytes=0-99999999999999999999";
      "bytes=99999999999999999999-";
      "bytes=-99999999999999999999";
      "bytes=9223372036854775807-9223372036854775807";
    ];
  List.iter (parse 0L) [ "bytes=0-"; "bytes=0-0"; "bytes=-5"; "bytes=-0" ];
  parse Int64.max_int "bytes=-1";
  (match Range.parse ~length:(-1L) "bytes=0-" with
  | exception Invalid_argument m -> print "%s" m
  | _ -> print "accepted");
  let etag = "\"v1\"" and last_modified = 784111777. in
  let request ?(etag = etag) ?(meth = `GET) headers =
    print "%s %s: %s" (Method.to_string meth) (show headers)
      (result ~length:100L
         (Range.of_request ~etag ~last_modified ~length:100L meth headers))
  in
  let range = ("Range", "bytes=0-9") in
  request [];
  request [ range ];
  request ~meth:`HEAD [ range ];
  request ~meth:`POST [ range ];
  request [ range; ("Range", "bytes=1-2") ];
  List.iter
    (fun v -> request [ range; ("If-Range", v) ])
    [
      etag;
      "\"v2\"";
      "W/\"v1\"";
      "Sun, 06 Nov 1994 08:49:37 GMT";
      "Sun, 06 Nov 1994 08:49:38 GMT";
      "no date";
    ];
  print "the current tag is weak";
  request ~etag:"W/\"v1\"" [ range; ("If-Range", "W/\"v1\"") ]

let () =
  print "== the headers that a proxy passes on";
  List.iter
    (fun h -> print "%s" (show (Headers.without_hop_by_hop h)))
    [
      [
        ("Host", "a");
        ("Connection", "close, X-One ,, host, Content-Length");
        ("Content-Length", "3");
        ("x-one", "1");
        ("X-Two", "2");
        ("connection", "x-three");
        ("X-Three", "3");
      ];
      [
        ("Keep-Alive", "timeout=5");
        ("Proxy-Connection", "keep-alive");
        ("TE", "trailers");
        ("Trailer", "x");
        ("Transfer-Encoding", "chunked");
        ("Upgrade", "h2c");
        ("Accept", "*/*");
      ];
    ]

let () =
  print "== multipart, from other clients";
  List.iter
    (fun ct ->
      print "%s: %s" ct
        (Option.value (Multipart.boundary_of_content_type ct) ~default:"none"))
    [
      "multipart/form-data; boundary===a=b";
      "multipart/form-data; charset=utf-8; Boundary=a=b; x=y";
      "multipart/form-data; boundary=\"==a=b\"";
      "multipart/form-data; x=\"; boundary=a=b\"; boundary=c";
      "multipart/form-data; boundary=a b";
      "multipart/form-data; boundary=";
    ];
  let whole body =
    match Multipart.parse ~boundary:"B" body with
    | Error m -> m
    | Ok l ->
        String.concat " "
          (List.map
             (fun (p : Multipart.part) ->
               Printf.sprintf "[%s|%s]" p.name
                 (Option.value p.filename ~default:"none"))
             l)
  in
  let by_piece body =
    let p = Multipart.Parser.create ~boundary:"B" () in
    let rec go i acc =
      if i = String.length body then
        match Multipart.Parser.finish p with
        | Ok () -> String.concat " " (List.rev acc)
        | Error m -> m
      else
        match Multipart.Parser.feed p (String.make 1 body.[i]) with
        | Error m -> m
        | Ok l ->
            go (i + 1)
              (List.fold_left
                 (fun acc -> function
                   | Multipart.Parser.Part { name; filename; _ } ->
                       Printf.sprintf "[%s|%s]" name
                         (Option.value filename ~default:"none")
                       :: acc
                   | Data _ | Part_end -> acc)
                 acc l)
    in
    go 0 []
  in
  let show_body label body =
    let a = whole body and b = by_piece body in
    print "%s: %s%s" label a (if a = b then "" else ", but by piece: " ^ b)
  in
  List.iter
    (fun params ->
      show_body params
        ("--B\r\nContent-Disposition: form-data; " ^ params
       ^ "\r\n\r\nv\r\n--B--\r\n"))
    [
      {|name="a\"b"|};
      {|name="a\"b"; filename="f"|};
      {|name="f"; filename="a\"; name=\"x.txt"|};
      {|name="a\"b"; filename="C:\\f"|};
      {|name="f"; filename="C:\\f"|};
      {|name="f"; filename="\\server\x"|};
      {|name="f"; filename="dir\"|};
      {|name="dir\"; filename="f"|};
      {|name="dir\"; filename="dir\"|};
      {|name=a; filename="b\"c"|};
      {|name="a\"b" x|};
    ];
  let part = "Content-Disposition: form-data; name=\"a\"\r\n\r\nv\r\n" in
  show_body "text after the first boundary" ("--Bx\r\n" ^ part ^ "--B--\r\n");
  show_body "the same, and another part"
    ("--Bx\r\n" ^ part ^ "--B\r\n" ^ part ^ "--B--\r\n");
  show_body "text before the first boundary"
    ("text\r\n--B\r\n" ^ part ^ "--B--\r\n");
  show_body "such a line in the data" ("--B\r\n" ^ part ^ "--Bx\r\n--B--\r\n");
  show_body "no part" "--B--\r\n"

let () =
  print "== multipart, a boundary with spaces, and a part without headers";
  List.iter
    (fun ct ->
      print "%S: %s" ct
        (match Multipart.boundary_of_content_type ct with
        | Some b -> Printf.sprintf "%S" b
        | None -> "none"))
    [
      "multipart/form-data; boundary=\"a b:c\"";
      "multipart/form-data; boundary=\"a \"";
      "multipart/form-data; boundary=\" \"";
    ];
  let boundary = "a b:c" in
  let part =
    { Multipart.name = "f"; filename = None; content_type = None; data = "v" }
  in
  let ct, body = Multipart.encode ~boundary [ part ] in
  print "%s: %b, %b" ct
    (Multipart.boundary_of_content_type ct = Some boundary)
    (Multipart.parse ~boundary body = Ok [ part ]);
  List.iter
    (fun body ->
      let p = Multipart.Parser.create ~boundary:"B" () in
      let by_piece =
        String.fold_left
          (fun r c ->
            match r with
            | Error _ -> r
            | Ok () ->
                Result.map ignore (Multipart.Parser.feed p (String.make 1 c)))
          (Ok ()) body
      in
      let show = function Ok _ -> "accepted" | Error m -> m in
      print "%S: %s; by piece: %s" body
        (show (Multipart.parse ~boundary:"B" body))
        (show (Result.bind by_piece (fun () -> Multipart.Parser.finish p))))
    [
      "--B\r\n\r\ny\r\n--B--\r\n";
      "--B\r\n\r\nContent-Disposition: form-data; name=a\r\n\r\nv\r\n--B--\r\n";
    ]

let () =
  print "== regression checks";
  (* Cross-scheme redirect http -> https must strip Host even with same host. *)
  (match
     Redirect.next Redirect.default
       {
         Redirect.meth = `GET;
         url = "http://a.test/x";
         headers = [ ("Host", "a.test"); ("X-Keep", "1") ];
         body = None;
       }
       ~status:302
       ~headers:[ ("location", "https://a.test/y") ]
   with
  | Ok (Some req) ->
      print "cross-scheme host stripped=%b keep=%b"
        (not (Headers.mem req.headers "host"))
        (Headers.get req.headers "x-keep" = Some "1")
  | _ -> print "cross-scheme redirect unexpected");
  (* Rate_limit: negative remaining is exhausted; non-finite floats rejected. *)
  let rl_neg =
    Rate_limit.of_headers ~now:100. [ ("X-RateLimit-Remaining", "-5") ]
  in
  let rl_inf =
    Rate_limit.of_headers ~now:100.
      [ ("RateLimit-Remaining", "1e400"); ("RateLimit-Reset", "1e400") ]
  in
  print "rl neg remaining=%s exhausted=%b; inf remaining=%b reset=%b"
    (match rl_neg.remaining with
    | Some x -> Printf.sprintf "%.0f" x
    | None -> "-")
    (Rate_limit.exhausted rl_neg)
    (Option.is_some rl_inf.remaining)
    (Option.is_some rl_inf.reset);
  print "date retry-after inf=%b"
    (Option.is_some (Date.retry_after ~now:100. "1e400"));
  (* SSE: standalone retry line is retained via Parser.retry. *)
  let p = Sse.Parser.create () in
  let evs = Result.get_ok (Sse.Parser.feed p "retry: 2500\n\n") in
  print "sse standalone retry events=%d retry=%s" (List.length evs)
    (match Sse.Parser.retry p with Some n -> string_of_int n | None -> "-");
  (* Multipart: reject CTL in part header value. *)
  let ctl_part =
    "--B\r\n\
     Content-Disposition: form-data; name=\"a\"\r\n\
     X-Foo: a\x00b\r\n\
     \r\n\
     v\r\n\
     --B--\r\n"
  in
  print "multipart ctl header rejected=%b"
    (Result.is_error (Multipart.parse ~boundary:"B" ctl_part));
  (* But a name or a filename may have some, as browsers write them. *)
  let part =
    {
      Multipart.name = "a\018b";
      filename = Some "\000\127";
      content_type = None;
      data = "v";
    }
  in
  print "multipart ctl name kept=%b"
    (Multipart.parse ~boundary:"B"
       (snd (Multipart.encode ~boundary:"B" [ part ]))
    = Ok [ part ]);
  (* Bare CR/LF at part header name or value boundary must not be trimmed away. *)
  let bad_lf_val =
    "--B\r\n\
     Content-Disposition: form-data; name=\"a\"\r\n\
     Content-Type:\n\
    \ text/plain\r\n\
     \r\n\
     v\r\n\
     --B--\r\n"
  and bad_cr_name =
    "--B\r\nContent-Disposition\r: form-data; name=\"a\"\r\n\r\nv\r\n--B--\r\n"
  in
  print "multipart boundary crlf rejected: val=%b name=%b"
    (Result.is_error (Multipart.parse ~boundary:"B" bad_lf_val))
    (Result.is_error (Multipart.parse ~boundary:"B" bad_cr_name))
