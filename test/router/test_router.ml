open Navette_kit
module C = Httpc.Client
module Client = C.Make (Vrun)
module S = Httpd.Server.Make (Vrun)
module Session = Httpc_session.Make (Client)
module App = Httpd_router.Make (S)

let return = Vrun.return
let ( let* ) = Vrun.bind

(* What [with_response]'s function returned, whatever it is. *)
let ok p =
  let* v = p in
  Vrun.return (Ok v)

(* The status and the body, for the tests that need no more. *)
let get_string s ?query ?headers ?max ?headers_timeout url =
  let* r = Session.request s ?query ?headers ?max ?headers_timeout `GET url in
  return
    (Result.map (fun (r : string Session.response_of) -> (r.status, r.body)) r)

let print fmt = Printf.printf (fmt ^^ "\n%!")

let serve_single server =
  Vrun.hosts :=
    fun _ ->
      Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve server sock))

let make_client ?(protocols = [ `Http1 ]) () =
  Client.create ~tls:C.No_tls
    ~config:
      { C.default_config with protocols; cleartext = C.Cleartext_anywhere }
    ()

let () =
  print "== router: params, wildcards, scopes, HEAD/OPTIONS/405, Req & Resp";
  Vrun.reset ();
  let logs = ref [] in
  let routes =
    [
      App.get "/" (fun _ -> return (App.Resp.text "home"));
      App.get "/users/:id" (fun ctx ->
          let id = Option.value (App.Req.param ctx "id") ~default:"-" in
          let q = Option.value (App.Req.query ctx "tab") ~default:"-" in
          let tags = String.concat "," (App.Req.query_all ctx "tag") in
          let ck = Option.value (App.Req.cookie ctx "sid") ~default:"-" in
          return
            (App.Resp.json
               (Printf.sprintf "{\"id\":%S,\"tab\":%S,\"tags\":%S,\"ck\":%S}" id
                  q tags ck)
            |> App.Resp.with_etag "\"u1\""
            |> App.Resp.with_header "last-modified"
                 "Sun, 06 Nov 1994 08:49:37 GMT"
            |> App.Resp.with_cookie ~path:"/" ~http_only:true ~same_site:`Lax
                 "seen"
                 (Pct.encode Pct.path_segment id)
            |> App.Resp.with_links
                 [
                   {
                     Link.target =
                       "/users/" ^ Pct.encode Pct.path_segment id ^ "/posts";
                     rel = [ "next" ];
                     params = [];
                   };
                 ]));
      App.post "/users/:id" (fun ctx ->
          let id = Option.value (App.Req.param ctx "id") ~default:"-" in
          let* body = App.Req.body_string ~max:64 ctx in
          match body with
          | Ok s -> return (App.Resp.text ~status:201 (id ^ ":" ^ s))
          | Error (`Too_large _) ->
              return (App.Resp.text ~status:413 "too large")
          | Error (`Timeout | `Closed _) ->
              return (App.Resp.text ~status:400 "ended"));
      App.get "/files/*path" (fun ctx ->
          let p = Option.value (App.Req.param ctx "path") ~default:"-" in
          return
            (App.Resp.bytes ~content_type:"text/plain" ("file:" ^ p)
            |> App.Resp.with_content_disposition
                 (Content_disposition.attachment ~filename:"doc.txt" ())));
      App.post "/form" (fun ctx ->
          let* res = App.Req.body_form ctx in
          match res with
          | Ok fields ->
              let s =
                String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) fields)
              in
              return (App.Resp.text s)
          | Error `Bad_media_type -> return (App.Resp.text ~status:415 "bad ct")
          | Error `Malformed -> return (App.Resp.text ~status:400 "bad form")
          | Error (`Body _) -> return (App.Resp.text ~status:400 "body err"));
      App.post "/upload" (fun ctx ->
          let* res = App.Req.body_multipart ctx in
          match res with
          | Ok parts ->
              let s =
                String.concat ";"
                  (List.map
                     (fun (p : Multipart.part) ->
                       Printf.sprintf "%s(%s)=%s" p.name
                         (Option.value p.filename ~default:"-")
                         p.data)
                     parts)
              in
              return (App.Resp.text s)
          | Error `Bad_media_type -> return (App.Resp.text ~status:415 "bad ct")
          | Error (`Malformed m) -> return (App.Resp.text ~status:400 m)
          | Error (`Body _) -> return (App.Resp.text ~status:400 "body err"));
      App.get "/boom" (fun _ -> failwith "kaboom");
      App.get "/compressible" (fun _ ->
          return (App.Resp.text (String.make 512 'z')));
      App.scope
        ~middlewares:
          [
            App.Middleware.bearer_auth
              ~is_secure:(fun _ -> true)
              ~realm:"admin"
              ~check:(fun tok ->
                return (Auth.constant_time_equal tok "secret-tok"));
          ]
        "/admin"
        [
          App.get "/stats" (fun ctx ->
              let tok = Option.value (App.Req.bearer_token ctx) ~default:"-" in
              return (App.Resp.text ("admin:" ^ tok)));
        ];
      App.scope
        ~middlewares:
          [
            App.Middleware.basic_auth
              ~is_secure:(fun _ -> true)
              ~realm:"basic"
              ~check:(fun ~user ~password ->
                return
                  (Auth.constant_time_equal user "bob"
                  && Auth.constant_time_equal password "pw"));
          ]
        "/basic"
        [
          App.get "/me" (fun ctx ->
              match App.Req.basic_auth ctx with
              | Some (u, _) -> return (App.Resp.text ("hi " ^ u))
              | None -> return (App.Resp.text "none"));
        ];
      App.scope "/trailing/"
        [
          App.get "/ok" (fun _ ->
              return
                (App.Resp.text "trailing-ok"
                |> App.Resp.clear_cookie ~path:"/" ~secure:true ~same_site:`None
                     "old"));
        ];
      App.get "/comma-etag" (fun _ ->
          return (App.Resp.text "v" |> App.Resp.with_etag "\"v1,2\""));
      App.scope
        ~middlewares:
          [
            (fun h req ->
              let* (resp : S.response) = h req in
              return (App.Resp.add_header "x-trace" "outer" resp));
          ]
        "/v1"
        [
          App.scope
            ~middlewares:
              [
                (fun h req ->
                  let* (resp : S.response) = h req in
                  return (App.Resp.add_header "x-trace" "inner" resp));
              ]
            "/sub"
            [
              App.get "/ord" (fun _ ->
                  return
                    (App.Resp.text "nested"
                    |> App.Resp.add_header "x-trace" "handler"));
            ];
        ];
      App.post "/stream-check" (fun ctx ->
          let* r = App.Req.body_string ~max:1024 ctx in
          match r with
          | Ok s ->
              return (App.Resp.text ("len:" ^ string_of_int (String.length s)))
          | Error (`Too_large _) ->
              return (App.Resp.text ~status:413 "stream too large")
          | Error (`Timeout | `Closed _) ->
              return (App.Resp.text ~status:400 "ended"));
    ]
  in
  let handler =
    App.to_handler
      ~not_found:(fun ctx ->
        return (App.Resp.not_found ~body:("missing:" ^ App.Req.path ctx) ()))
      routes
    |> App.Middleware.apply
         [
           App.Middleware.logger (fun req resp _dt ->
               logs :=
                 Printf.sprintf "%s %s -> %d"
                   (Method.to_string req.meth)
                   req.target resp.status
                 :: !logs);
           App.Middleware.recover (fun _req e ->
               return
                 (App.Resp.json ~status:500
                    (Printf.sprintf "{\"error\":%S}" (Printexc.to_string e))));
           App.Middleware.default_headers
             [ ("x-frame-options", "DENY"); ("x-powered-by", "navette") ];
           App.Middleware.cors ~origins:(`List [ "https://app.example.test" ])
             ~credentials:true ~max_age:600 ();
           App.Middleware.max_body_size 256;
           App.Middleware.conditional;
           App.Middleware.compress;
         ]
  in
  let srv = S.create () handler in
  serve_single srv;

  Vrun.run (fun () ->
      let client = make_client () in
      let jar = Cookie.Jar.create () in
      let sess =
        Session.create ~base_url:"http://app.example.test" ~cookies:jar
          ~boundary:(fun () -> "B1")
          ~now:Vrun.now client
      in
      let show_get label ?headers ?decompress path =
        let* r =
          Session.with_response sess ?headers ?decompress `GET path (fun resp ->
              ok
                (let* b = Client.Body.to_string resp.body in
                 return (resp.status, resp.headers, b)))
        in
        match r with
        | Ok (st, hs, Ok b) ->
            let shown =
              if String.length b > 80 then
                Printf.sprintf "<%d bytes>" (String.length b)
              else b
            in
            print "%s: %d ct=%s vary=%s body=%s" label st
              (Option.value (Headers.get hs "content-type") ~default:"-")
              (Option.value (Headers.get hs "vary") ~default:"-")
              shown;
            return hs
        | _ ->
            print "%s: ERR" label;
            return []
      in
      let* _ = show_get "home" "/" in
      let* hs =
        show_get "user"
          ~headers:[ ("Cookie", "sid=42") ]
          "/users/john%20doe?tab=bio&tag=a&tag=b"
      in
      print "user link=%s x-frame=%s set-cookie=%s"
        (Option.value (Headers.get hs "link") ~default:"-")
        (Option.value (Headers.get hs "x-frame-options") ~default:"-")
        (Option.value (Headers.get hs "set-cookie") ~default:"-");

      (* Conditional 304 via If-None-Match (weak match) and If-Modified-Since *)
      let* _ =
        show_get "304-etag"
          ~headers:[ ("If-None-Match", "W/\"u1\"") ]
          "/users/1"
      in
      let* _ =
        show_get "304-ims"
          ~headers:[ ("If-Modified-Since", "Sun, 06 Nov 1994 08:49:37 GMT") ]
          "/users/1"
      in
      let* _ =
        show_get "200-inm-miss"
          ~headers:[ ("If-None-Match", "\"other\"") ]
          "/users/1"
      in

      (* HEAD fallback to GET *)
      let* r_head =
        Session.with_response sess `HEAD "/" (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               return
                 ( resp.status,
                   Option.value
                     (Headers.get resp.headers "content-length")
                     ~default:"-",
                   b )))
      in
      (match r_head with
      | Ok (st, cl, Ok b) -> print "head-fallback: %d cl=%s body=%S" st cl b
      | _ -> print "head-fallback err");

      (* Automatic OPTIONS and 405 Method Not Allowed *)
      let* r_opt =
        Session.with_response sess `OPTIONS "/users/1" (fun resp ->
            ok
              (return
                 ( resp.status,
                   Option.value (Headers.get resp.headers "allow") ~default:"-"
                 )))
      in
      (match r_opt with
      | Ok (st, allow) -> print "options: %d allow=%s" st allow
      | _ -> print "options err");
      let* r_405 =
        Session.with_response sess `DELETE "/users/1" (fun resp ->
            ok
              (return
                 ( resp.status,
                   Option.value (Headers.get resp.headers "allow") ~default:"-"
                 )))
      in
      (match r_405 with
      | Ok (st, allow) -> print "405: %d allow=%s" st allow
      | _ -> print "405 err");

      (* Wildcard & Content-Disposition *)
      let* hs_f = show_get "wildcard" "/files/docs/a%20b/readme.txt" in
      print "wildcard cd=%s"
        (Option.value (Headers.get hs_f "content-disposition") ~default:"-");

      (* Form & Multipart parsing *)
      let* r_form =
        Session.with_response sess
          ~body:(Form [ ("k", "hello world"); ("n", "1") ])
          `POST "/form"
          (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               return (resp.status, b)))
      in
      (match r_form with
      | Ok (st, Ok b) -> print "form: %d %s" st b
      | _ -> print "form err");
      let* r_mp =
        Session.with_response sess
          ~body:
            (Multipart
               [
                 {
                   name = "a";
                   filename = None;
                   content_type = None;
                   data = "1";
                 };
                 {
                   name = "f";
                   filename = Some "x.txt";
                   content_type = Some "text/plain";
                   data = "hi";
                 };
               ])
          `POST "/upload"
          (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               return (resp.status, b)))
      in
      (match r_mp with
      | Ok (st, Ok b) -> print "multipart: %d %s" st b
      | _ -> print "multipart err");

      (* max_body_size 413 *)
      let* r_big =
        Session.with_response sess
          ~body:
            (String { content_type = "text/plain"; data = String.make 300 'x' })
          `POST "/users/1"
          (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               return (resp.status, b)))
      in
      (match r_big with
      | Ok (st, Ok b) -> print "max-body: %d %s" st b
      | _ -> print "max-body err");

      (* recover middleware *)
      let* _ = show_get "recover" "/boom" in

      (* compress middleware *)
      let* _ = show_get "compress" ~decompress:true "/compressible" in

      (* custom 404 *)
      let* _ = show_get "not-found" "/nope" in

      (* Scoped bearer_auth & basic_auth *)
      let* r_b1 =
        Session.with_response sess `GET "/admin/stats" (fun resp ->
            ok
              (return
                 ( resp.status,
                   Option.value
                     (Headers.get resp.headers "www-authenticate")
                     ~default:"-" )))
      in
      (match r_b1 with
      | Ok (st, wa) -> print "bearer-401: %d wa=%s" st wa
      | _ -> print "bearer-401 err");
      let* _ =
        show_get "bearer-ok"
          ~headers:[ ("Authorization", Auth.bearer "secret-tok") ]
          "/admin/stats"
      in
      let* r_ba1 =
        Session.with_response sess `GET "/basic/me" (fun resp ->
            ok
              (return
                 ( resp.status,
                   Option.value
                     (Headers.get resp.headers "www-authenticate")
                     ~default:"-" )))
      in
      (match r_ba1 with
      | Ok (st, wa) -> print "basic-401: %d wa=%s" st wa
      | _ -> print "basic-401 err");
      let* _ =
        show_get "basic-ok"
          ~headers:[ ("Authorization", Auth.basic ~user:"bob" ~password:"pw") ]
          "/basic/me"
      in

      (* CORS preflight (allowed & disallowed) + actual request *)
      let* r_cors1 =
        Session.with_response sess
          ~headers:
            [
              ("Origin", "https://app.example.test");
              ("Access-Control-Request-Method", "POST");
              ("Access-Control-Request-Headers", "X-Custom");
            ]
          `OPTIONS "/users/1"
          (fun resp ->
            ok
              (return
                 ( resp.status,
                   Option.value
                     (Headers.get resp.headers "access-control-allow-origin")
                     ~default:"-",
                   Option.value
                     (Headers.get resp.headers
                        "access-control-allow-credentials")
                     ~default:"-",
                   Option.value
                     (Headers.get resp.headers "access-control-max-age")
                     ~default:"-" )))
      in
      (match r_cors1 with
      | Ok (st, acao, acac, ma) ->
          print "cors-preflight-ok: %d acao=%s cred=%s max-age=%s" st acao acac
            ma
      | _ -> print "cors-preflight-ok err");
      let* r_cors2 =
        Session.with_response sess
          ~headers:
            [
              ("Origin", "https://evil.example.test");
              ("Access-Control-Request-Method", "POST");
            ]
          `OPTIONS "/users/1"
          (fun resp -> ok (return resp.status))
      in
      (match r_cors2 with
      | Ok st -> print "cors-preflight-denied: %d" st
      | _ -> print "cors-preflight-denied err");
      print "logged requests: %d" (List.length !logs);

      (* Review regression checks *)
      print "== router review edge cases";
      let cors_any_cred_rejected =
        try
          ignore (App.Middleware.cors ~credentials:true () : App.Middleware.t);
          false
        with Invalid_argument _ -> true
      in
      print "cors Any+credentials rejected: %b" cors_any_cred_rejected;
      (* Trailing slash scope + clear_cookie attributes *)
      let* hs_tr = show_get "trailing-scope" "/trailing/ok" in
      print "clear-cookie: %s"
        (Option.value (Headers.get hs_tr "set-cookie") ~default:"-");
      (* Scoped auth must NOT be bypassed by OPTIONS or 405 *)
      let* r_admin_opt =
        Session.with_response sess `OPTIONS "/admin/stats" (fun r ->
            ok (return r.status))
      in
      let* r_admin_405 =
        Session.with_response sess `POST "/admin/stats" (fun r ->
            ok (return r.status))
      in
      print "scoped auth OPTIONS=%d POST=%d"
        (Result.value r_admin_opt ~default:0)
        (Result.value r_admin_405 ~default:0);
      (* Conditional If-None-Match: * without ETag & quoted comma ETag & 304 keeps Set-Cookie *)
      let* _ =
        show_get "304-star-no-etag" ~headers:[ ("If-None-Match", "*") ] "/"
      in
      let* _ =
        show_get "304-comma-etag"
          ~headers:[ ("If-None-Match", "\"other\", \"v1,2\"") ]
          "/comma-etag"
      in
      let* hs_304 =
        show_get "304-keeps-cookie"
          ~headers:[ ("If-None-Match", "\"u1\"") ]
          "/users/1"
      in
      print "304 keeps set-cookie=%b link=%b"
        (Headers.mem hs_304 "set-cookie")
        (Headers.mem hs_304 "link");
      (* Chunked body without Content-Length still capped by max_body_size 256 *)
      let sent = ref false in
      let* r_chunked_big =
        Session.with_response sess
          ~body:
            (Stream
               {
                 content_type = "text/plain";
                 length = None;
                 next =
                   (fun () ->
                     if !sent then return None
                     else (
                       sent := true;
                       return (Some (String.make 300 'y'))));
                 release = ignore;
               })
          `POST "/stream-check"
          (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               return (resp.status, b)))
      in
      (match r_chunked_big with
      | Ok (st, Ok b) -> print "chunked max-body: %d %s" st b
      | _ -> print "chunked max-body err");
      (* Wildcard rejects invalid % escape and %00 *)
      let* r_bad_pct =
        Session.with_response sess `GET "/files/a/%ZZ" (fun r ->
            ok (return r.status))
      in
      let* r_nul_pct =
        Session.with_response sess `GET "/files/a/%00" (fun r ->
            ok (return r.status))
      in
      print "wildcard bad_pct=%d nul=%d"
        (Result.value r_bad_pct ~default:0)
        (Result.value r_nul_pct ~default:0);
      (* Nested scope middleware order: handler -> inner -> outer *)
      let* r_nest =
        Session.with_response sess `GET "/v1/sub/ord" (fun resp ->
            ok (return (resp.status, Headers.get_all resp.headers "x-trace")))
      in
      (match r_nest with
      | Ok (st, trace) ->
          print "nested scope order: %d trace=%s" st (String.concat ">" trace)
      | Error e -> print "nested scope err: %s" (Session.error_to_string e));
      (* Multiple If-None-Match headers over HTTP/2 *)
      let h2_client = make_client ~protocols:[ `Http2_cleartext ] () in
      let h2_sess =
        Session.create ~base_url:"http://app.example.test" ~now:Vrun.now
          h2_client
      in
      let* r_h2_inm =
        Session.with_response h2_sess
          ~headers:
            [ ("If-None-Match", "\"miss\""); ("If-None-Match", "\"u1\"") ]
          `GET "/users/1"
          (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               return (resp.status, Result.value b ~default:"ERR")))
      in
      (match r_h2_inm with
      | Ok (st, b) -> print "h2 multi-inm: %d body=%S" st b
      | Error e -> print "h2 multi-inm err: %s" (Session.error_to_string e));
      Client.close h2_client;
      Client.close client;
      return ());
  Vrun.settle ()

let () =
  print "== router: one handler for each request, whatever its form";
  Vrun.reset ();
  let text s _ = return (App.Resp.text s) in
  let show ctx =
    return
      (App.Resp.text
         ("any:"
         ^ Option.value (App.Req.param ctx "p") ~default:"-"
         ^ ":" ^ App.Req.path ctx))
  in
  let deny _ _ = return (App.Resp.text ~status:401 "denied") in
  (* Allows two requests, counted when the middleware is applied. *)
  let limit handler =
    let n = ref 0 in
    fun req ->
      incr n;
      if !n > 2 then return (App.Resp.text ~status:429 "limited")
      else handler req
  in
  let trace name handler req =
    let* resp = handler req in
    return (App.Resp.add_header "x-trace" name resp)
  in
  let move (req : S.request) = { req with target = "/open" } in
  let app =
    App.to_handler
      [
        App.scope ~middlewares:[ deny ] "/admin"
          [ App.get "/*p" (text "secret") ];
        App.scope ~middlewares:[ limit ] "/limited"
          [ App.get "/a" (text "a"); App.get "/b" (text "b") ];
        App.scope
          ~middlewares:[ trace "outer" ]
          "/t"
          [
            App.scope
              ~middlewares:[ trace "inner" ]
              "/:id"
              [
                App.get "/x" (fun ctx ->
                    return
                      (App.Resp.text
                         (Option.value (App.Req.param ctx "id") ~default:"-")));
              ];
          ];
        App.scope
          ~middlewares:[ (fun handler req -> handler (move req)) ]
          "/moved"
          [ App.get "/" (text "moved") ];
        App.get "/open" (text "open");
        App.get "/page" (text "page");
        App.get "/a%20b" (text "space");
        App.get "/100%" (text "percent");
        App.get "/%2541" (text "literal %41");
        App.get "/A" (text "letter A");
        App.get "/late" (text "late");
        App.any "/*p" show;
        App.head "/late" (fun _ -> return (App.Resp.empty ~status:299 ()));
      ]
  in
  Vrun.run (fun () ->
      let call ?(meth = `GET) target =
        let sent = ref None in
        serve_single
          (S.create () (fun req ->
               let* resp = app { req with target } in
               sent := Some resp;
               return resp));
        let client = make_client () in
        let* r =
          Client.with_response client meth "http://app.example.test/"
            (fun resp ->
              ok
                (let* b = Client.Body.to_string resp.body in
                 return
                   (resp.status, Result.value b ~default:"ERR", resp.headers)))
        in
        (match r with
        | Ok (status, b, headers) ->
            print "%s %s: %d %S%s" (Method.to_string meth) target status b
              (match Headers.get_all headers "x-trace" with
              | [] -> ""
              | l -> " trace=" ^ String.concat ">" l)
        | Error e -> print "%s: %s" target (C.error_to_string e));
        Client.close client;
        return ()
      in
      let rec each = function
        | [] -> return ()
        | (meth, target) :: rest ->
            let* () = call ~meth target in
            each rest
      in
      each
        [
          (* The encoding of a literal does not get around its scope. *)
          (`GET, "/admin/k");
          (`GET, "/%61dmin/k");
          (`GET, "/a%20b");
          (`GET, "/100%");
          (`GET, "/%2541");
          (`GET, "/%41");
          (`GET, "/A");
          (* The scope's middleware is applied once, for all its routes. *)
          (`GET, "/limited/a");
          (`GET, "/limited/b");
          (`GET, "/limited/a");
          (`POST, "/limited/a");
          (`GET, "/t/7/x");
          (* A middleware that sends the request out of its scope. *)
          (`GET, "/moved");
          (* HEAD goes where GET does. *)
          (`GET, "/page");
          (`HEAD, "/page");
          (`HEAD, "/late");
          (* The absolute form. *)
          (`GET, "http://app.example.test/page?q=1");
          (`GET, "HTTP://app.example.test/other?q=1");
          (`GET, "http://app.example.test/admin/k");
        ]);
  Vrun.settle ()

(* A 304 replaces the response: its stream is released, without a call to
   [next], and its [on_sent] is told of the 304. *)
let () =
  print "== router: conditional, the stream of a response that it drops";
  Vrun.reset ();
  let asked = ref 0 and released = ref 0 in
  let app =
    App.to_handler
      ~not_found:(fun _ -> return (App.Resp.not_found ()))
      [
        App.scope
          ~middlewares:[ App.Middleware.conditional ]
          ""
          [
            App.get "/" (fun _ ->
                let next () =
                  incr asked;
                  return None
                in
                return
                  (S.response
                     ~headers:[ ("etag", "\"v1\"") ]
                     ~on_sent:(fun sent ->
                       print "on_sent: %d, complete: %b" sent.status
                         sent.complete)
                     200
                     (S.stream ~release:(fun () -> incr released) next)));
          ];
      ]
  in
  serve_single (S.create () app);
  Vrun.run (fun () ->
      let client = make_client () in
      let* r =
        Client.with_response client
          ~headers:[ ("if-none-match", "\"v1\"") ]
          `GET "http://app.example.test/"
          (fun resp -> ok (return resp.status))
      in
      (match r with
      | Ok status ->
          print "status %d, next: %d, released: %d" status !asked !released
      | Error e -> print "%s" (C.error_to_string e));
      Client.close client;
      return ());
  Vrun.settle ()

(* A path that no route takes goes through the middleware of the scopes that
   it is under. *)
let () =
  print "== router: not found, under a scope";
  Vrun.reset ();
  let text s _ = return (App.Resp.text s) in
  let deny _ _ = return (App.Resp.text ~status:401 "denied") in
  let trace name handler req =
    let* resp = handler req in
    return (App.Resp.add_header "x-trace" name resp)
  in
  let app =
    App.to_handler
      [
        App.scope ~middlewares:[ deny ] "/admin" [ App.get "/keys" (text "k") ];
        App.scope
          ~middlewares:[ trace "outer" ]
          "/t"
          [
            App.scope
              ~middlewares:[ trace "inner" ]
              "/:id"
              [ App.get "/x" (text "x") ];
          ];
        App.scope
          ~middlewares:[ trace "first" ]
          "/same"
          [ App.get "/1" (text "1") ];
        App.scope
          ~middlewares:[ trace "second" ]
          "/same"
          [ App.get "/2" (text "2") ];
        App.scope ~middlewares:[ trace "none" ] "/empty" [];
        App.scope
          ~middlewares:[ trace "percent" ]
          "/%2541"
          [ App.get "/x" (text "x") ];
        App.scope
          ~middlewares:[ trace "letter" ]
          "/A"
          [ App.get "/x" (text "x") ];
        App.get "/users" (text "users");
      ]
  in
  serve_single (S.create () app);
  Vrun.run (fun () ->
      let client = make_client () in
      let call target =
        let* r =
          Client.with_response client `GET ("http://app.example.test" ^ target)
            (fun resp ->
              ok
                (return
                   ( resp.status,
                     String.concat ">" (Headers.get_all resp.headers "x-trace")
                   )))
        in
        (match r with
        | Ok (status, trace) ->
            print "GET %s: %d%s" target status
              (if trace = "" then "" else " trace=" ^ trace)
        | Error e -> print "%s: %s" target (C.error_to_string e));
        return ()
      in
      let* () =
        List.fold_left
          (fun acc target ->
            let* () = acc in
            call target)
          (return ())
          [
            "/admin/keys";
            "/admin/nope";
            "/admin";
            "/admin/";
            "/%61dmin/nope";
            "/adminx";
            "/%2541/nope";
            "/%41/nope";
            "/t/7/x";
            "/t/7/nope";
            "/t/7";
            "/t";
            "/same/3";
            "/empty/1";
            "/users";
            "/users/";
            "//users";
            "/Users";
          ]
      in
      Client.close client;
      return ());
  Vrun.settle ()

let () =
  print "== router: require_https";
  Vrun.reset ();
  let ok _ = return (App.Resp.text "ok") in
  let auth ?is_secure () =
    App.Middleware.bearer_auth ?is_secure ~realm:"api" ~check:(fun tok ->
        print "  check";
        return (Auth.constant_time_equal tok "good"))
  in
  let forwarded_https (req : S.request) =
    Headers.get req.headers "x-forwarded-proto" = Some "https"
  in
  let on_refused (req : S.request) =
    print "  refused: %s"
      (Option.value (Headers.get req.headers "authorization") ~default:"-");
    return ()
  in
  (* As if the connection was over TLS. *)
  let over_tls handler (req : S.request) = handler { req with https = true } in
  let app =
    App.to_handler
      [
        App.scope
          ~middlewares:[ App.Middleware.require_https ~on_refused (); auth () ]
          "/api"
          [ App.get "/x" ok ];
        App.scope
          ~middlewares:[ over_tls; App.Middleware.require_https (); auth () ]
          "/tls"
          [ App.get "/x" ok ];
        App.scope
          ~middlewares:
            [
              App.Middleware.require_https ~is_secure:forwarded_https ();
              auth ~is_secure:forwarded_https ();
            ]
          "/proxied"
          [ App.get "/x" ok ];
        App.scope ~middlewares:[ auth () ] "/bearer" [ App.get "/x" ok ];
        App.scope
          ~middlewares:
            [
              App.Middleware.basic_auth ~realm:"b"
                ~check:(fun ~user:_ ~password:_ ->
                  print "  check";
                  return true);
            ]
          "/basic"
          [ App.get "/x" ok ];
        App.get "/open" ok;
      ]
  in
  serve_single (S.create () app);
  Vrun.run (fun () ->
      let client = make_client () in
      let call (target, headers) =
        let* r =
          Client.with_response client ~headers `GET
            ("http://app.example.test" ^ target) (fun resp ->
              let* body = Client.Body.to_string resp.body in
              return (Result.map (fun body -> (resp.Client.status, body)) body))
        in
        (match r with
        | Ok (status, body) -> print "GET %s: %d %s" target status body
        | Error e -> print "%s: %s" target (C.error_to_string e));
        return ()
      in
      let good = ("authorization", "Bearer good") in
      let bad = ("authorization", "Bearer bad") in
      let proto p = ("x-forwarded-proto", p) in
      let* () =
        List.fold_left
          (fun acc c ->
            let* () = acc in
            call c)
          (return ())
          [
            ("/api/x", [ good ]);
            ("/api/x", [ bad ]);
            ("/api/x", []);
            ("/api/nope", [ good ]);
            ("/api/x", [ good; proto "https" ]);
            ("/tls/x", [ good ]);
            ("/tls/x", [ bad ]);
            ("/proxied/x", [ good; proto "https" ]);
            ("/proxied/x", [ good; proto "http" ]);
            ("/proxied/x", [ good ]);
            ("/bearer/x", [ good ]);
            ("/bearer/x", [ bad ]);
            ("/bearer/x", []);
            ("/basic/x", [ ("authorization", "Basic Ym9iOnB3") ]);
            ("/basic/x", []);
            ("/open", []);
          ]
      in
      Client.close client;
      return ());
  Vrun.settle ()

let () =
  print "== router: behind a proxy that runs TLS";
  let app =
    App.to_handler
      [
        App.scope
          ~middlewares:
            [
              App.Middleware.bearer_auth ~realm:"api" ~check:(fun tok ->
                  return (Auth.constant_time_equal tok "good"));
            ]
          "/api"
          [
            App.get "/x" (fun ctx ->
                return
                  (App.Resp.text
                     (Printf.sprintf "https=%b" (App.Req.raw ctx).https)));
          ];
      ]
  in
  let run name tls_proxy protocols cases =
    Vrun.reset ();
    serve_single
      (S.create ~config:{ Httpd.Server.default_config with tls_proxy } () app);
    Vrun.run (fun () ->
        let client = make_client ~protocols () in
        let call values =
          let* r =
            Client.with_response client
              ~headers:
                (("authorization", "Bearer good")
                :: List.map (fun v -> ("X-Forwarded-Proto", v)) values)
              `GET "http://app.example.test/api/x"
              (fun resp ->
                ok
                  (let* body = Client.Body.to_string resp.body in
                   return (resp.status, Result.value body ~default:"(error)")))
          in
          (match r with
          | Ok (status, body) ->
              print "%s [%s]: %d %s" name
                (String.concat " | " values)
                status body
          | Error e -> print "%s: %s" name (C.error_to_string e));
          return ()
        in
        let* () =
          List.fold_left
            (fun acc c ->
              let* () = acc in
              call c)
            (return ()) cases
        in
        Client.close client;
        return ());
    Vrun.settle ()
  in
  let header = Httpd.Server.Proto_header "x-forwarded-proto" in
  run "none" No_tls_proxy [ `Http1 ] [ []; [ "https" ] ];
  run "https only" Https_only [ `Http1 ] [ []; [ "http" ] ];
  run "header" header [ `Http1 ]
    [
      [];
      [ "https" ];
      [ "HTTPS" ];
      [ "http" ];
      [ "" ];
      [ "https, http" ];
      [ "https"; "http" ];
      [ "https, https" ];
      [ "wss" ];
      [ "ws" ];
      [ "wss, ws" ];
    ];
  run "header, HTTP/2" header [ `Http2_cleartext ] [ [ "https" ]; [ "http" ] ];
  print "invalid header name: %s"
    (match
       S.create
         ~config:
           { Httpd.Server.default_config with tls_proxy = Proto_header "a b" }
         () app
     with
    | _ -> "accepted"
    | exception Invalid_argument m -> m)

(* A failed logger discards the handler's response. Its stream is released
   before the error reaches the server, even if release itself raises. *)
let () =
  print "== router: a failed logger";
  Vrun.reset ();
  let released = ref 0 and asked = ref 0 in
  let logger =
    App.Middleware.logger (fun req _ _ ->
        if req.target <> "/ok" then failwith "log failed")
  in
  let app =
    logger (fun req ->
        let release () =
          incr released;
          if req.target = "/both" then failwith "release failed"
        in
        let next () =
          incr asked;
          return None
        in
        return (S.response 200 (S.stream ~release next)))
  in
  serve_single
    (S.create
       ~on_error:(fun _ e _ -> print "  %s" (Printexc.to_string e))
       () app);
  Vrun.run (fun () ->
      let client = make_client () in
      let s = Session.create ~base_url:"http://app.test/" client in
      let call path =
        let* r = get_string s path in
        print "%s: %d, next: %d, released: %d" path
          (fst (Result.get_ok r))
          !asked !released;
        return ()
      in
      let* () = call "/fail" in
      let* () = call "/both" in
      let* () = call "/ok" in
      Client.close client;
      return ());
  Vrun.settle ()

(* Regression: deepest enclosing scope wins on 404, CORS without Origin and
   multiple request headers, and 405 Content-Type. *)
let () =
  print "== router: enclosing depth, cors, and 405";
  Vrun.reset ();
  let root_mw next req =
    let* resp = next req in
    return (App.Resp.with_header "x-scope" "root" resp)
  in
  let admin_auth next (req : S.request) =
    if Navette_kit.Headers.get req.headers "x-admin" = Some "1" then next req
    else return (App.Resp.text ~status:401 "unauthorized")
  in
  let routes =
    [
      App.scope "" ~middlewares:[ root_mw ]
        [ App.get "/health" (fun _ -> return (App.Resp.text "ok")) ];
      App.scope "/admin" ~middlewares:[ admin_auth ]
        [ App.get "/secret" (fun _ -> return (App.Resp.text "secret")) ];
    ]
  in
  let app =
    App.to_handler routes
    |> App.Middleware.cors ~origins:`Any ~headers:[]
         ~expose_headers:[ "X-Req-Id" ] ()
  in
  let invalid f =
    try
      ignore (f ());
      false
    with Invalid_argument _ -> true
  in
  print "cors rejects neg max_age=%b crlf origin=%b"
    (invalid (fun () -> App.Middleware.cors ~max_age:(-1) ()))
    (invalid (fun () ->
         App.Middleware.cors ~origins:(`List [ "https://a\r\nb" ]) ()));
  serve_single (S.create () app);
  Vrun.run (fun () ->
      let client = make_client () in
      let call ?(headers = []) meth path =
        let* r =
          Client.with_response client ~headers meth ("http://app.test" ^ path)
            (fun resp ->
              ok
                (let* b = Client.Body.to_string resp.body in
                 return (resp.status, resp.headers, Result.value b ~default:"")))
        in
        match r with
        | Ok (st, hs, body) -> return (st, hs, body)
        | Error e -> failwith (C.error_to_string e)
      in
      let* st, _, body = call `GET "/admin/missing" in
      print "admin 404 protected: %d %s" st body;
      let* st, hs, _ = call `GET "/health" in
      print "cors no-origin acao: %d %s expose=%s" st
        (Option.value
           (Navette_kit.Headers.get hs "access-control-allow-origin")
           ~default:"-")
        (Option.value
           (Navette_kit.Headers.get hs "access-control-expose-headers")
           ~default:"-");
      let* st, hs, _ =
        call `OPTIONS "/health"
          ~headers:
            [
              ("Origin", "https://x.test");
              ("Access-Control-Request-Method", "GET");
              ("Access-Control-Request-Headers", "X-One, X-Two");
            ]
      in
      print "cors preflight acah: %d %s" st
        (Option.value
           (Navette_kit.Headers.get hs "access-control-allow-headers")
           ~default:"-");
      let* st, hs, _ = call `POST "/health" in
      print "405 ct: %d %s" st
        (Option.value (Navette_kit.Headers.get hs "content-type") ~default:"-");
      Client.close client;
      return ());
  Vrun.settle ()

(* The Allow header tells of the routes behind the same middleware only. *)
let () =
  print "== router: Allow, routes of a path in several scopes";
  Vrun.reset ();
  let mw next req = next req in
  let ok_ _ = return (App.Resp.text "ok") in
  let routes =
    [
      App.scope "" ~middlewares:[ mw ]
        [ App.get "/x" ok_; App.put "/x" ok_; App.get "/y" ok_ ];
      App.post "/x" ok_;
    ]
  in
  serve_single (S.create () (App.to_handler routes));
  Vrun.run (fun () ->
      let client = make_client () in
      let call meth =
        let* r = Client.request client meth "http://app.test/x" in
        (match r with
        | Ok r ->
            print "%s /x: %d, allow: %s"
              (Navette_kit.Method.to_string meth)
              r.Client.status
              (Option.value
                 (Navette_kit.Headers.get r.headers "allow")
                 ~default:"-")
        | Error e -> print "%s" (C.error_to_string e));
        return ()
      in
      let* () = call `POST in
      let* () = call `DELETE in
      let* () = call `OPTIONS in
      Client.close client;
      return ());
  Vrun.settle ()
