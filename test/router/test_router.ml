open Navette_kit
module C = Httpc.Client
module Client = C.Make (Vrun)
module S = Httpd.Server.Make (Vrun)
module Session = Httpc_session.Make (Client)
module App = Httpd_router.Make (S)

let return = Vrun.return
let ( let* ) = Vrun.bind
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
                 "seen" id
            |> App.Resp.with_links
                 [
                   {
                     Link.target = "/users/" ^ id ^ "/posts";
                     rel = [ "next" ];
                     params = [];
                   };
                 ]));
      App.post "/users/:id" (fun ctx ->
          let id = Option.value (App.Req.param ctx "id") ~default:"-" in
          let* body = App.Req.body_string ~max:64 ctx in
          match body with
          | Ok s -> return (App.Resp.text ~status:201 (id ^ ":" ^ s))
          | Error `Too_large -> return (App.Resp.text ~status:413 "too large")
          | Error (`Ended _) -> return (App.Resp.text ~status:400 "ended"));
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
            App.Middleware.bearer_auth ~realm:"admin" ~check:(fun tok ->
                return (tok = "secret-tok"));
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
            App.Middleware.basic_auth ~realm:"basic"
              ~check:(fun ~user ~password ->
                return (user = "bob" && password = "pw"));
          ]
        "/basic"
        [
          App.get "/me" (fun ctx ->
              match App.Req.basic_auth ctx with
              | Some (u, _) -> return (App.Resp.text ("hi " ^ u))
              | None -> return (App.Resp.text "none"));
        ];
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
          Session.request sess ?headers ?decompress `GET path (fun resp ->
              let* b = Client.Body.to_string resp.body in
              return (resp.status, resp.headers, b))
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
        Session.request sess `HEAD "/" (fun resp ->
            let* b = Client.Body.to_string resp.body in
            return
              ( resp.status,
                Option.value
                  (Headers.get resp.headers "content-length")
                  ~default:"-",
                b ))
      in
      (match r_head with
      | Ok (st, cl, Ok b) -> print "head-fallback: %d cl=%s body=%S" st cl b
      | _ -> print "head-fallback err");

      (* Automatic OPTIONS and 405 Method Not Allowed *)
      let* r_opt =
        Session.request sess `OPTIONS "/users/1" (fun resp ->
            return
              ( resp.status,
                Option.value (Headers.get resp.headers "allow") ~default:"-" ))
      in
      (match r_opt with
      | Ok (st, allow) -> print "options: %d allow=%s" st allow
      | _ -> print "options err");
      let* r_405 =
        Session.request sess `DELETE "/users/1" (fun resp ->
            return
              ( resp.status,
                Option.value (Headers.get resp.headers "allow") ~default:"-" ))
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
        Session.request sess
          ~body:(Form [ ("k", "hello world"); ("n", "1") ])
          `POST "/form"
          (fun resp ->
            let* b = Client.Body.to_string resp.body in
            return (resp.status, b))
      in
      (match r_form with
      | Ok (st, Ok b) -> print "form: %d %s" st b
      | _ -> print "form err");
      let* r_mp =
        Session.request sess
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
            let* b = Client.Body.to_string resp.body in
            return (resp.status, b))
      in
      (match r_mp with
      | Ok (st, Ok b) -> print "multipart: %d %s" st b
      | _ -> print "multipart err");

      (* max_body_size 413 *)
      let* r_big =
        Session.request sess
          ~body:
            (String { content_type = "text/plain"; data = String.make 300 'x' })
          `POST "/users/1"
          (fun resp ->
            let* b = Client.Body.to_string resp.body in
            return (resp.status, b))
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
        Session.request sess `GET "/admin/stats" (fun resp ->
            return
              ( resp.status,
                Option.value
                  (Headers.get resp.headers "www-authenticate")
                  ~default:"-" ))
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
        Session.request sess `GET "/basic/me" (fun resp ->
            return
              ( resp.status,
                Option.value
                  (Headers.get resp.headers "www-authenticate")
                  ~default:"-" ))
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
        Session.request sess
          ~headers:
            [
              ("Origin", "https://app.example.test");
              ("Access-Control-Request-Method", "POST");
              ("Access-Control-Request-Headers", "X-Custom");
            ]
          `OPTIONS "/users/1"
          (fun resp ->
            return
              ( resp.status,
                Option.value
                  (Headers.get resp.headers "access-control-allow-origin")
                  ~default:"-",
                Option.value
                  (Headers.get resp.headers "access-control-allow-credentials")
                  ~default:"-",
                Option.value
                  (Headers.get resp.headers "access-control-max-age")
                  ~default:"-" ))
      in
      (match r_cors1 with
      | Ok (st, acao, acac, ma) ->
          print "cors-preflight-ok: %d acao=%s cred=%s max-age=%s" st acao acac
            ma
      | _ -> print "cors-preflight-ok err");
      let* r_cors2 =
        Session.request sess
          ~headers:
            [
              ("Origin", "https://evil.example.test");
              ("Access-Control-Request-Method", "POST");
            ]
          `OPTIONS "/users/1"
          (fun resp -> return resp.status)
      in
      (match r_cors2 with
      | Ok st -> print "cors-preflight-denied: %d" st
      | _ -> print "cors-preflight-denied err");
      print "logged requests: %d" (List.length !logs);
      Client.close client;
      return ());
  Vrun.settle ()
