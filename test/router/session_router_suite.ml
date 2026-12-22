(* Shared end-to-end integration suite exercising Httpc_session + Httpd_router
   over real driver sockets, timers (Io.sleep), TLS/HTTP/2, and Body.set_limit. *)

open Navette_kit

module Make (C : Httpc.Client.S) (S : Httpd.Server.S) = struct
  module Session = Httpc_session.Make (C)
  module App = Httpd_router.Make (S)

  let c_ret = C.Io.return
  let ( let* ) = C.Io.bind
  let s_ret = S.Io.return
  let ( let+ ) = S.Io.bind
  let print fmt = Printf.printf (fmt ^^ "\n%!")
  let proto_str = function `Http1 -> "http1" | `Http2 -> "http2"

  let make_handler ?(on_slow_retry = ignore) () =
    let flaky_hits = ref 0 in
    let routes =
      [
        App.get "/slow-retry" (fun _ ->
            on_slow_retry ();
            s_ret
              (App.Resp.text ~status:503
                 ~headers:[ ("retry-after", "10") ]
                 "slow-retry"));
        App.get "/hello/:name" (fun ctx ->
            let name = Option.value (App.Req.param ctx "name") ~default:"-" in
            let p = proto_str (App.Req.raw ctx).protocol in
            s_ret
              (App.Resp.json
                 (Printf.sprintf "{\"hello\":%S,\"proto\":%S}" name p)
              |> App.Resp.with_etag "\"h1\""
              |> App.Resp.with_cookie ~path:"/" ~secure:false ~http_only:true
                   "greeted"
                   (Pct.encode Pct.path_segment name)));
        App.get "/login" (fun ctx ->
            let secure = (App.Req.raw ctx).https in
            s_ret
              (App.Resp.redirect "/whoami"
              |> App.Resp.with_cookie ~path:"/" ~secure ~http_only:true "sid"
                   "tok42"));
        App.get "/whoami" (fun ctx ->
            let sid = Option.value (App.Req.cookie ctx "sid") ~default:"-" in
            let p = proto_str (App.Req.raw ctx).protocol in
            s_ret (App.Resp.text (Printf.sprintf "%s:%s" p sid)));
        App.get "/flaky" (fun _ ->
            incr flaky_hits;
            if !flaky_hits = 1 then
              s_ret
                (App.Resp.text ~status:503
                   ~headers:[ ("retry-after", "0") ]
                   "busy-1")
            else if !flaky_hits = 2 then
              s_ret (App.Resp.text ~status:503 "busy-2")
            else s_ret (App.Resp.text "recovered"));
        App.post "/upload" (fun ctx ->
            let+ res = App.Req.body_multipart ~max:4096 ctx in
            match res with
            | Ok parts ->
                let desc =
                  String.concat ","
                    (List.map
                       (fun (p : Multipart.part) -> p.name ^ "=" ^ p.data)
                       parts)
                in
                s_ret (App.Resp.text desc)
            | Error (`Body `Too_large) ->
                s_ret (App.Resp.text ~status:413 "too large")
            | Error (`Body (`Ended _)) ->
                s_ret (App.Resp.text ~status:400 "ended")
            | Error `Bad_media_type ->
                s_ret (App.Resp.text ~status:415 "bad ct")
            | Error (`Malformed m) -> s_ret (App.Resp.text ~status:400 m));
        App.post "/stream" (fun ctx ->
            let+ res = App.Req.body_string ~max:4096 ctx in
            match res with
            | Ok s ->
                s_ret (App.Resp.text ("len=" ^ string_of_int (String.length s)))
            | Error `Too_large ->
                s_ret (App.Resp.text ~status:413 "stream too large")
            | Error (`Ended _) -> s_ret (App.Resp.text ~status:400 "ended"));
        App.scope
          ~middlewares:
            [
              App.Middleware.bearer_auth
                ~is_secure:(fun _ -> true)
                ~realm:"api"
                ~check:(fun tok ->
                  s_ret (Auth.constant_time_equal tok "s3cr3t"));
            ]
          "/secret/"
          [ App.get "/data" (fun _ -> s_ret (App.Resp.text "classified")) ];
      ]
    in
    App.to_handler routes
    |> App.Middleware.apply
         [
           App.Middleware.recover (fun _req e ->
               s_ret (App.Resp.text ~status:500 (Printexc.to_string e)));
           App.Middleware.cors ~origins:(`List [ "https://ok.test" ])
             ~credentials:true ();
           App.Middleware.max_body_size 256;
           App.Middleware.conditional;
           App.Middleware.compress;
         ]

  let run ~label ~base_url client =
    print "== %s" label;
    let jar = Cookie.Jar.create () in
    let sess =
      Session.create ~base_url ~cookies:jar ~retries:3 ~retry_base:0.02
        ~retry_cap:0.5 ~jitter:Fun.id client
    in
    (* 1. Path param + ETag 200 -> 304 preserving Set-Cookie *)
    let* r1 = Session.get_string sess "/hello/alice" in
    (match r1 with
    | Ok (st, b) -> print "hello: %d %s" st b
    | Error e -> print "hello err: %s" (Session.error_to_string e));
    let* r304 =
      Session.request sess
        ~headers:[ ("If-None-Match", "W/\"h1\"") ]
        `GET "/hello/alice"
        (fun resp ->
          let* b = C.Body.to_string resp.body in
          c_ret
            ( resp.status,
              Headers.mem resp.headers "set-cookie",
              Result.value b ~default:"ERR" ))
    in
    (match r304 with
    | Ok (st, has_sc, b) -> print "304: %d set-cookie=%b body=%S" st has_sc b
    | Error e -> print "304 err: %s" (Session.error_to_string e));

    (* 2. Cookie jar across 302 redirect *)
    let* r_login = Session.get_string sess "/login" in
    (match r_login with
    | Ok (st, b) -> print "login->whoami: %d %s" st b
    | Error e -> print "login err: %s" (Session.error_to_string e));

    (* 3. Real Io.sleep retry on 503 (Retry-After: 0 then 0.02s backoff) *)
    let* r_flaky = Session.get_string sess "/flaky" in
    (match r_flaky with
    | Ok (st, b) -> print "flaky-retry: %d %s" st b
    | Error e -> print "flaky err: %s" (Session.error_to_string e));

    (* 4. Scoped bearer auth (trailing slash + OPTIONS not bypassed) *)
    let* r_s401 = Session.get_string sess "/secret/data" in
    let* r_sopt =
      Session.request sess `OPTIONS "/secret/data" (fun r -> c_ret r.status)
    in
    let* r_sok =
      Session.get_string sess
        ~headers:[ ("Authorization", Auth.bearer "s3cr3t") ]
        "/secret/data"
    in
    print "secret: get=%d opt=%d ok=%s"
      (match r_s401 with Ok (st, _) -> st | Error _ -> 0)
      (Result.value r_sopt ~default:0)
      (match r_sok with
      | Ok (st, b) -> Printf.sprintf "%d:%s" st b
      | Error e -> Session.error_to_string e);

    (* 5. Small multipart upload succeeds *)
    let* r_up =
      Session.request sess
        ~body:
          (Multipart
             [
               { name = "k"; filename = None; content_type = None; data = "v" };
             ])
        `POST "/upload"
        (fun resp ->
          let* b = C.Body.to_string resp.body in
          c_ret (resp.status, Result.value b ~default:"ERR"))
    in
    (match r_up with
    | Ok (st, b) -> print "multipart: %d %s" st b
    | Error e -> print "multipart err: %s" (Session.error_to_string e));

    (* 6. Streaming body > 256 bytes without Content-Length capped by Body.set_limit *)
    let sent = ref false in
    let* r_big =
      Session.request sess
        ~body:
          (Stream
             {
               content_type = "text/plain";
               length = None;
               next =
                 (fun () ->
                   if !sent then c_ret None
                   else (
                     sent := true;
                     c_ret (Some (String.make 300 'x'))));
             })
        `POST "/stream"
        (fun resp ->
          let* b = C.Body.to_string resp.body in
          c_ret (resp.status, Result.value b ~default:"ERR"))
    in
    (match r_big with
    | Ok (st, b) -> print "stream-limit: %d %s" st b
    | Error e -> print "stream-limit err: %s" (Session.error_to_string e));

    (* 7. CORS allowed & denied preflight *)
    let* r_c1 =
      Session.request sess
        ~headers:
          [
            ("Origin", "https://ok.test");
            ("Access-Control-Request-Method", "POST");
          ]
        `OPTIONS "/upload"
        (fun r ->
          c_ret
            ( r.status,
              Option.value
                (Headers.get r.headers "access-control-allow-origin")
                ~default:"-" ))
    in
    let* r_c2 =
      Session.request sess
        ~headers:
          [
            ("Origin", "https://bad.test");
            ("Access-Control-Request-Method", "POST");
          ]
        `OPTIONS "/upload"
        (fun r -> c_ret r.status)
    in
    print "cors: ok=%s denied=%d"
      (match r_c1 with
      | Ok (st, ao) -> Printf.sprintf "%d:%s" st ao
      | Error _ -> "ERR")
      (Result.value r_c2 ~default:0);
    c_ret ()
end
