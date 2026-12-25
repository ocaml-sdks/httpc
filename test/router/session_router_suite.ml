(* Shared end-to-end integration suite exercising Httpc_session + Httpd_router
   over real driver sockets, timers (Io.sleep), TLS/HTTP/2, and Body.set_limit. *)

open Navette_kit

module Make (C : Httpc.Client.S) (S : Httpd.Server.S) = struct
  module Session = Httpc_session.Make (C)
  module App = Httpd_router.Make (S)

  let c_ret = C.Io.return
  let ( let* ) = C.Io.bind

  (* What [with_response]'s function returned, whatever it is. *)
  let ok p = C.Io.map Result.ok p

  (* The status and the body, for the tests that need no more. *)
  let get_string s ?query ?headers ?max ?headers_timeout url =
    let* r = Session.request s ?query ?headers ?max ?headers_timeout `GET url in
    c_ret
      (Result.map
         (fun (r : string Session.response_of) -> (r.status, r.body))
         r)

  let s_ret = S.Io.return
  let ( let+ ) = S.Io.bind
  let print fmt = Printf.printf (fmt ^^ "\n%!")
  let proto_str = function `Http1 -> "http1" | `Http2 -> "http2"
  let user : string Httpd.Server.Context.key = Httpd.Server.Context.key ()

  let make_handler ?(on_slow_retry = ignore) ~pause () =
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
            | Error (`Body (`Too_large _)) ->
                s_ret (App.Resp.text ~status:413 "too large")
            | Error (`Body (`Timeout | `Closed _)) ->
                s_ret (App.Resp.text ~status:400 "ended")
            | Error `Bad_media_type ->
                s_ret (App.Resp.text ~status:415 "bad ct")
            | Error (`Malformed m) -> s_ret (App.Resp.text ~status:400 m));
        App.post "/stream" (fun ctx ->
            let+ res = App.Req.body_string ~max:4096 ctx in
            match res with
            | Ok s ->
                s_ret (App.Resp.text ("len=" ^ string_of_int (String.length s)))
            | Error (`Too_large _) ->
                s_ret (App.Resp.text ~status:413 "stream too large")
            | Error (`Timeout | `Closed _) ->
                s_ret (App.Resp.text ~status:400 "ended"));
        App.get "/peer" (fun ctx ->
            s_ret
              (App.Resp.text
                 (match (App.Req.raw ctx).peer with
                 | Some (Unix.ADDR_INET (a, port)) ->
                     Printf.sprintf "%s, a port: %b"
                       (Unix.string_of_inet_addr a)
                       (port > 0)
                 | Some (Unix.ADDR_UNIX _) -> "a Unix socket"
                 | None -> "unknown")));
        App.get "/quiet" (fun _ ->
            let left = ref 2 in
            s_ret
              (S.response 200
                 (S.stream (fun () ->
                      decr left;
                      if !left = 1 then s_ret (Some "first, ")
                      else if !left = 0 then
                        let+ () = pause 0.3 in
                        s_ret (Some "second")
                      else s_ret None))));
        App.get "/ws" (fun _ ->
            s_ret
              (S.upgrade ~protocol:"test" (fun u ->
                   (* Two reads that time out, then the bytes. *)
                   let read d =
                     let+ r =
                       S.Upgraded.with_timeout u d (fun () -> S.Upgraded.read u)
                     in
                     s_ret
                       (match r with
                       | `Timeout -> "timeout"
                       | `Ok (Ok (Some s)) -> s
                       | `Ok _ -> "ended")
                   in
                   let+ a = read 0.05 in
                   let+ b = read 0.05 in
                   let+ _ = S.Upgraded.write u "ready" in
                   let+ c = read 5. in
                   let+ _ =
                     S.Upgraded.write u (String.concat ", " [ a; b; c ])
                   in
                   s_ret ())));
        App.get "/push" (fun ctx ->
            let req = App.Req.raw ctx in
            s_ret
              (S.response 200
                 (S.push_stream req (fun write ->
                      let+ _ = write "one, " in
                      let+ () = S.Io.sleep req 0.02 in
                      let+ _ = write "two" in
                      s_ret ()))));
        App.post "/count" (fun ctx ->
            let+ r =
              App.Req.fold_multipart ctx ~init:(0, 0) (fun (parts, bytes) e ->
                  s_ret
                    (match e with
                    | Multipart.Parser.Part _ -> (parts + 1, bytes)
                    | Data s -> (parts, bytes + String.length s)
                    | Part_end -> (parts, bytes)))
            in
            s_ret
              (App.Resp.text
                 (match r with
                 | Ok (parts, bytes) ->
                     Printf.sprintf "%d parts, %d bytes" parts bytes
                 | Error (`Body e) -> Httpd.Server.error_to_string e
                 | Error `Bad_media_type -> "not multipart"
                 | Error (`Malformed m) -> m)));
        App.scope
          ~middlewares:[ App.Middleware.timeout 0.05 ]
          "/limited/"
          [
            App.get "/late" (fun ctx ->
                let+ () = S.Io.sleep (App.Req.raw ctx) 5. in
                s_ret (App.Resp.text "late"));
            App.get "/soon" (fun _ -> s_ret (App.Resp.text "soon"));
          ];
        App.scope
          ~middlewares:
            [
              App.Middleware.bearer_auth_as
                ~is_secure:(fun _ -> true)
                ~check:(fun tok ->
                  s_ret (if tok = "alice's" then Some "alice" else None))
                user;
            ]
          "/me/"
          [
            App.get "/name" (fun ctx ->
                s_ret
                  (App.Resp.text
                     (Option.value (App.Req.find user ctx) ~default:"nobody")));
          ];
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
      Session.create ~base_url ~cookies:jar
        ~retry:
          {
            max_retries = 3;
            initial_delay = 0.02;
            max_delay = 0.5;
            jitter = Some Fun.id;
          }
        client
    in
    (* 1. Path param + ETag 200 -> 304 preserving Set-Cookie *)
    let* r1 = get_string sess "/hello/alice" in
    (match r1 with
    | Ok (st, b) -> print "hello: %d %s" st b
    | Error e -> print "hello err: %s" (Session.error_to_string e));
    let* r304 =
      Session.with_response sess
        ~headers:[ ("If-None-Match", "W/\"h1\"") ]
        `GET "/hello/alice"
        (fun resp ->
          ok
            (let* b = C.Body.to_string resp.body in
             c_ret
               ( resp.status,
                 Headers.mem resp.headers "set-cookie",
                 Result.value b ~default:"ERR" )))
    in
    (match r304 with
    | Ok (st, has_sc, b) -> print "304: %d set-cookie=%b body=%S" st has_sc b
    | Error e -> print "304 err: %s" (Session.error_to_string e));

    (* 2. Cookie jar across 302 redirect *)
    let* r_login = get_string sess "/login" in
    (match r_login with
    | Ok (st, b) -> print "login->whoami: %d %s" st b
    | Error e -> print "login err: %s" (Session.error_to_string e));

    (* 3. Real Io.sleep retry on 503 (Retry-After: 0 then 0.02s backoff) *)
    let* r_flaky = get_string sess "/flaky" in
    (match r_flaky with
    | Ok (st, b) -> print "flaky-retry: %d %s" st b
    | Error e -> print "flaky err: %s" (Session.error_to_string e));

    (* 4. Scoped bearer auth (trailing slash + OPTIONS not bypassed) *)
    let* r_s401 = get_string sess "/secret/data" in
    let* r_sopt =
      Session.with_response sess `OPTIONS "/secret/data" (fun r ->
          ok (c_ret r.status))
    in
    let* r_sok =
      get_string sess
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
      Session.with_response sess
        ~body:
          (Multipart
             [
               { name = "k"; filename = None; content_type = None; data = "v" };
             ])
        `POST "/upload"
        (fun resp ->
          ok
            (let* b = C.Body.to_string resp.body in
             c_ret (resp.status, Result.value b ~default:"ERR")))
    in
    (match r_up with
    | Ok (st, b) -> print "multipart: %d %s" st b
    | Error e -> print "multipart err: %s" (Session.error_to_string e));

    (* 6. Streaming body > 256 bytes without Content-Length capped by Body.set_limit *)
    let sent = ref false in
    let* r_big =
      Session.with_response sess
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
               release = ignore;
             })
        `POST "/stream"
        (fun resp ->
          ok
            (let* b = C.Body.to_string resp.body in
             c_ret (resp.status, Result.value b ~default:"ERR")))
    in
    (match r_big with
    | Ok (st, b) -> print "stream-limit: %d %s" st b
    | Error e -> print "stream-limit err: %s" (Session.error_to_string e));

    (* 7. CORS allowed & denied preflight *)
    let* r_c1 =
      Session.with_response sess
        ~headers:
          [
            ("Origin", "https://ok.test");
            ("Access-Control-Request-Method", "POST");
          ]
        `OPTIONS "/upload"
        (fun r ->
          ok
            (c_ret
               ( r.status,
                 Option.value
                   (Headers.get r.headers "access-control-allow-origin")
                   ~default:"-" )))
    in
    let* r_c2 =
      Session.with_response sess
        ~headers:
          [
            ("Origin", "https://bad.test");
            ("Access-Control-Request-Method", "POST");
          ]
        `OPTIONS "/upload"
        (fun r -> ok (c_ret r.status))
    in
    print "cors: ok=%s denied=%d"
      (match r_c1 with
      | Ok (st, ao) -> Printf.sprintf "%d:%s" st ao
      | Error _ -> "ERR")
      (Result.value r_c2 ~default:0);

    (* 8. The client's address, and who the middleware found *)
    let shown = function
      | Ok (st, b) -> Printf.sprintf "%d %s" st b
      | Error e -> Session.error_to_string e
    in
    let* r = get_string sess "/peer" in
    print "peer: %s" (shown r);
    let me tok =
      get_string sess ~headers:[ ("Authorization", Auth.bearer tok) ] "/me/name"
    in
    let* r = me "alice's" in
    print "me: %s" (shown r);
    let* r = me "bob's" in
    print "not me: %s" (shown r);

    (* 9. The limits of a session's attempts *)
    let quiet ?read_timeout () =
      let* r = Session.request sess ?read_timeout `GET "/quiet" in
      print "quiet: %s"
        (match r with
        | Ok r -> r.body
        | Error (`Http { reason = `Timeout { phase = `Body; _ }; _ }) ->
            "timeout"
        | Error e -> Session.error_to_string e);
      c_ret ()
    in
    let* () = quiet ~read_timeout:0.05 () in
    let* () = quiet ~read_timeout:infinity () in

    (* 10. Streams that are pushed, timeouts, and uploads read piece by piece *)
    let* r = get_string sess "/push" in
    print "pushed: %s" (shown r);
    let* r = get_string sess "/limited/late" in
    print "late: %s" (shown r);
    let* r = get_string sess "/limited/soon" in
    print "soon: %s" (shown r);
    let count body =
      let* r = Session.request sess ~body `POST "/count" in
      print "upload: %s"
        (match r with Ok r -> r.body | Error e -> Session.error_to_string e);
      c_ret ()
    in
    let part name data =
      { Multipart.name; filename = None; content_type = None; data }
    in
    let* () = count (Multipart [ part "a" "12345"; part "b" "" ]) in
    let* () = count (Multipart [ part "a" (String.make 1000 'x') ]) in
    let* () = count (Form [ ("a", "b") ]) in

    (* 11. A server's read that times out leaves the bytes to the next *)
    let* r = Session.upgrade sess ~protocol:"test" `GET "/ws" in
    match r with
    | Error e ->
        print "upgrade: %s" (C.error_to_string e);
        c_ret ()
    | Ok (`Response r) ->
        print "upgrade: %d" r.status;
        C.Body.abort r.body;
        c_ret ()
    | Ok (`Upgraded u) ->
        let* _ = C.Upgraded.read u in
        let* _ = C.Upgraded.write u "bytes" in
        let* r = C.Upgraded.read u in
        print "the server's reads: %s"
          (match r with Ok (Some s) -> s | _ -> "nothing");
        C.Upgraded.close u;
        c_ret ()
end
