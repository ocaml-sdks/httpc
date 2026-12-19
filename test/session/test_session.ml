open Httpc_test_support
open Navette_kit
module C = Httpc.Client
module Client = C.Make (Vrun)
module S = Httpd.Server.Make (Vrun)
module Session = Httpc_session.Make (Client)

let return = Vrun.return
let ( let* ) = Vrun.bind
let print fmt = Printf.printf (fmt ^^ "\n%!")

let serve_by_host handlers =
  Vrun.hosts :=
    fun (host, port) ->
      match List.assoc_opt host handlers with
      | Some server ->
          Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve server sock))
      | None ->
          ignore port;
          Vrun.Refuse

let make_client ?(protocols = [ `Http1 ]) () =
  Client.create ~tls:C.No_tls
    ~config:
      { C.default_config with protocols; cleartext = C.Cleartext_anywhere }
    ()

let () =
  (* 1. Wire guarantees: exact path/query, header order/case/duplicates,
        explicit Host, and sized stream Content-Length over HTTP/1.1 & HTTP/2. *)
  print "== wire guarantees (HTTP/1.1 raw bytes)";
  Vrun.reset ();
  let raw_wire = ref "" in
  (Vrun.hosts :=
     fun _ ->
       Vrun.Serve
         (fun () ->
           let srv = ref None in
           let s =
             Server.raw (fun data ->
                 raw_wire := !raw_wire ^ data;
                 let s = Option.get !srv in
                 let w = !raw_wire in
                 if
                   String.length w >= 4
                   && String.sub w (String.length w - 4) 4 = "abcd"
                   && not s.Server.out_closed
                 then (
                   Server.send s
                     "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok";
                   Server.close s))
           in
           srv := Some s;
           s));
  Vrun.run (fun () ->
      let client = make_client ~protocols:[ `Http1 ] () in
      let chunks = ref [ "ab"; "cd" ] in
      let next () =
        match !chunks with
        | [] -> return None
        | x :: rest ->
            chunks := rest;
            return (Some x)
      in
      let* r =
        Client.with_response client
          {
            meth = `PUT;
            url = "http://sig.example.test:8080/a/./b//c%2Fd?z=1&a=2|3#ignored";
            headers =
              [ ("X-Dup", "first"); ("X-Case", "Val"); ("X-Dup", "second") ];
            body = Stream { length = Some 4L; next };
          }
          (fun resp -> Client.Body.to_string resp.body)
      in
      (match r with
      | Ok (Ok b) -> print "h1 resp: %s" b
      | _ -> print "h1 unexpected error");
      Client.close client;
      return ());
  Vrun.settle ();
  print "h1 wire:\n%s" !raw_wire;

  print "== wire guarantees (HTTP/2)";
  Vrun.reset ();
  let h2_seen = ref "" in
  let h2_srv =
    S.create () (fun req ->
        let* body = S.Body.to_string req.body in
        let hdrs =
          String.concat ", " (List.map (fun (k, v) -> k ^ ":" ^ v) req.headers)
        in
        h2_seen :=
          Printf.sprintf "%s %s [%s] body=%s"
            (Method.to_string req.meth)
            req.target hdrs
            (match body with Ok s -> s | Error _ -> "err");
        return (S.response 200 (String "ok")))
  in
  serve_by_host [ ("sig.example.test", h2_srv) ];
  Vrun.run (fun () ->
      let client = make_client ~protocols:[ `Http2_cleartext ] () in
      let* r =
        Client.with_response client
          {
            meth = `POST;
            url = "http://sig.example.test:8080/a/./b//c%2Fd?z=1&a=2|3#frag";
            headers = [ ("X-Dup", "first"); ("X-Dup", "second") ];
            body = String "body";
          }
          (fun resp -> Client.Body.to_string resp.body)
      in
      (match r with
      | Ok (Ok b) -> print "h2 resp: %s" b
      | _ -> print "h2 unexpected");
      Client.close client;
      return ());
  Vrun.settle ();
  print "h2 seen: %s" !h2_seen;

  (* 2. Session basics: base_url, query, default headers, auth, Form, Json, Multipart *)
  print "== session basics & bodies";
  Vrun.reset ();
  let api_srv =
    S.create () (fun req ->
        let* body = S.Body.to_string req.body in
        let body = match body with Ok s -> s | Error _ -> "ERR" in
        let auth =
          Option.value (Headers.get req.headers "authorization") ~default:"-"
        in
        let ua =
          Option.value (Headers.get req.headers "user-agent") ~default:"-"
        in
        let ct =
          Option.value (Headers.get req.headers "content-type") ~default:"-"
        in
        let res =
          Printf.sprintf "%s %s auth=%s ua=%s ct=%s body=%s"
            (Method.to_string req.meth)
            req.target auth ua ct body
        in
        return
          (S.response
             ~headers:
               [
                 ("content-type", "text/plain; charset=utf-8");
                 ( "link",
                   "<https://api.example.test/items?page=2>; rel=\"next\"" );
               ]
             200 (String res)))
  in
  serve_by_host [ ("api.example.test", api_srv) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let s =
        Session.create ~base_url:"http://api.example.test/v1/"
          ~headers:[ ("User-Agent", "navette-test") ]
          ~auth:(`Bearer "my-tok")
          ~boundary:(fun () -> "TESTBOUND")
          ~now:Vrun.now client
      in
      let* r1 = Session.get_string s ~query:[ ("q", "a b") ] "items" in
      (match r1 with
      | Ok (st, b) -> print "get_string: %d %s" st b
      | Error e -> print "get_string err: %s" (Session.error_to_string e));
      let* r2 = Session.post_json s "items" "{\"x\":1}" in
      (match r2 with
      | Ok (st, b) -> print "post_json: %d %s" st b
      | Error e -> print "post_json err: %s" (Session.error_to_string e));
      let* r3 =
        Session.request s
          ~body:(Form [ ("k", "v 1") ])
          `POST "form"
          (fun resp ->
            let* b = Client.Body.to_string resp.body in
            let next_link =
              Option.value
                (Link.find ~rel:"next" (Session.links resp))
                ~default:"-"
            in
            let ct =
              Option.fold ~none:"-" ~some:Media_type.to_string
                (Session.content_type resp)
            in
            return (resp.status, ct, next_link, b))
      in
      (match r3 with
      | Ok (st, ct, nl, Ok b) -> print "form: %d ct=%s next=%s %s" st ct nl b
      | _ -> print "form err");
      let* r4 =
        Session.request s
          ~body:
            (Multipart
               [
                 {
                   name = "a";
                   filename = None;
                   content_type = None;
                   data = "1";
                 };
               ])
          `POST "upload"
          (fun resp ->
            let* b = Client.Body.to_string resp.body in
            return (resp.status, b))
      in
      (match r4 with
      | Ok (st, Ok b) -> print "multipart: %d %S" st b
      | _ -> print "multipart err");
      Client.close client;
      return ());
  Vrun.settle ();

  (* 3. Redirects, cross-origin credential stripping, cookies, and stream refusal *)
  print "== redirects & cookies";
  Vrun.reset ();
  let host_a =
    S.create () (fun req ->
        match req.target with
        | "/redir-303" ->
            return
              (S.response
                 ~headers:
                   [
                     ("location", "http://b.example.test/final");
                     ("set-cookie", "from_a=1; Path=/");
                   ]
                 303 (String "redirecting"))
        | "/redir-same" ->
            return
              (S.response
                 ~headers:
                   [
                     ("location", "/target"); ("set-cookie", "sid=keep; Path=/");
                   ]
                 307 Empty)
        | "/target" ->
            let auth =
              Option.value
                (Headers.get req.headers "authorization")
                ~default:"-"
            in
            let ck =
              Option.value (Headers.get req.headers "cookie") ~default:"-"
            in
            let* b = S.Body.to_string req.body in
            let b = match b with Ok s -> s | Error _ -> "ERR" in
            return
              (S.response 200
                 (String
                    (Printf.sprintf "%s auth=%s cookie=%s body=%s"
                       (Method.to_string req.meth)
                       auth ck b)))
        | "/loop" ->
            return (S.response ~headers:[ ("location", "/loop") ] 302 Empty)
        | "/bad-loc" ->
            return
              (S.response ~headers:[ ("location", "ftp://bad/x") ] 302 Empty)
        | _ -> return (S.response 404 Empty))
  in
  let host_b =
    S.create () (fun req ->
        let auth =
          Option.value (Headers.get req.headers "authorization") ~default:"-"
        in
        let key =
          Option.value (Headers.get req.headers "x-api-key") ~default:"-"
        in
        let ck = Option.value (Headers.get req.headers "cookie") ~default:"-" in
        let trace =
          Option.value (Headers.get req.headers "x-trace") ~default:"-"
        in
        return
          (S.response 200
             (String
                (Printf.sprintf "%s %s auth=%s key=%s ck=%s trace=%s"
                   (Method.to_string req.meth)
                   req.target auth key ck trace))))
  in
  serve_by_host [ ("a.example.test", host_a); ("b.example.test", host_b) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let jar = Cookie.Jar.create () in
      let s =
        Session.create ~base_url:"http://a.example.test"
          ~headers:[ ("X-Api-Key", "secret"); ("X-Trace", "ok") ]
          ~auth:(`Bearer "tok") ~cookies:jar
          ~redirects:{ Redirect.default with max = 3 }
          ~now:Vrun.now client
      in
      let* r1 =
        Session.request s ~body:(Json "{}") `POST "/redir-303" (fun resp ->
            let* b = Client.Body.to_string resp.body in
            return (resp.url, b))
      in
      (match r1 with
      | Ok (url, Ok b) -> print "303 cross: url=%s %s" url b
      | Error e -> print "303 err: %s" (Session.error_to_string e)
      | _ -> print "303 body err");
      let* r2 =
        Session.request s ~body:(Json "{\"a\":1}") `POST "/redir-same"
          (fun resp ->
            let* b = Client.Body.to_string resp.body in
            return (resp.url, b))
      in
      (match r2 with
      | Ok (url, Ok b) -> print "307 same: url=%s %s" url b
      | Error e -> print "307 err: %s" (Session.error_to_string e)
      | _ -> print "307 body err");
      let* r3 = Session.get_string s "/loop" in
      (match r3 with
      | Error e -> print "loop: %s" (Session.error_to_string e)
      | Ok _ -> print "loop unexpected ok");
      let* r4 = Session.get_string s "/bad-loc" in
      (match r4 with
      | Error e -> print "bad-loc: %s" (Session.error_to_string e)
      | Ok _ -> print "bad-loc unexpected ok");
      let stream_done = ref false in
      let next () =
        if !stream_done then return None
        else (
          stream_done := true;
          return (Some "streamed"))
      in
      let* r5 =
        Session.request s
          ~body:(Stream { content_type = "text/plain"; length = Some 8L; next })
          `POST "/redir-same"
          (fun resp -> return resp.status)
      in
      (match r5 with
      | Error e -> print "stream-307: %s" (Session.error_to_string e)
      | Ok st -> print "stream-307 unexpected %d" st);
      Client.close client;
      return ());
  Vrun.settle ();

  (* 4. Retries on 429/503 with Retry-After, unsent failures, and prepare hook *)
  print "== retries & prepare hook";
  Vrun.reset ();
  let hits = ref 0 in
  let prepare_calls = ref 0 in
  let flaky =
    S.create () (fun req ->
        incr hits;
        let seen_prep =
          Option.value (Headers.get req.headers "x-attempt") ~default:"-"
        in
        match (req.target, !hits) with
        | "/flaky-get", (1 | 2) ->
            return
              (S.response ~headers:[ ("retry-after", "2") ] 503 (String "busy"))
        | "/flaky-get", _ ->
            return (S.response 200 (String ("ok attempt=" ^ seen_prep)))
        | "/post-503", _ ->
            return
              (S.response
                 ~headers:[ ("retry-after", "1") ]
                 503 (String "no-retry-post"))
        | "/long-ra", _ ->
            return
              (S.response
                 ~headers:[ ("retry-after", "60") ]
                 429 (String "too-long"))
        | _ -> return (S.response 404 Empty))
  in
  serve_by_host [ ("flaky.example.test", flaky) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let s =
        Session.create ~base_url:"http://flaky.example.test" ~retries:3
          ~jitter:Fun.id ~now:Vrun.now
          ~prepare:(fun req ->
            incr prepare_calls;
            return
              {
                req with
                headers =
                  Headers.set req.headers "X-Attempt"
                    (string_of_int !prepare_calls);
              })
          client
      in
      let t0 = Vrun.now () in
      let* r1 = Session.get_string s "/flaky-get" in
      let dt1 = Vrun.now () -. t0 in
      (match r1 with
      | Ok (st, b) -> print "flaky-get: %d %s (dt=%.1fs)" st b dt1
      | Error e -> print "flaky-get err: %s" (Session.error_to_string e));
      let* r2 = Session.post_json s "/post-503" "{}" in
      (match r2 with
      | Ok (st, b) -> print "post-503 (not retried): %d %s" st b
      | Error e -> print "post-503 err: %s" (Session.error_to_string e));
      let t2 = Vrun.now () in
      let* r3 = Session.get_string s ~timeout:5. "/long-ra" in
      let dt2 = Vrun.now () -. t2 in
      (match r3 with
      | Ok (st, b) -> print "long-ra (skipped): %d %s (dt=%.1fs)" st b dt2
      | Error e -> print "long-ra err: %s" (Session.error_to_string e));
      Client.close client;
      return ());
  Vrun.settle ();

  (* 5. Retry on unsent transport error (connection refused twice, then succeeds) *)
  print "== retry on unsent error";
  Vrun.reset ();
  let conn_attempts = ref 0 in
  let ok_srv =
    S.create () (fun _ -> return (S.response 200 (String "recovered")))
  in
  (Vrun.hosts :=
     fun _ ->
       incr conn_attempts;
       if !conn_attempts <= 2 then Vrun.Refuse
       else
         Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve ok_srv sock)));
  Vrun.run (fun () ->
      let client = make_client () in
      let s =
        Session.create ~retries:3 ~retry_base:0.5 ~retry_cap:5. ~jitter:Fun.id
          ~now:Vrun.now client
      in
      let t0 = Vrun.now () in
      let* r = Session.get_string s "http://recover.example.test/" in
      let dt = Vrun.now () -. t0 in
      (match r with
      | Ok (st, b) ->
          print "recover: %d %s attempts=%d dt=%.1fs" st b !conn_attempts dt
      | Error e -> print "recover err: %s" (Session.error_to_string e));
      Client.close client;
      return ());
  Vrun.settle ();

  (* 6. Review edge cases: redirects.max=0, huge Retry-After, sleep infinity,
     body Content-Type precedence, Other meth CL:0, local error not retried,
     timeout=0 & NaN *)
  print "== session edge cases";
  Vrun.reset ();
  let hits = ref 0 in
  let edge_srv =
    S.create () (fun req ->
        incr hits;
        match req.target with
        | "/redir" ->
            return
              (S.response ~headers:[ ("location", "/never") ] 302 (String "go"))
        | "/huge-ra" ->
            return
              (S.response
                 ~headers:[ ("retry-after", "1000000000") ]
                 429 (String "slow"))
        | "/echo-ct" ->
            let ct =
              Option.value (Headers.get req.headers "content-type") ~default:"-"
            in
            let cl =
              Option.value
                (Headers.get req.headers "content-length")
                ~default:"-"
            in
            return (S.response 200 (String (ct ^ "|" ^ cl)))
        | _ -> return (S.response 200 (String "ok")))
  in
  (Vrun.hosts :=
     fun _ ->
       Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve edge_srv sock)));
  Vrun.run (fun () ->
      let client = make_client () in
      let sleep_inf_rejected =
        try
          ignore (Client.Io.sleep client Float.infinity);
          false
        with Invalid_argument _ -> true
      in
      print "sleep infinity rejected: %b" sleep_inf_rejected;
      let s_noredir =
        Session.create ~base_url:"http://edge.example.test"
          ~redirects:{ Redirect.default with max = 0 }
          ~retries:2 ~retry_base:0.5 ~retry_cap:5. ~jitter:Fun.id ~now:Vrun.now
          ~headers:[ ("Content-Type", "application/json") ]
          client
      in
      let* r_302 = Session.get_string s_noredir "/redir" in
      (match r_302 with
      | Ok (st, b) -> print "max=0 returns 302: %d %s" st b
      | Error e -> print "max=0 err: %s" (Session.error_to_string e));
      let t0 = Vrun.now () in
      let* r_huge = Session.get_string s_noredir "/huge-ra" in
      let dt = Vrun.now () -. t0 in
      (match r_huge with
      | Ok (st, b) ->
          print "huge Retry-After (no timeout): %d %s dt=%.1fs" st b dt
      | Error e -> print "huge Retry-After err: %s" (Session.error_to_string e));
      (* Form body Content-Type must override session default Content-Type *)
      let* r_form =
        Session.request s_noredir
          ~body:(Form [ ("a", "1") ])
          `POST "/echo-ct"
          (fun resp ->
            let* b = Client.Body.to_string resp.body in
            return (resp.status, b))
      in
      (match r_form with
      | Ok (st, Ok b) -> print "form ct overrides default: %d %s" st b
      | _ -> print "form ct err");
      (* Prepare sees Content-Length: 0 for `Other "PROPFIND" *)
      let saw_cl = ref "-" in
      let s_prep =
        Session.create ~base_url:"http://edge.example.test" ~retries:2
          ~retry_base:0.5 ~retry_cap:5. ~jitter:Fun.id ~now:Vrun.now
          ~prepare:(fun req ->
            saw_cl :=
              Option.value
                (Headers.get req.headers "content-length")
                ~default:"-";
            return req)
          client
      in
      let* _ =
        Session.request s_prep
          ~headers:[ ("Content-Length", "999") ]
          (`Other "PROPFIND") "/echo-ct"
          (fun _ -> return ())
      in
      print "prepare PROPFIND CL: %s" !saw_cl;
      (* Permanent local Invalid_request is not retried *)
      let t1 = Vrun.now () in
      let* r_bad =
        Session.get_string s_prep ~headers:[ ("X-Bad", "a\r\nb") ] "/echo-ct"
      in
      let dt1 = Vrun.now () -. t1 in
      print "invalid_request not retried: err=%b dt=%.1fs"
        (Result.is_error r_bad) dt1;
      (* timeout=0 fails immediately without hitting server; NaN raises *)
      let before_hits = !hits in
      let* r_t0 = Session.get_string s_prep ~timeout:0. "/echo-ct" in
      print "timeout=0 immediate: err=%b hits_delta=%d" (Result.is_error r_t0)
        (!hits - before_hits);
      let nan_rejected =
        try
          ignore (Session.get_string s_prep ~timeout:Float.nan "/echo-ct");
          false
        with Invalid_argument _ -> true
      in
      print "timeout=nan rejected: %b" nan_rejected;
      Client.close client;
      return ());
  Vrun.settle ()
