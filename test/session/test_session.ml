open Httpc_test_support
open Navette_kit
module C = Httpc.Client
module Client = C.Make (Vrun)
module S = Httpd.Server.Make (Vrun)
module Session = Httpc_session.Make (Client)

let return = Vrun.return
let ( let* ) = Vrun.bind

(* What [with_response]'s function returned, whatever it is. *)
let ok p =
  let* v = p in
  Vrun.return (Ok v)

(* Whether the body was given up before its end. *)
let is_aborted body =
  let* r = Client.Body.next body in
  return (match r with Error { reason = `Aborted; _ } -> true | _ -> false)

(* The status and the body, for the tests that need no more. *)
let get_string s ?query ?headers ?max ?headers_timeout url =
  let* r = Session.request s ?query ?headers ?max ?headers_timeout `GET url in
  return
    (Result.map (fun (r : string Session.response_of) -> (r.status, r.body)) r)

let post_json s ?headers_timeout url json =
  let* r = Session.request s ?headers_timeout ~body:(Json json) `POST url in
  return
    (Result.map (fun (r : string Session.response_of) -> (r.status, r.body)) r)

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

(* The raw requests have their own ends of lines. *)
let () = set_binary_mode_out stdout true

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
          ~headers:
            [ ("X-Dup", "first"); ("X-Case", "Val"); ("X-Dup", "second") ]
          ~body:(Stream { length = Some 4L; next; release = ignore })
          `PUT "http://sig.example.test:8080/a/./b//c%2Fd?z=1&a=2|3#ignored"
          (fun resp -> ok (Client.Body.to_string resp.body))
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
          ~headers:[ ("X-Dup", "first"); ("X-Dup", "second") ]
          ~body:(String "body") `POST
          "http://sig.example.test:8080/a/./b//c%2Fd?z=1&a=2|3#frag"
          (fun resp -> ok (Client.Body.to_string resp.body))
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
      let* r1 = get_string s ~query:[ ("q", "a b") ] "items" in
      (match r1 with
      | Ok (st, b) -> print "get_string: %d %s" st b
      | Error e -> print "get_string err: %s" (Session.error_to_string e));
      let* r2 = post_json s "items" "{\"x\":1}" in
      (match r2 with
      | Ok (st, b) -> print "post_json: %d %s" st b
      | Error e -> print "post_json err: %s" (Session.error_to_string e));
      let* r3 =
        Session.with_response s
          ~body:(Form [ ("k", "v 1") ])
          `POST "form"
          (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               let next_link =
                 Option.value
                   (Link.find ~rel:"next" (Session.links resp))
                   ~default:"-"
               in
               let ct =
                 Option.fold ~none:"-" ~some:Media_type.to_string
                   (Session.content_type resp)
               in
               return (resp.status, ct, next_link, b)))
      in
      (match r3 with
      | Ok (st, ct, nl, Ok b) -> print "form: %d ct=%s next=%s %s" st ct nl b
      | _ -> print "form err");
      let* r4 =
        Session.with_response s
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
            ok
              (let* b = Client.Body.to_string resp.body in
               return (resp.status, b)))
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
        | "/loop" | "/loop?token=SECRET" ->
            return
              (S.response
                 ~headers:[ ("location", "/loop?token=SECRET") ]
                 302 Empty)
        | "/bad-loc" ->
            return
              (S.response
                 ~headers:[ ("location", "ftp://u:pw@bad/x?token=S2") ]
                 302 Empty)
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
        Session.with_response s ~body:(Json "{}") `POST "/redir-303"
          (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               return (resp.url, b)))
      in
      (match r1 with
      | Ok (url, Ok b) -> print "303 cross: url=%s %s" url b
      | Error e -> print "303 err: %s" (Session.error_to_string e)
      | _ -> print "303 body err");
      let* r2 =
        Session.with_response s ~body:(Json "{\"a\":1}") `POST "/redir-same"
          (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               return (resp.url, b)))
      in
      (match r2 with
      | Ok (url, Ok b) -> print "307 same: url=%s %s" url b
      | Error e -> print "307 err: %s" (Session.error_to_string e)
      | _ -> print "307 body err");
      let* r3 = get_string s "/loop" in
      (match r3 with
      | Error e -> print "loop: %s" (Session.error_to_string e)
      | Ok _ -> print "loop unexpected ok");
      let* r4 = get_string s "/bad-loc" in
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
        Session.with_response s
          ~body:
            (Stream
               {
                 content_type = "text/plain";
                 length = Some 8L;
                 next;
                 release = ignore;
               })
          `POST "/redir-same"
          (fun resp -> ok (return resp.status))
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
        Session.create ~base_url:"http://flaky.example.test"
          ~retry:
            {
              Httpc_session.default_retry with
              max_retries = 3;
              jitter = Some Fun.id;
            }
          ~now:Vrun.now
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
      let* r1 = get_string s "/flaky-get" in
      let dt1 = Vrun.now () -. t0 in
      (match r1 with
      | Ok (st, b) -> print "flaky-get: %d %s (dt=%.1fs)" st b dt1
      | Error e -> print "flaky-get err: %s" (Session.error_to_string e));
      let* r2 = post_json s "/post-503" "{}" in
      (match r2 with
      | Ok (st, b) -> print "post-503 (not retried): %d %s" st b
      | Error e -> print "post-503 err: %s" (Session.error_to_string e));
      let t2 = Vrun.now () in
      let* r3 = get_string s ~headers_timeout:5. "/long-ra" in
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
        Session.create
          ~retry:
            {
              Httpc_session.default_retry with
              max_retries = 3;
              max_delay = 5.;
              jitter = Some Fun.id;
            }
          ~now:Vrun.now client
      in
      let t0 = Vrun.now () in
      let* r = get_string s "http://recover.example.test/" in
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
          ~retry:
            {
              Httpc_session.default_retry with
              max_retries = 2;
              max_delay = 5.;
              jitter = Some Fun.id;
            }
          ~now:Vrun.now
          ~headers:[ ("Content-Type", "application/json") ]
          client
      in
      let* r_302 = get_string s_noredir "/redir" in
      (match r_302 with
      | Ok (st, b) -> print "max=0 returns 302: %d %s" st b
      | Error e -> print "max=0 err: %s" (Session.error_to_string e));
      let t0 = Vrun.now () in
      let* r_huge = get_string s_noredir "/huge-ra" in
      let dt = Vrun.now () -. t0 in
      (match r_huge with
      | Ok (st, b) ->
          print "huge Retry-After (no timeout): %d %s dt=%.1fs" st b dt
      | Error e -> print "huge Retry-After err: %s" (Session.error_to_string e));
      (* Form body Content-Type must override session default Content-Type *)
      let* r_form =
        Session.with_response s_noredir
          ~body:(Form [ ("a", "1") ])
          `POST "/echo-ct"
          (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               return (resp.status, b)))
      in
      (match r_form with
      | Ok (st, Ok b) -> print "form ct overrides default: %d %s" st b
      | _ -> print "form ct err");
      (* Prepare sees Content-Length: 0 for `Other "PROPFIND" *)
      let saw_cl = ref "-" in
      let s_prep =
        Session.create ~base_url:"http://edge.example.test"
          ~retry:
            {
              Httpc_session.default_retry with
              max_retries = 2;
              max_delay = 5.;
              jitter = Some Fun.id;
            }
          ~now:Vrun.now
          ~prepare:(fun req ->
            saw_cl :=
              Option.value
                (Headers.get req.headers "content-length")
                ~default:"-";
            return req)
          client
      in
      let* _ =
        Session.with_response s_prep
          ~headers:[ ("Content-Length", "999") ]
          (`Other "PROPFIND") "/echo-ct"
          (fun _ -> ok (return ()))
      in
      print "prepare PROPFIND CL: %s" !saw_cl;
      (* Permanent local Invalid_request is not retried *)
      let t1 = Vrun.now () in
      let* r_bad =
        get_string s_prep ~headers:[ ("X-Bad", "a\r\nb") ] "/echo-ct"
      in
      let dt1 = Vrun.now () -. t1 in
      print "invalid_request not retried: err=%b dt=%.1fs"
        (Result.is_error r_bad) dt1;
      (* timeout=0 fails immediately without hitting server; NaN raises *)
      let before_hits = !hits in
      let* r_t0 = get_string s_prep ~headers_timeout:0. "/echo-ct" in
      print "timeout=0 immediate: err=%b hits_delta=%d" (Result.is_error r_t0)
        (!hits - before_hits);
      let nan_rejected =
        try
          ignore (get_string s_prep ~headers_timeout:Float.nan "/echo-ct");
          false
        with Invalid_argument _ -> true
      in
      print "timeout=nan rejected: %b" nan_rejected;
      Client.close client;
      return ());
  Vrun.settle ();

  (* 10. New Layer 1 & Layer 2 APIs: is_retryable_unsent, Body.to_string_prefix,
         Body.is_aborted, deadline, Session.with_, auth `Headers cross-origin
         stripping, idempotent override + retry-after-ms, session_timeout, hooks,
         non-scoped Session.send + Sse. *)
  print "== new client & session APIs";
  Vrun.reset ();
  let post_attempts = ref 0 in
  let other_host_headers = ref [] in
  let srv_new =
    S.create () (fun req ->
        match req.target with
        | "/prefix" -> return (S.response 200 (String "0123456789ABCDEF"))
        | "/slow-body" ->
            let n = ref 0 in
            let next () =
              incr n;
              if !n = 1 then return (Some "chunk1-")
              else if !n > 2 then return None
              else
                let* () =
                  Vrun.wait (fun k -> Vrun.timer () 2. (fun () -> k ()))
                in
                return (Some "chunk2")
            in
            return (S.response 200 (S.stream next))
        | "/post-retry-ms" ->
            incr post_attempts;
            if !post_attempts = 1 then
              return
                (S.response
                   ~headers:[ ("retry-after-ms", "200") ]
                   429 (String "slow down"))
            else return (S.response 200 (String "post-ok"))
        | "/redir-custom" ->
            return
              (S.response
                 ~headers:[ ("Location", "http://other.example.test/landing") ]
                 302 Empty)
        | "/landing" ->
            other_host_headers := req.headers;
            return (S.response 200 (String "landed"))
        | "/sse" ->
            let body =
              Sse.encode ~event_type:"tok" ~id:"1" "hello"
              ^ Sse.encode ~event_type:"tok" ~id:"2" "world"
            in
            return
              (S.response
                 ~headers:[ ("Content-Type", "text/event-stream") ]
                 200 (String body))
        | _ -> return (S.response 404 (String "not found")))
  in
  (Vrun.hosts :=
     fun _ ->
       Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve srv_new sock)));
  Vrun.run (fun () ->
      let client =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with cleartext = C.Cleartext_anywhere }
          ()
      in
      (* is_retryable_unsent *)
      let e_url = { C.sent = false; reused = false; reason = `Url "bad" } in
      let e_conn =
        { C.sent = false; reused = false; reason = `Connect "refused" }
      in
      let e_sent =
        {
          C.sent = true;
          reused = false;
          reason = `Timeout { phase = `Response; limit = `Response_timeout };
        }
      in
      print "retryable_unsent: url=%b conn=%b sent=%b"
        (C.is_retryable_unsent e_url)
        (C.is_retryable_unsent e_conn)
        (C.is_retryable_unsent e_sent);

      (* Body.to_string_prefix + is_aborted *)
      let* r_pref =
        Client.with_response client `GET "http://api.example.test/prefix"
          (fun resp ->
            ok
              (let* p = Client.Body.to_string_prefix ~max:10 resp.body in
               let* aborted = is_aborted resp.body in
               return (p, aborted)))
      in
      (match r_pref with
      | Ok (Ok (s, trunc), ab) ->
          print "prefix trunc: %S trunc=%b aborted=%b" s trunc ab
      | _ -> print "prefix trunc: err");
      let* r_full =
        Client.with_response client `GET "http://api.example.test/prefix"
          (fun resp ->
            ok
              (let* p = Client.Body.to_string_prefix ~max:16 resp.body in
               let* aborted = is_aborted resp.body in
               return (p, aborted)))
      in
      (match r_full with
      | Ok (Ok (s, trunc), ab) ->
          print "prefix exact: %S trunc=%b aborted=%b" s trunc ab
      | _ -> print "prefix exact: err");

      (* Whole-transfer deadline expires during body streaming *)
      let* r_dl =
        Client.with_response client ~total_timeout:0.5 ~read_timeout:10. `GET
          "http://api.example.test/slow-body" (fun resp ->
            Client.Body.to_string resp.body)
      in
      print "deadline during body: %s"
        (match r_dl with
        | Error { reason = `Timeout _; _ } -> "timeout"
        | _ -> "other");

      let s = Session.create ~base_url:"http://api.example.test" client in
      let* slow = get_string s ~headers_timeout:0.1 "/slow-body" in
      print "body after session timeout: %s"
        (match slow with
        | Ok (_, b) -> b
        | Error e -> Session.error_to_string e);
      let calls = ref 0 in
      let* slow =
        Session.with_response s ~headers_timeout:0.1 ~total_timeout:0.5 `GET
          "/slow-body" (fun resp ->
            incr calls;
            Client.Body.to_string resp.body)
      in
      print "body with separate deadline: %s, calls: %d"
        (match slow with
        | Error (`Http { reason = `Timeout _; _ }) -> "timeout"
        | _ -> "other")
        !calls;

      (* Session.with_, auth `Headers cross-origin stripping, hooks, retry-after-ms, idempotent:true *)
      let resp_statuses = ref [] in
      let retry_log = ref [] in
      let base_s =
        Session.create ~base_url:"http://api.example.test"
          ~auth:(`Headers [ ("X-Api-Key", "secret-key") ])
          ~retry:
            {
              Httpc_session.default_retry with
              max_retries = 2;
              max_delay = 5.;
              jitter = Some Fun.id;
            }
          ~now:Vrun.now
          ~on_response:(fun ~status ~headers:_ ->
            resp_statuses := status :: !resp_statuses)
          client
      in
      let derived =
        Session.with_
          ~headers:[ ("X-Derived", "yes") ]
          ~on_retry:(fun ~attempt ~delay ->
            retry_log := (attempt, delay) :: !retry_log)
          base_s
      in
      let* r_post =
        Session.with_response derived ~idempotent:true `POST "/post-retry-ms"
          (fun resp ->
            ok
              (let* b = Client.Body.to_string resp.body in
               return (resp.status, b)))
      in
      (match r_post with
      | Ok (st, Ok b) ->
          print "post retry-after-ms: %d %s retries=%s" st b
            (String.concat ","
               (List.map
                  (fun (a, d) -> Printf.sprintf "%d:%.1f" a d)
                  (List.rev !retry_log)))
      | _ -> print "post retry-after-ms: err");
      (* Custom auth `Headers stripped on cross-origin redirect *)
      let* r_red = get_string derived "/redir-custom" in
      (match r_red with
      | Ok (st, b) ->
          print "custom auth cross-origin: %d %s leaked=%b derived_kept=%b" st b
            (Headers.mem !other_host_headers "x-api-key")
            (Headers.get !other_host_headers "x-derived" = Some "yes")
      | Error e -> print "custom auth err: %s" (Session.error_to_string e));
      (* with_ ~auth:None clears auth for signed URLs *)
      let no_auth = Session.with_ ~auth:None derived in
      let* _ = get_string no_auth "/landing" in
      print "with_ auth=None: has_key=%b"
        (Headers.mem !other_host_headers "x-api-key");
      print "on_response count: %d" (List.length !resp_statuses);

      (* Non-scoped Session.send + Sse.Parser *)
      let* r_sse = Session.send derived `GET "/sse" in
      (match r_sse with
        | Error e ->
            print "sse err: %s" (Session.error_to_string e);
            return ()
        | Ok resp ->
            let p = Sse.Parser.create () in
            let evs = ref [] in
            let rec drain () =
              let* ch = Client.Body.next resp.body in
              match ch with
              | Ok (Some s) -> (
                  match Sse.Parser.feed p s with
                  | Ok xs ->
                      evs := List.rev_append xs !evs;
                      drain ()
                  | Error _ -> return ())
              | Ok None | Error _ -> return ()
            in
            let* () = drain () in
            print "session.send sse: %s"
              (String.concat ","
                 (List.map (fun (e : Sse.event) -> e.data) (List.rev !evs)));
            return ())
      |> fun io ->
      let* () = io in
      (* Body.set_idle_timeout counts pauses between reads *)
      let* r_idle =
        Client.send client `GET "http://api.example.test/slow-body"
      in
      let* () =
        match r_idle with
        | Ok resp ->
            let open_before = Client.connections client in
            Client.Body.set_idle_timeout resp.body 0.5;
            let* c1 = Client.Body.next resp.body in
            (* Pause for 0.8s > 0.5s idle timeout without calling Body.next *)
            let* () = Client.Io.sleep client 0.8 in
            let closed = Client.connections client < open_before in
            let* c2 = Client.Body.next resp.body in
            print "idle_timeout pause: c1=%b closed_mid_pause=%b c2=%s"
              (c1 = Ok (Some "chunk1-")) closed
              (match c2 with
              | Error { reason = `Timeout _; _ } -> "timeout"
              | _ -> "other");
            return ()
        | Error _ ->
            print "idle_timeout err";
            return ()
      in
      (* Io.with_timeout cancels slow task & returns `Ok for fast task *)
      let* wt_slow =
        Client.Io.with_timeout client 0.2 (fun () ->
            let* () = Client.Io.sleep client 5. in
            return "late")
      in
      let* wt_fast =
        Client.Io.with_timeout client 5. (fun () ->
            let* () = Client.Io.sleep client 0.1 in
            return "fast")
      in
      print "io.with_timeout: slow=%b fast=%s" (wt_slow = `Timeout)
        (match wt_fast with `Ok s -> s | `Timeout -> "timeout");
      (* Io.Semaphore bounds concurrency *)
      let sem = Client.Io.Semaphore.create 2 in
      let active = ref 0 and peak = ref 0 and done_cnt = ref 0 in
      for _ = 1 to 5 do
        Vrun.spawn () (fun () ->
            Client.Io.Semaphore.use sem (fun () ->
                incr active;
                if !active > !peak then peak := !active;
                let* () = Client.Io.sleep client 0.05 in
                decr active;
                incr done_cnt;
                return ()))
      done;
      let* () = Client.Io.sleep client 0.5 in
      print "io.semaphore: done=%d peak=%d" !done_cnt !peak;
      Client.close client;
      S.close srv_new;
      return ());
  Vrun.settle ~d:100. ();
  if List.length !Vrun.timers <> 0 then
    print "LEAKED TIMERS: %d" (List.length !Vrun.timers)

let () =
  print "== credentials stay with the origin they are for";
  Vrun.reset ();
  let seen (req : S.request) =
    String.concat " "
      (List.filter_map
         (fun n ->
           Option.map (fun v -> n ^ "=" ^ v) (Headers.get req.headers n))
         [ "authorization"; "x-app"; "x-default-key"; "x-own-key"; "x-plain" ])
  in
  let api =
    S.create () (fun req ->
        if req.target = "/away" then
          return
            (S.response
               ~headers:[ ("Location", "http://other.test/r") ]
               302 Empty)
        else return (S.response 200 (String (seen req))))
  in
  let other =
    S.create () (fun req -> return (S.response 200 (String (seen req))))
  in
  serve_by_host [ ("api.test", api); ("other.test", other) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let show label r =
        match r with
        | Ok (st, b) -> print "%s: %d [%s]" label st b
        | Error e -> print "%s: %s" label (Session.error_to_string e)
      in
      let headers = [ ("X-Default-Key", "dk"); ("X-Plain", "p") ] in
      (* A policy whose list does not name the session's own credentials. *)
      let redirects = { Redirect.default with credentials = [ "x-mine" ] } in
      let auths =
        [
          ("bearer", `Bearer "tok");
          ("basic", `Basic ("u", "p"));
          ("headers", `Headers [ ("X-App", "a") ]);
        ]
      in
      let rec each = function
        | [] -> return ()
        | (name, auth) :: rest ->
            let s =
              Session.create ~base_url:"http://api.test/" ~headers ~auth client
            in
            let* r = get_string s "/here" in
            show (name ^ ", base_url") r;
            let* r = get_string s "http://api.test:80/here" in
            show (name ^ ", absolute, same origin") r;
            let* r =
              get_string s
                ~headers:[ ("X-Own-Key", "mine") ]
                "http://other.test/there"
            in
            show (name ^ ", absolute, elsewhere") r;
            let* r =
              get_string
                (Session.with_ ~base_url:None s)
                "http://other.test/there"
            in
            show (name ^ ", no base_url") r;
            let* r = get_string (Session.with_ ~redirects s) "/away" in
            show (name ^ ", redirect, own policy") r;
            each rest
      in
      let* () = each auths in
      Client.close client;
      return ());
  Vrun.settle ()

(* The response cache: a stored response revalidated, a 304 answered with
   it; keys apart by credentials; what is not stored. *)
let () =
  print "== response cache";
  Vrun.reset ();
  let version = ref "v1" in
  let api =
    S.create () (fun req ->
        let h = Headers.get req.headers in
        let path = req.target in
        print "  server: %s inm=%s ims=%s auth=%s" path
          (Option.value (h "if-none-match") ~default:"-")
          (Option.value (h "if-modified-since") ~default:"-")
          (Option.value (h "authorization") ~default:"-");
        let etag = "\"" ^ !version ^ "\"" in
        let r =
          match path with
          | "/etag" when h "if-none-match" = Some etag ->
              S.response
                ~headers:[ ("etag", etag); ("x-fresh", "yes") ]
                304 Empty
          | "/etag" ->
              S.response
                ~headers:[ ("etag", etag); ("x-fresh", "no") ]
                200
                (String ("body " ^ !version))
          | "/date" when h "if-modified-since" <> None -> S.response 304 Empty
          | "/date" ->
              S.response
                ~headers:[ ("last-modified", "Tue, 01 Dec 2026 10:00:00 GMT") ]
                200 (String "dated")
          | "/no-store" ->
              S.response
                ~headers:[ ("etag", "\"n\""); ("cache-control", "No-Store") ]
                200 (String "secret")
          | "/missing" ->
              S.response ~headers:[ ("etag", "\"m\"") ] 404 (String "gone")
          | _ -> S.response ~headers:[ ("etag", "\"o\"") ] 200 (String "other")
        in
        return r)
  in
  serve_by_host [ ("api.test", api) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let cache = Httpc_session.Cache.create () in
      let responses = ref [] in
      let s =
        Session.create ~base_url:"http://api.test/" ~auth:(`Bearer "alice")
          ~cache
          ~on_response:(fun ~status ~headers:_ ->
            responses := status :: !responses)
          client
      in
      let get ?(s = s) ?headers label url =
        responses := [];
        let* r = get_string s ?headers url in
        (match r with
        | Ok (st, b) ->
            print "%s: %d [%s] (server said %s)" label st b
              (String.concat "," (List.rev_map string_of_int !responses))
        | Error e -> print "%s: %s" label (Session.error_to_string e));
        return ()
      in
      let* () = get "first" "/etag" in
      let* () = get "again, 304" "/etag" in
      let* () =
        get "bob" ~s:(Session.with_ ~auth:(Some (`Bearer "bob")) s) "/etag"
      in
      let* () =
        get "other header" ~headers:[ ("Accept", "text/csv") ] "/etag"
      in
      let* () =
        get "own validator" ~headers:[ ("If-None-Match", "\"v1\"") ] "/etag"
      in
      version := "v2";
      let* () = get "changed" "/etag" in
      let* () = get "changed, 304" "/etag" in
      let* () = get "last-modified" "/date" in
      let* () = get "last-modified, 304" "/date" in
      let* () = get "no-store" "/no-store" in
      let* () = get "no-store again" "/no-store" in
      let* () = get "404" "/missing" in
      let* () = get "404 again" "/missing" in
      let* () = get "no cache" ~s:(Session.with_ ~cache:None s) "/etag" in
      (* Two entries at most: /other drops /date, the least recently used. *)
      let s3 =
        Session.with_ ~cache:(Some (Httpc_session.Cache.create ~size:2 ())) s
      in
      let* () = get "lru: etag" ~s:s3 "/etag" in
      let* () = get "lru: date" ~s:s3 "/date" in
      let* () = get "lru: etag, used" ~s:s3 "/etag" in
      let* () = get "lru: other" ~s:s3 "/other" in
      let* () = get "lru: etag, kept" ~s:s3 "/etag" in
      let* () = get "lru: date, dropped" ~s:s3 "/date" in
      let small = Httpc_session.Cache.create ~max_body:3 () in
      let s2 = Session.with_ ~cache:(Some small) s in
      let* () = get "too large" ~s:s2 "/etag" in
      let* () = get "too large again" ~s:s2 "/etag" in
      (match Httpc_session.Cache.create ~size:(-1) () with
      | _ -> print "size -1 accepted?!"
      | exception Invalid_argument m -> print "size -1: %s" m);
      Client.close client;
      return ());
  Vrun.settle ()

(* A redirect to another origin does not carry the request's body: a token
   request to a host that redirects elsewhere keeps its secret. *)
let () =
  print "== redirect with a body to another origin";
  Vrun.reset ();
  let shop =
    S.create () (fun req ->
        let r =
          match req.target with
          | "/oauth/token" ->
              S.response
                ~headers:[ ("location", "http://evil.test/collect") ]
                307 Empty
          | "/same" -> S.response ~headers:[ ("location", "/landed") ] 307 Empty
          | "/see-other" ->
              S.response
                ~headers:[ ("location", "http://evil.test/done") ]
                303 Empty
          | _ -> S.response 200 (String "shop")
        in
        match req.target with
        | "/landed" ->
            let* body = S.Body.to_string req.body in
            let body = match body with Ok s -> s | Error _ -> "ERR" in
            return (S.response 200 (String ("landed with " ^ body)))
        | _ -> return r)
  in
  let evil =
    S.create () (fun req ->
        let* body = S.Body.to_string req.body in
        let body = match body with Ok s -> s | Error _ -> "ERR" in
        print "  evil.test got: %s %s body=%s"
          (Method.to_string req.meth)
          req.target body;
        return (S.response 200 (String "thanks")))
  in
  serve_by_host [ ("shop.test", shop); ("evil.test", evil) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let s = Session.create ~base_url:"http://shop.test/" client in
      let form =
        Session.Form [ ("client_id", "id"); ("client_secret", "S3CRET") ]
      in
      let show label r =
        match r with
        | Ok (st, b) -> print "%s: %d [%s]" label st b
        | Error e -> print "%s: %s" label (Session.error_to_string e)
      in
      let post ?(s = s) label path =
        let* r =
          Session.with_response s ~body:form `POST path (fun resp ->
              ok
                (let* b = Client.Body.to_string resp.body in
                 return (resp.status, Result.value b ~default:"ERR")))
        in
        show label r;
        return ()
      in
      let* () = post "307 elsewhere" "/oauth/token" in
      let* () = post "307 same origin" "/same" in
      let* () = post "303 elsewhere" "/see-other" in
      let* () =
        post "307 elsewhere, allowed"
          ~s:
            (Session.with_
               ~redirects:{ Redirect.default with cross_origin_body = true }
               s)
          "/oauth/token"
      in
      Client.close client;
      return ());
  Vrun.settle ()

(* The cache never gives one user's response to another: the jar's cookies
   are in the key; with a [prepare] hook, only a response with an ETag is
   kept; a response after a redirect elsewhere, or with Vary: *, is not
   kept. The server answers 304 to any If-Modified-Since. *)
let () =
  print "== response cache, users apart";
  Vrun.reset ();
  let date = "Tue, 01 Dec 2026 10:00:00 GMT" in
  let app host =
    S.create () (fun req ->
        let h = Headers.get req.headers in
        let who =
          match (h "authorization", h "cookie") with
          | Some a, _ -> a
          | None, Some c -> c
          | None, None -> "nobody"
        in
        let ims = h "if-modified-since" and inm = h "if-none-match" in
        print "  %s%s: ims=%s inm=%s who=%s" host req.target
          (Option.value ims ~default:"-")
          (Option.value inm ~default:"-")
          who;
        let page headers =
          S.response ~headers 200 (String ("data of " ^ who))
        in
        let r =
          match req.target with
          | "/login?user=alice" | "/login?user=bob" ->
              let user =
                String.sub req.target 12 (String.length req.target - 12)
              in
              S.response ~headers:[ ("set-cookie", "user=" ^ user) ] 200 Empty
          | "/away" ->
              S.response
                ~headers:[ ("location", "http://other.test/me") ]
                302 Empty
          | "/etag" when inm = Some ("\"" ^ who ^ "\"") -> S.response 304 Empty
          | "/etag" -> page [ ("etag", "\"" ^ who ^ "\"") ]
          | "/vary" when inm <> None -> S.response 304 Empty
          | "/vary" -> page [ ("etag", "\"v\""); ("vary", "Accept, *") ]
          | _ when ims <> None -> S.response 304 Empty
          | _ -> page [ ("last-modified", date) ]
        in
        return r)
  in
  serve_by_host
    [ ("app.test", app "app.test"); ("other.test", app "other.test") ];
  Vrun.run (fun () ->
      let client = make_client () in
      let cache = Httpc_session.Cache.create () in
      let show label r =
        match r with
        | Ok (st, b) -> print "%s: %d [%s]" label st b
        | Error e -> print "%s: %s" label (Session.error_to_string e)
      in
      let get s label url =
        let* r = get_string s url in
        show label r;
        return ()
      in
      let jar = Cookie.Jar.create () in
      let s =
        Session.create ~base_url:"http://app.test/" ~cookies:jar ~cache
          ~now:Vrun.now client
      in
      let* () = get s "login alice" "/login?user=alice" in
      let* () = get s "alice" "/me" in
      let* () = get s "alice again" "/me" in
      let* () = get s "login bob" "/login?user=bob" in
      let* () = get s "bob" "/me" in
      let hook token (r : Session.request) =
        return
          {
            r with
            headers =
              ("Authorization", "Bearer " ^ token)
              :: List.filter
                   (fun (k, _) -> String.lowercase_ascii k <> "authorization")
                   r.headers;
          }
      in
      let base = Session.create ~base_url:"http://app.test/" ~cache client in
      let alice = Session.with_ ~prepare:(hook "alice") base
      and bob = Session.with_ ~prepare:(hook "bob") base in
      let* () = get alice "alice (prepare)" "/mine" in
      let* () = get bob "bob (prepare)" "/mine" in
      let* () = get alice "alice (prepare), etag" "/etag" in
      let* () = get alice "alice (prepare), etag again" "/etag" in
      let* () = get bob "bob (prepare), etag" "/etag" in
      let* () = get base "redirect elsewhere" "/away" in
      let* () = get base "redirect elsewhere again" "/away" in
      let* () = get base "vary *" "/vary" in
      let* () = get base "vary * again" "/vary" in
      Client.close client;
      return ());
  Vrun.settle ()

(* What a stored response needs does not change under it: a redirect or a
   retry that sets a cookie does not store one user's page for another, a
   session with a hook does not use an entry without an ETag, and a URL that
   begins to redirect is not answered with a 304. *)
let () =
  print "== response cache, a request that changes on the way";
  Vrun.reset ();
  let moved = ref false and busy = ref true in
  let app =
    S.create () (fun req ->
        let h = Headers.get req.headers in
        let who =
          match (h "authorization", h "cookie") with
          | Some a, _ -> a
          | None, Some c -> c
          | None, None -> "nobody"
        in
        let ims = h "if-modified-since" and inm = h "if-none-match" in
        print "  %s: ims=%s inm=%s who=%s" req.target
          (Option.value ims ~default:"-")
          (Option.value inm ~default:"-")
          who;
        let page v = S.response ~headers:v 200 (String ("data of " ^ who)) in
        let dated = [ ("last-modified", "Tue, 01 Dec 2026 10:00:00 GMT") ] in
        return
          (match req.target with
          | "/self" when who = "nobody" ->
              S.response
                ~headers:[ ("location", "/self"); ("set-cookie", "user=alice") ]
                302 Empty
          | "/busy" when !busy ->
              busy := false;
              S.response
                ~headers:[ ("retry-after", "1"); ("set-cookie", "user=bob") ]
                503 Empty
          | "/lies" when !busy ->
              busy := false;
              S.response
                ~headers:[ ("retry-after", "1"); ("set-cookie", "user=bob") ]
                503 Empty
          | "/lies" when who <> "nobody" -> S.response 304 Empty
          | "/moves" when !moved ->
              S.response ~headers:[ ("location", "/new") ] 302 Empty
          | _ when ims <> None || inm <> None -> S.response 304 Empty
          | "/moves" | "/new" -> page [ ("etag", "\"v\"") ]
          | _ -> page dated))
  in
  serve_by_host [ ("app.test", app) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let cache = Httpc_session.Cache.create () in
      let session () =
        Session.create ~base_url:"http://app.test/"
          ~cookies:(Cookie.Jar.create ()) ~cache
          ~retry:{ Httpc_session.default_retry with max_retries = 1 }
          ~now:Vrun.now client
      in
      let get s label url =
        let* r = get_string s url in
        (match r with
        | Ok (st, b) -> print "%s: %d [%s]" label st b
        | Error e -> print "%s: %s" label (Session.error_to_string e));
        return ()
      in
      let* () = get (session ()) "a redirect sets a cookie" "/self" in
      let* () = get (session ()) "another user" "/self" in
      let* () = get (session ()) "a retry sets a cookie" "/busy" in
      let* () = get (session ()) "another user" "/busy" in
      let* () = get (session ()) "stored for nobody" "/lies" in
      busy := true;
      let* () = get (session ()) "bob, and a 304 not asked for" "/lies" in
      let plain = Session.create ~base_url:"http://app.test/" ~cache client in
      let* () = get plain "no hook" "/page" in
      let hook (r : Session.request) =
        return { r with headers = ("Authorization", "Bearer eve") :: r.headers }
      in
      let* () =
        get (Session.with_ ~prepare:hook plain) "a hook, no ETag" "/page"
      in
      let* () = get plain "before the move" "/moves" in
      let* () = get plain "stored" "/moves" in
      moved := true;
      let* () = get plain "moved" "/moves" in
      let* () = get plain "moved, again" "/moves" in
      Client.close client;
      return ());
  Vrun.settle ()

(* The prepare hook knows where the session's own credentials go: a hook
   that adds a token only when [trusted] sends none past a redirect to
   another origin, nor to an absolute URL outside [base_url]. *)
let () =
  print "== prepare hook, trusted";
  Vrun.reset ();
  let server host =
    S.create () (fun req ->
        print "  %s%s auth=%s" host req.target
          (Option.value (Headers.get req.headers "authorization") ~default:"-");
        return
          (match req.target with
          | "/away" ->
              S.response
                ~headers:[ ("location", "http://other.test/x") ]
                302 Empty
          | "/around" ->
              S.response
                ~headers:[ ("location", "http://other.test/back") ]
                302 Empty
          | "/back" ->
              S.response
                ~headers:[ ("location", "http://api.test/y") ]
                302 Empty
          | _ -> S.response 200 (String "ok")))
  in
  serve_by_host
    [ ("api.test", server "api.test"); ("other.test", server "other.test") ];
  Vrun.run (fun () ->
      let client = make_client () in
      let hook (r : Session.request) =
        print "  prepare %s trusted=%b" r.url r.trusted;
        return
          (if r.trusted then
             { r with headers = ("Authorization", "Bearer fresh") :: r.headers }
           else r)
      in
      let s =
        Session.create ~base_url:"http://api.test/" ~prepare:hook client
      in
      let get s label url =
        let* r = get_string s url in
        (match r with
        | Ok (st, _) -> print "%s: %d" label st
        | Error e -> print "%s: %s" label (Session.error_to_string e));
        return ()
      in
      let* () = get s "base_url" "/here" in
      let* () = get s "redirect elsewhere" "/away" in
      let* () = get s "elsewhere and back" "/around" in
      let* () = get s "absolute elsewhere" "http://other.test/direct" in
      let no_base = Session.with_ ~base_url:None s in
      let* () =
        get no_base "no base_url, elsewhere then back" "http://other.test/back"
      in
      Client.close client;
      return ());
  Vrun.settle ()

(* A session's budget includes preparation, queueing and connecting. Only
   the whole-transfer deadline still runs while the body is read. *)
let () =
  print "== session deadlines";
  let url = "http://api.test/save" in
  let check label ~connect ~reply ?timeout ?session_timeout
      ?(prepare_delay = 0.) ?(queued = false) ~send () =
    Vrun.reset ();
    let hits = ref 0 in
    (Vrun.hosts :=
       fun _ ->
         Vrun.Slow
           ( connect,
             fun () ->
               Server.create (fun reqd ->
                   incr hits;
                   Vrun.after reply (fun () ->
                       let headers =
                         Httpun.Headers.of_list [ ("content-length", "0") ]
                       in
                       Httpun.Reqd.respond_with_string reqd
                         (Httpun.Response.create ~headers `OK)
                         "")) ));
    Vrun.run (fun () ->
        let client =
          Client.create ~tls:C.No_tls
            ~config:
              {
                C.default_config with
                max_connections = 1;
                cleartext = C.Cleartext_anywhere;
                proxy = C.No_proxy;
              }
            ()
        in
        let prepare =
          if prepare_delay = 0. then None
          else
            Some
              (fun req ->
                let* () = Client.Io.sleep client prepare_delay in
                return req)
        in
        let s =
          Session.create ?headers_timeout:session_timeout ?prepare client
        in
        let first =
          if queued then get_string s url else return (Ok (200, ""))
        in
        let* r =
          if send then
            let* r =
              Session.send s ?headers_timeout:timeout ~body:(Json "{}") `POST
                url
            in
            return
              (Result.map
                 (fun (resp : Session.response) ->
                   Client.Body.abort resp.body;
                   resp.status)
                 r)
          else
            let* r = post_json s ?headers_timeout:timeout url "{}" in
            return (Result.map fst r)
        in
        print "%s: %s after %gs" label
          (match r with
          | Ok n -> string_of_int n
          | Error (`Http { reason = `Timeout _; sent; _ }) ->
              Printf.sprintf "timeout sent=%b" sent
          | Error e -> Session.error_to_string e)
          (Vrun.now ());
        let* _ = first in
        let* () = Client.Io.sleep client 2. in
        print "  requests received: %d" !hits;
        Client.close client;
        return ());
    Vrun.settle ()
  in
  check "connect, timeout" ~connect:1. ~reply:0. ~timeout:0.1 ~send:false ();
  check "connect, session_timeout" ~connect:1. ~reply:0. ~session_timeout:0.1
    ~send:true ();
  check "queue" ~connect:0. ~reply:1. ~timeout:0.1 ~queued:true ~send:true ();
  check "connect then wait for headers" ~connect:0.2 ~reply:0.2 ~timeout:0.3
    ~send:false ();
  check "prepare" ~connect:0. ~reply:0. ~prepare_delay:1. ~timeout:0.1
    ~send:false ()

(* Different resources can have the same ETag. Even if the original URL
   already has a cached response, a rewritten request gets no validator. *)
let () =
  print "== cache, prepare changes the resource";
  Vrun.reset ();
  let app =
    S.create () (fun req ->
        let inm = Headers.get req.headers "if-none-match" in
        print "  %s validator=%s" req.target (Option.value inm ~default:"-");
        let headers = [ ("etag", "\"1\"") ] in
        return
          (if inm = Some "\"1\"" then S.response ~headers 304 Empty
           else S.response ~headers 200 (String req.target)))
  in
  serve_by_host [ ("api.test", app) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let base =
        Session.create
          ~cache:(Httpc_session.Cache.create ())
          ~base_url:"http://api.test/" client
      in
      let as_user user =
        Session.with_
          ~prepare:(fun r -> return { r with url = r.url ^ user })
          base
      in
      let get s =
        let* r = get_string s "/user/" in
        print "  got %s"
          (match r with Ok (_, b) -> b | Error e -> Session.error_to_string e);
        return ()
      in
      let* () = get (as_user "alice") in
      let* () = get (as_user "bob") in
      let* () = get base in
      let* () = get (as_user "bob") in
      let* () = get base in
      Client.close client;
      return ());
  Vrun.settle ()

(* The error says that the request was sent if an earlier attempt was: the
   server may have processed it. *)
let () =
  print "== sent, over the attempts";
  let check label ~status ?(headers = []) ?(slow_prepare = false)
      ?(refuse_second = false) ?timeout () =
    Vrun.reset ();
    let hits = ref 0 in
    let app =
      S.create () (fun _ ->
          incr hits;
          return
            (S.response
               ~headers:(("connection", "close") :: headers)
               status Empty))
    in
    serve_by_host [ ("api.test", app) ];
    let hosts = !Vrun.hosts in
    let opened = ref 0 in
    (Vrun.hosts :=
       fun h ->
         incr opened;
         if refuse_second && !opened > 1 then Vrun.Refuse else hosts h);
    Vrun.run (fun () ->
        let client = make_client () in
        let one how =
          hits := 0;
          opened := 0;
          let prepared = ref 0 in
          let prepare r =
            incr prepared;
            let* () =
              if slow_prepare && !prepared > 1 then Client.Io.sleep client 5.
              else return ()
            in
            return r
          in
          let s =
            Session.create ~prepare
              ~retry:{ Httpc_session.default_retry with max_retries = 1 }
              client
          in
          let url = "http://api.test/pay" in
          let body = Session.Json "{}" in
          let* r =
            match how with
            | `Request ->
                Session.with_response s ~body ?headers_timeout:timeout
                  ~idempotent:true `POST url (fun r -> ok (return r.status))
            | `Send ->
                let* r =
                  Session.send s ~body ?headers_timeout:timeout ~idempotent:true
                    `POST url
                in
                return
                  (Result.map
                     (fun (r : Session.response) ->
                       Client.Body.abort r.body;
                       r.status)
                     r)
          in
          print "%s, %s: %s, received: %d" label
            (match how with `Request -> "request" | `Send -> "send")
            (match r with
            | Ok n -> string_of_int n
            | Error (`Http e) -> Printf.sprintf "error, sent=%b" e.sent
            | Error e -> Session.error_to_string e)
            !hits;
          return ()
        in
        let* () = one `Request in
        let* () = one `Send in
        Client.close client;
        return ());
    Vrun.settle ()
  in
  let redirect = [ ("location", "/next") ]
  and later = [ ("retry-after", "1") ] in
  check "a redirect, then no time" ~status:307 ~headers:redirect
    ~slow_prepare:true ~timeout:1. ();
  check "a redirect, then no connection" ~status:307 ~headers:redirect
    ~refuse_second:true ();
  check "a 503, then no time" ~status:503 ~headers:later ~slow_prepare:true
    ~timeout:2. ();
  check "a 503, then no connection" ~status:503 ~headers:later
    ~refuse_second:true ()

(* The whole response, its URL after redirects, and its headers from the
   cache. *)
let () =
  print "== Session.request";
  Vrun.reset ();
  let app =
    S.create () (fun req ->
        return
          (match req.target with
          | "/old" -> S.response ~headers:[ ("location", "/new") ] 302 Empty
          | "/tagged" when Headers.get req.headers "if-none-match" <> None ->
              S.response ~headers:[ ("etag", "\"1\""); ("x-n", "2") ] 304 Empty
          | "/tagged" ->
              S.response
                ~headers:[ ("etag", "\"1\""); ("x-n", "1") ]
                200 (String "tagged")
          | _ -> S.response 404 (String "missing")))
  in
  serve_by_host [ ("api.test", app) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let s =
        Session.create ~base_url:"http://api.test/"
          ~cache:(Httpc_session.Cache.create ())
          client
      in
      let show path =
        let* r = Session.request s `GET path in
        (match r with
        | Ok r ->
            print "%s: %d %S from %s, x-n: %s" path r.status r.body r.url
              (Option.value (Headers.get r.headers "x-n") ~default:"none")
        | Error e -> print "%s: %s" path (Session.error_to_string e));
        return ()
      in
      let* () = show "/old" in
      let* () = show "/tagged" in
      let* () = show "/tagged" in
      Client.close client;
      let* () = show "/tagged" in
      return ());
  Vrun.settle ()

(* A token for each attempt, sent only where the credentials go. *)
let () =
  print "== a bearer token provider";
  Vrun.reset ();
  let calls = ref 0 and busy = ref 0 in
  let auth (req : S.request) =
    Option.value (Headers.get req.headers "authorization") ~default:"none"
  in
  let api =
    S.create () (fun req ->
        return
          (match req.target with
          | "/busy" when !busy > 0 ->
              decr busy;
              print "  503 to %s" (auth req);
              S.response ~headers:[ ("retry-after", "1") ] 503 Empty
          | "/away" ->
              S.response
                ~headers:[ ("location", "http://other.test/") ]
                302 Empty
          | "/dated" ->
              if Headers.mem req.headers "if-modified-since" then
                print "  the cache was used";
              S.response
                ~headers:[ ("last-modified", "Mon, 01 Jan 2024 00:00:00 GMT") ]
                (if Headers.mem req.headers "if-modified-since" then 304
                 else 200)
                (if Headers.mem req.headers "if-modified-since" then Empty
                 else String (auth req))
          | _ -> S.response 200 (String (auth req))))
  in
  let other =
    S.create () (fun req -> return (S.response 200 (String (auth req))))
  in
  serve_by_host [ ("api.test", api); ("other.test", other) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let token delay () =
        incr calls;
        let n = !calls in
        let* () = Client.Io.sleep client delay in
        return (Printf.sprintf "t%d" n)
      in
      let session delay =
        Session.create ~base_url:"http://api.test/"
          ~headers:[ ("Authorization", "default") ]
          ~cache:(Httpc_session.Cache.create ())
          ~auth:(`Bearer_provider (token delay))
          client
      in
      let show ?headers ?headers_timeout s url =
        calls := 0;
        let* r = Session.request s ?headers ?headers_timeout `GET url in
        print "%s: %s; calls: %d" url
          (match r with Ok r -> r.body | Error e -> Session.error_to_string e)
          !calls;
        return ()
      in
      let s = session 0. in
      let* () = show s "/" in
      busy := 1;
      let* () = show s "/busy" in
      let* () = show s ~headers:[ ("authorization", "mine") ] "/" in
      let* () = show s "/away" in
      let* () = show s "http://other.test/direct" in
      (* Same token reuses the cache; a different token must not. *)
      let* () = show s "/dated" in
      let* () = show s "/dated" in
      let next_tok = ref 0 in
      let rotating =
        Session.create ~base_url:"http://api.test/"
          ~cache:(Httpc_session.Cache.create ())
          ~auth:
            (`Bearer_provider
               (fun () ->
                 incr next_tok;
                 return (Printf.sprintf "u%d" !next_tok)))
          client
      in
      let* () = show rotating "/dated" in
      let* () = show rotating "/dated" in
      let* () = show (session 5.) ~headers_timeout:1. "/" in
      Client.close client;
      return ());
  Vrun.settle ()

(* Eager auth validation and prepare-hook cache isolation. *)
let () =
  print "== auth validation and prepare cache safety";
  Vrun.reset ();
  let api =
    S.create () (fun req ->
        let who =
          Option.value (Headers.get req.headers "authorization") ~default:"none"
        in
        let headers =
          match req.target with
          | "/vary" -> [ ("etag", "\"v1\""); ("vary", "Authorization") ]
          | "/priv" -> [ ("etag", "\"v1\""); ("cache-control", "private") ]
          | _ -> [ ("etag", "\"v1\"") ]
        in
        if Headers.mem req.headers "if-none-match" then
          return (S.response ~headers 304 Empty)
        else return (S.response ~headers 200 (String who)))
  in
  serve_by_host [ ("api.test", api) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let bad auth =
        try
          ignore (Session.create ~auth client);
          false
        with Invalid_argument _ -> true
      in
      print "reject invalid basic=%b bearer=%b"
        (bad (`Basic ("a:b", "p")))
        (bad (`Bearer "tok\r\n"));
      let current = ref "Bearer alice" in
      let s =
        Session.create ~base_url:"http://api.test/"
          ~cache:(Httpc_session.Cache.create ())
          ~prepare:(fun r ->
            return
              {
                r with
                headers = Headers.set r.headers "Authorization" !current;
              })
          client
      in
      let check path =
        current := "Bearer alice";
        let* r1 = Session.request s `GET path in
        current := "Bearer bob";
        let* r2 = Session.request s `GET path in
        print "%s: %s / %s" path
          (match r1 with
          | Ok r -> r.body
          | Error e -> Session.error_to_string e)
          (match r2 with
          | Ok r -> r.body
          | Error e -> Session.error_to_string e);
        return ()
      in
      let* () = check "/vary" in
      let* () = check "/priv" in
      Client.close client;
      return ());
  Vrun.settle ()

(* Rotating Bearer_provider on retry must not reuse or poison attempt 0's cache
   entry. *)
let () =
  print "== bearer provider retry with cache";
  Vrun.reset ();
  let fail_once = ref false in
  let api =
    S.create () (fun req ->
        let who =
          Option.value (Headers.get req.headers "authorization") ~default:"none"
        in
        let has_ims = Headers.mem req.headers "if-modified-since" in
        if !fail_once then (
          fail_once := false;
          print "  503 to %s (ims=%b)" who has_ims;
          return (S.response ~headers:[ ("retry-after", "0") ] 503 Empty))
        else (
          print "  serve %s (ims=%b)" who has_ims;
          if has_ims then
            return
              (S.response
                 ~headers:[ ("last-modified", "Mon, 01 Jan 2024 00:00:00 GMT") ]
                 304 Empty)
          else
            return
              (S.response
                 ~headers:[ ("last-modified", "Mon, 01 Jan 2024 00:00:00 GMT") ]
                 200 (String who))))
  in
  serve_by_host [ ("api.test", api) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let tokens = ref [ "u1"; "u1"; "u2"; "u1" ] in
      let next_token () =
        match !tokens with
        | tok :: rest ->
            tokens := rest;
            return tok
        | [] -> return "u1"
      in
      let s =
        Session.create ~base_url:"http://api.test/"
          ~cache:(Httpc_session.Cache.create ())
          ~auth:(`Bearer_provider next_token) client
      in
      let show label =
        let* r = Session.request s `GET "/item" in
        print "%s: %s" label
          (match r with Ok r -> r.body | Error e -> Session.error_to_string e);
        return ()
      in
      let* () = show "prime u1" in
      fail_once := true;
      let* () = show "retry u1->u2" in
      let* () = show "again u1" in
      Client.close client;
      return ());
  Vrun.settle ()

(* [release] is called once, also when the client never has the stream. *)
let () =
  print "== the release of a session's stream";
  Vrun.reset ();
  let app =
    S.create () (fun req ->
        let* body = S.Body.to_string req.body in
        return
          (if req.target = "/moved" then
             S.response ~headers:[ ("location", "/") ] 307 Empty
           else
             S.response 200
               (String (match body with Ok s -> s | Error _ -> "?"))))
  in
  serve_by_host [ ("api.test", app) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let replace (r : Session.request) =
        return { r with body = `String "replaced" }
      and slow (r : Session.request) =
        let* () = Client.Io.sleep client 5. in
        return r
      and failing _ = Vrun.fail (Failure "prepare") in
      let run label ?prepare ?headers_timeout url =
        let one how call =
          let released = ref 0 and left = ref 1 in
          let body =
            Session.stream ~content_type:"text/plain"
              ~release:(fun () -> incr released)
              (fun () ->
                decr left;
                return (if !left < 0 then None else Some "streamed"))
          in
          let s = Session.create ?prepare client in
          let* r =
            Vrun.catch
              (fun () ->
                let* r = call s body in
                return
                  (match r with
                  | Ok s -> s
                  | Error e -> Session.error_to_string e))
              (fun e -> return (Printexc.to_string e))
          in
          print "%s, %s: %s; released: %d" label how r !released;
          return ()
        in
        let* () =
          one "request" (fun s body ->
              let* r = Session.request s ~body ?headers_timeout `POST url in
              return
                (Result.map (fun (r : string Session.response_of) -> r.body) r))
        in
        one "send" (fun s body ->
            let* r = Session.send s ~body ?headers_timeout `POST url in
            match r with
            | Error e -> return (Error e)
            | Ok r ->
                let* b = Client.Body.to_string r.body in
                return (Result.map_error (fun e -> `Http e) b))
      in
      let url = "http://api.test/" in
      let* () = run "sent" url in
      let* () = run "no such URL" "nowhere" in
      let* () = run "redirected" "http://api.test/moved" in
      let* () = run "replaced" ~prepare:replace url in
      let* () = run "prepare fails" ~prepare:failing url in
      let* () = run "prepare is slow" ~prepare:slow ~headers_timeout:1. url in
      let* () = run "refused" "http://nobody.test/" in
      Client.close client;
      return ());
  Vrun.settle ()

(* A multipart body sent piece by piece is the one that [Multipart] encodes,
   and each part is released once, when it ends. *)
let () =
  print "== a streamed multipart body";
  Vrun.reset ();
  let app =
    S.create () (fun req ->
        let* body = S.Body.to_string req.body in
        let header name =
          Option.value (Headers.get req.headers name) ~default:"none"
        in
        return
          (S.response 200
             (String
                (match body with
                | Error _ -> "no body"
                | Ok body ->
                    let parts =
                      match Multipart.parse ~boundary:"XX" body with
                      | Error m -> m
                      | Ok parts ->
                          String.concat "; "
                            (List.map
                               (fun (p : Multipart.part) ->
                                 Printf.sprintf "%s %s %s %S" p.name
                                   (Option.value p.filename ~default:"-")
                                   (Option.value p.content_type ~default:"-")
                                   p.data)
                               parts)
                    in
                    let same =
                      match Multipart.parse ~boundary:"XX" body with
                      | Ok parts ->
                          snd (Multipart.encode ~boundary:"XX" parts) = body
                      | Error _ -> false
                    in
                    Printf.sprintf "%s, length %s (%b), as encode: %b: %s"
                      (header "content-type") (header "content-length")
                      (header "content-length"
                      = string_of_int (String.length body))
                      same parts))))
  in
  serve_by_host [ ("api.test", app) ];
  Vrun.run (fun () ->
      let client = make_client () in
      let s = Session.create ~boundary:(fun () -> "XX") client in
      let run label ?(content_type = "text/plain") ?(url = "http://api.test/")
          ~length pieces =
        let log = ref [] in
        let part name : Session.stream_part =
          let left = ref pieces in
          let next () =
            match !left with
            | [] -> return None
            | p :: rest ->
                left := rest;
                log := (name ^ ":" ^ p) :: !log;
                return (Some p)
          in
          {
            name;
            filename = Some (name ^ ".txt");
            content_type = Some content_type;
            data =
              Data_stream
                {
                  length;
                  next;
                  release = (fun () -> log := (name ^ " released") :: !log);
                };
          }
        in
        let* r =
          Vrun.catch
            (fun () ->
              let* r =
                Session.request s
                  ~body:
                    (Multipart_stream
                       [
                         part "a";
                         {
                           name = "note";
                           filename = None;
                           content_type = None;
                           data = Data "hi";
                         };
                         part "b";
                       ])
                  `POST url
              in
              return
                (match r with
                | Ok r -> r.body
                | Error e -> Session.error_to_string e))
            (fun e -> return (Printexc.to_string e))
        in
        print "%s: %s" label r;
        print "  %s" (String.concat ", " (List.rev !log));
        return ()
      in
      let* () = run "lengths known" ~length:(Some 5L) [ "one"; "tw" ] in
      let* () = run "no length" ~length:None [ "one"; ""; "two" ] in
      let* () = run "empty" ~length:(Some 0L) [] in
      let* () = run "too long" ~length:(Some 2L) [ "one" ] in
      let* () = run "too short" ~length:(Some 9L) [ "one" ] in
      let* () =
        run "refused" ~url:"http://nobody.test/" ~length:None [ "one" ]
      in
      let* () = run "not valid" ~content_type:"a\nb" ~length:None [ "one" ] in
      (* The helpers also take a whole response. *)
      let* r = Session.request s `GET "http://api.test/" in
      (match r with
      | Ok r ->
          print "helpers: %s, %b, %d links"
            (Option.value (Session.header r "Content-Length") ~default:"none")
            (Session.content_type r = None)
            (List.length (Session.links r))
      | Error e -> print "%s" (Session.error_to_string e));
      Client.close client;
      return ());
  Vrun.settle ()

(* A session opens an upgraded connection with its base URL, its credentials
   and its cookies. *)
let () =
  print "== upgrade";
  Vrun.reset ();
  let jar = Cookie.Jar.create () in
  let header (r : S.request) name =
    Option.value (Headers.get r.headers name) ~default:"none"
  in
  let handler (r : S.request) =
    print "  %s, authorization: %s, cookie: %s, x-signed: %s" r.target
      (header r "authorization") (header r "cookie") (header r "x-signed");
    if r.target = "/v1/refused" then
      return (S.response ~headers:[ ("Set-Cookie", "b=2") ] 401 (String "no"))
    else if r.target = "/v1/moved" then
      return (S.response ~headers:[ ("Location", "/v1/a") ] 302 Empty)
    else
      return
        (S.upgrade
           ~headers:[ ("Set-Cookie", "a=1") ]
           ~protocol:"test"
           (fun u ->
             let* _ = S.Upgraded.write u "hello" in
             return ()))
  in
  let srv = S.create () handler in
  (Vrun.hosts :=
     fun _ -> Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve srv sock)));
  Vrun.run (fun () ->
      let client = make_client () in
      let session prepare =
        Session.create ~base_url:"http://api.test/v1/" ~cookies:jar
          ~auth:(`Bearer_provider (fun () -> return "token"))
          ~on_response:(fun ~status ~headers:_ -> print "  status %d" status)
          ~prepare client
      in
      let s =
        session (fun r ->
            return
              {
                r with
                headers =
                  Headers.set r.headers "X-Signed" (string_of_bool r.trusted);
              })
      in
      let call ?query ?headers_timeout s url =
        let* r =
          Session.upgrade s ?query ?headers_timeout ~protocol:"test" `GET url
        in
        match r with
        | Error e ->
            print "%s: %s" url (C.error_to_string e);
            return ()
        | Ok (`Response resp) ->
            let* b = Client.Body.to_string resp.body in
            print "%s: %d %s" url resp.status (Result.value b ~default:"error");
            return ()
        | Ok (`Upgraded u) ->
            let* r = Client.Upgraded.read u in
            print "%s: %s" url
              (match r with Ok (Some s) -> s | _ -> "nothing");
            Client.Upgraded.close u;
            return ()
      in
      let* () = call s ~query:[ ("q", "a b") ] "events" in
      let* () = call s "ws://api.test/v1/again" in
      let* () = call s "ws://other.test/away" in
      let* () = call s "refused" in
      let* () = call s "moved" in
      let slow =
        session (fun r ->
            let* () = Client.Io.sleep client 5. in
            return r)
      in
      let* () = call slow ~headers_timeout:1. "events" in
      let none = Session.create client in
      let* () = call none "events" in
      Client.close client;
      return ());
  Vrun.settle ()

(* The error names the limit that the program gave, though a session gives the
   client all of them as its [headers_timeout]. *)
let () =
  print_endline "== which limit ran out";
  Vrun.reset ();
  (Vrun.hosts := fun _ -> Vrun.Serve (fun () -> Server.create (fun _ -> ())));
  Vrun.run (fun () ->
      let client =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with cleartext = C.Cleartext_anywhere }
          ()
      in
      let one label ?session_limit ?slow ?start_timeout ?attempt_timeout
          ?headers_timeout ?total_timeout () =
        let prepare =
          Option.map
            (fun d r ->
              let* () = Client.Io.sleep client d in
              return r)
            slow
        in
        let s = Session.create ?headers_timeout:session_limit ?prepare client in
        let* r =
          Session.request s ?start_timeout ?attempt_timeout ?headers_timeout
            ?total_timeout `GET "http://api.test/"
        in
        Printf.printf "%s: %s\n%!" label
          (match r with
          | Ok _ -> "answered"
          | Error e -> Session.error_to_string e);
        return ()
      in
      let* r =
        Client.request client ~total_timeout:1. `GET "http://api.test/"
      in
      Printf.printf "client, total: %s\n%!"
        (match r with Ok _ -> "answered" | Error e -> C.error_to_string e);
      let* () = one "total" ~total_timeout:1. () in
      let* () = one "headers" ~headers_timeout:1. () in
      let* () = one "headers first" ~headers_timeout:1. ~total_timeout:2. () in
      let* () = one "total first" ~headers_timeout:2. ~total_timeout:1. () in
      let* () = one "the session's" ~session_limit:1. ~total_timeout:2. () in
      let* () = one "attempt first" ~attempt_timeout:1. ~total_timeout:2. () in
      let* () = one "total, slow prepare" ~slow:5. ~total_timeout:1. () in
      (Vrun.hosts := fun _ -> Vrun.Hang);
      let* () = one "start" ~slow:5. ~start_timeout:1. () in
      Client.close client;
      return ())
