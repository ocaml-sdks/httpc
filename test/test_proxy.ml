open Httpc_test_support
(* Proxies: which one a URL goes through, from the environment as libcurl
   reads it, or from the configuration; the proxy's URL; its answer to
   CONNECT; and, on the virtual runner, requests through a proxy: http in
   absolute form, https through a tunnel with either TLS and either
   protocol, refusals, proxies that close or send too much, and the
   credentials. *)

module C = Httpc.Client
module P = Httpc.Proxy
module Client = C.Make (Vrun)
module H = Httpun

let print fmt = Printf.printf (fmt ^^ "\n%!")
let ( let* ) = Vrun.bind
let failed = ref 0

let check what ok =
  if not ok then (
    incr failed;
    print "  FAILED: %s" what)

let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
  go 0

(* The password of the proxies' URLs below, and its form in a
   Proxy-Authorization header: neither may appear in an error. *)
let secret = "s3cret"
let secret_header = "dXNlcjpzM2NyZXQ=" (* base64 of "user:s3cret" *)

let no_secret what m =
  check
    (Printf.sprintf "%s gives no credentials" what)
    (not (contains m secret || contains m secret_header))

let show_proxy = function
  | Ok None -> "direct"
  | Ok (Some (p : P.t)) ->
      Printf.sprintf "via %s%s"
        (P.authority ~host:p.host ~port:p.port)
        (match p.authorization with Some a -> " (" ^ a ^ ")" | None -> "")
  | Error m ->
      no_secret "a proxy's error" m;
      "error: " ^ m

(* {1 The environment, as libcurl 8.20 reads it} *)

let env vars urls =
  print "-- %s"
    (if vars = [] then "(no variables)"
     else String.concat " " (List.map (fun (n, v) -> n ^ "=" ^ v) vars));
  let choose = P.resolve ~getenv:(fun n -> List.assoc_opt n vars) From_env in
  List.iter
    (fun url ->
      match Httpc.Url.parse url with
      | Error m -> print "  %s: bad URL: %s" url m
      | Ok u ->
          print "  %s: %s" url (show_proxy (choose ~https:u.https ~host:u.host)))
    urls

let both = [ "http://example.com/"; "https://example.com/" ]

let () =
  print "== the environment";
  env [] both;
  env [ ("http_proxy", "http://p1.test:3128") ] both;
  (* httpoxy: HTTP_PROXY may come from a request's Proxy header. *)
  env [ ("HTTP_PROXY", "http://evil.test:80") ] both;
  env [ ("HTTPS_PROXY", "p2.test:8080") ] both;
  env
    [
      ("https_proxy", "http://lower.test:1");
      ("HTTPS_PROXY", "http://upper.test:2");
    ]
    both;
  (* An empty variable counts as unset. *)
  env [ ("https_proxy", ""); ("HTTPS_PROXY", "http://upper.test:2") ] both;
  env [ ("ALL_PROXY", "http://all.test:3") ] both;
  env
    [
      ("all_proxy", "http://lower.test:3"); ("ALL_PROXY", "http://upper.test:3");
    ]
    both;
  env
    [
      ("http_proxy", "http://p1.test:3128"); ("ALL_PROXY", "http://all.test:3");
    ]
    both;
  env
    [ ("https_proxy", "http://p2.test"); ("all_proxy", "http://all.test:3") ]
    both;
  env [ ("http_proxy", "http://user:" ^ secret ^ "@p1.test:3128") ] both;
  env [ ("https_proxy", "https://secure.test") ] both;
  env [ ("https_proxy", "socks5://user:" ^ secret ^ "@socks.test:1080") ] both

(* {1 NO_PROXY} *)

let no_proxy list urls =
  env
    [
      ("http_proxy", "http://p.test:1");
      ("https_proxy", "http://p.test:1");
      ("NO_PROXY", list);
    ]
    urls

let () =
  print "== NO_PROXY";
  no_proxy "*" [ "http://example.com/"; "https://10.0.0.1/" ];
  no_proxy "example.com"
    [
      "http://example.com/";
      "http://www.example.com/";
      "http://a.b.example.com:8080/";
      "http://notexample.com/";
      "http://example.com.evil.test/";
      "http://EXAMPLE.com/";
      "http://example.com./";
    ];
  no_proxy ".example.com" [ "http://example.com/"; "http://www.example.com/" ];
  no_proxy "Example.Com." [ "http://www.example.com/" ];
  no_proxy " localhost , 127.0.0.1,,::1 "
    [
      "http://localhost/";
      "http://127.0.0.1/";
      "http://[::1]/";
      "http://127.0.0.2/";
      "http://localhost.localdomain/";
    ];
  no_proxy "10.0.0.0/8,fd00::/8,192.168.1.1/32"
    [
      "http://10.1.2.3/";
      "http://11.0.0.1/";
      "http://[fd12::1]/";
      "http://[fe80::1]/";
      "http://192.168.1.1/";
      "http://192.168.1.2/";
    ];
  (* /0 is the address itself, for IPv4 as for IPv6. *)
  no_proxy "127.0.0.1/0,::1/0"
    [
      "http://127.0.0.1/"; "http://127.0.0.2/"; "http://[::1]/"; "http://[::2]/";
    ];
  (* Names do not match addresses, nor addresses names. *)
  no_proxy "localhost,10.0.0.1"
    [ "http://127.0.0.1/"; "http://10.0.0.1.example/" ];
  (* No ports. *)
  no_proxy "example.com:443"
    [ "https://example.com/"; "https://example.com:443/" ];
  (* A blank not followed by a comma ends the list. *)
  no_proxy "a.test b.test,c.test"
    [ "http://a.test/"; "http://b.test/"; "http://c.test/" ];
  (* "*" is a wildcard alone only. *)
  no_proxy "*,x.test" [ "http://example.com/"; "http://x.test/" ];
  no_proxy "*.example.com" [ "http://www.example.com/" ];
  env
    [
      ("http_proxy", "http://p.test:1");
      ("no_proxy", "a.test");
      ("NO_PROXY", "b.test");
    ]
    [ "http://a.test/"; "http://b.test/" ];
  (* A host to reach directly goes directly, even when the proxy is not
     valid. *)
  env
    [ ("https_proxy", "socks5://socks.test"); ("NO_PROXY", "example.com") ]
    [ "https://example.com/"; "https://other.test/" ]

(* {1 The configuration} *)

let () =
  print "== the configuration";
  let vars =
    [ ("http_proxy", "http://env.test:1"); ("NO_PROXY", "example.com") ]
  in
  let getenv n = List.assoc_opt n vars in
  let show config =
    let choose = P.resolve ~getenv config in
    List.iter
      (fun (https, host) ->
        print "  %s://%s: %s"
          (if https then "https" else "http")
          host
          (show_proxy (choose ~https ~host)))
      [ (false, "example.com"); (false, "other.test"); (true, "other.test") ]
  in
  print "-- No_proxy, with %s" "http_proxy and NO_PROXY set";
  show No_proxy;
  print "-- Proxy, with its own list: the environment is not read";
  show (Proxy { url = "http://given.test:8080"; no_proxy = "other.test" });
  print "-- Proxy, not valid";
  show (Proxy { url = "socks5://given.test"; no_proxy = "" })

(* {1 The proxy's URL} *)

let () =
  print "== the proxy's URL";
  List.iter
    (fun url ->
      print "  %s: %s"
        (if contains url secret then "(with the password)" else url)
        (show_proxy (Result.map Option.some (P.of_url url))))
    [
      "http://proxy.test:3128";
      "proxy.test";
      "HTTP://Proxy.Test:3128/path?query";
      "http://[::1]:3128/";
      "http://10.0.0.1";
      "http://user:" ^ secret ^ "@proxy.test:3128";
      "http://user:s%33cret@proxy.test:3128";
      "http://user@proxy.test";
      "http://us%3Aer:pa:ss@proxy.test";
      "http://a@b:c@proxy.test";
      "http://@proxy.test";
      "http://proxy.test:0";
      "http://proxy.test:65536";
      "http://proxy.test:3128x";
      "http://:3128";
      "http://user:" ^ secret ^ "@";
      "http://pro xy.test";
      "https://proxy.test";
      "socks5h://user:" ^ secret ^ "@proxy.test";
      "socks4://proxy.test";
      "ftp://proxy.test";
      "a b://user:" ^ secret ^ "@proxy.test";
    ]

(* {1 The answer to CONNECT} *)

let show_feed = function
  | `More -> "more"
  | `Established -> "established"
  | `Refused s -> Printf.sprintf "refused: %d" s
  | `Malformed m -> "malformed: " ^ m

(* The result of feeding [s] at once, and checks that each way of cutting
   it in two gives the same. *)
let feed s =
  let once pieces =
    let r = P.reader () in
    List.fold_left (fun _ p -> P.feed r p) `More pieces
  in
  let whole = once [ s ] in
  for i = 1 to String.length s - 1 do
    let cut = once [ String.sub s 0 i; String.sub s i (String.length s - i) ] in
    check (Printf.sprintf "%S cut at %d: %s" s i (show_feed cut)) (cut = whole)
  done;
  print "  %S: %s"
    (if String.length s > 80 then String.sub s 0 40 ^ "..." else s)
    (show_feed whole)

let () =
  print "== the answer to CONNECT";
  List.iter feed
    [
      "HTTP/1.1 200 Connection established\r\n\r\n";
      "HTTP/1.0 200 OK\r\n\r\n";
      "HTTP/1.1 204\r\n\r\n";
      "HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\n";
      "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n";
      "HTTP/1.1 200 OK\n\n";
      "HTTP/1.1 200 OK\r\nVia: 1.1 proxy\n\r\n";
      "HTTP/1.1 200 OK\r\n";
      "HTTP/1.1 200 OK\r\n\r\nX";
      "HTTP/1.1 407 Proxy Authentication Required\r\n\
       Proxy-Authenticate: Basic realm=\"proxy\"\r\n\
       Content-Length: 5\r\n\
       \r\n\
       nope!";
      "HTTP/1.1 502 Bad Gateway\r\n\r\n";
      "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\n\r\n";
      "HTTP/1.1 2000 OK\r\n\r\n";
      "HTTP/2 200\r\n\r\n";
      "SSH-2.0-OpenSSH_9.6\r\n\r\n";
    ];
  let big = "HTTP/1.1 200 OK\r\nX: " ^ String.make (P.max_head + 1) 'a' in
  let r = P.reader () in
  print "  a head larger than the limit: %s" (show_feed (P.feed r big));
  let r = P.reader () in
  let line = "X: " ^ String.make 1000 'a' ^ "\r\n" in
  let rec flood n =
    match P.feed r line with
    | `More when n < 1000 -> flood (n + 1)
    | res -> Printf.sprintf "%s, after %d lines" (show_feed res) n
  in
  ignore (P.feed r "HTTP/1.1 200 OK\r\n");
  print "  lines without end: %s" (flood 1)

(* {1 Through a proxy, on the virtual runner} *)

let respond ?(headers = []) reqd status body =
  H.Reqd.respond_with_string reqd
    (H.Response.create
       ~headers:
         (H.Headers.of_list
            (("Content-Length", string_of_int (String.length body)) :: headers))
       status)
    body

let proxy_url = "http://proxy.test:3128"
let proxy_url_with_password = "http://user:" ^ secret ^ "@proxy.test:3128"

let server_tls alpn =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ Certs.cert ], Certs.key))
       ~alpn_protocols:alpn ())

let authenticator =
  X509.Authenticator.chain_of_trust
    ~time:(fun () -> Some (Ptime_clock.now ()))
    [ Certs.ca ]

(* The origin: it says how the request came, and which of the headers
   that concern credentials it saw. *)
let credentials headers =
  List.filter_map
    (fun (n, v) ->
      match String.lowercase_ascii n with
      | "authorization" | "proxy-authorization" -> Some (n ^ ": " ^ v)
      | _ -> None)
    headers

let origin ?tls ?(h2 = false) () =
  let h1 reqd =
    let r = H.Reqd.request reqd in
    respond reqd `OK
      (Printf.sprintf "HTTP/1.1 %s%s" r.target
         (String.concat ""
            (List.map
               (fun c -> ", " ^ c)
               (credentials (H.Headers.to_list r.headers)))))
  in
  let h2 =
    if not h2 then None
    else
      Some
        (fun reqd ->
          let r = H2.Reqd.request reqd in
          let body =
            Printf.sprintf "HTTP/2 %s%s" r.target
              (String.concat ""
                 (List.map
                    (fun c -> ", " ^ c)
                    (credentials (H2.Headers.to_list r.headers))))
          in
          H2.Reqd.respond_with_string reqd
            (H2.Response.create
               ~headers:
                 (H2.Headers.of_list
                    [ ("content-length", string_of_int (String.length body)) ])
               `OK)
            body)
  in
  Server.create ?tls ?h2 h1

(* The proxy's connections, numbered from 1, and what each received. *)
let received : (int * Buffer.t) list ref = ref []

let show_received () =
  List.iter
    (fun (n, b) ->
      print "  the proxy's connection %d got %S" n (Buffer.contents b))
    (List.rev !received)

(* The proxy, and the hosts behind it, which a request that goes directly
   reaches too, in clear. *)
let proxy_host make =
  let n = ref 0 in
  received := [];
  Vrun.hosts :=
    fun (host, port) ->
      if host = "proxy.test" && port = 3128 then (
        incr n;
        let conn = !n in
        let b = Buffer.create 100 in
        received := (conn, b) :: !received;
        Vrun.Serve (fun () -> make conn b))
      else Vrun.Serve (fun () -> origin ())

(* An http proxy: each request gets a response that says what it was. *)
let forward_proxy () =
  proxy_host (fun conn b ->
      let pending = Buffer.create 100 in
      let rec server =
        lazy
          (Server.raw (fun s ->
               Buffer.add_string b s;
               Buffer.add_string pending s;
               let rec heads () =
                 let p = Buffer.contents pending in
                 match
                   Str.search_forward (Str.regexp_string "\r\n\r\n") p 0
                 with
                 | exception Not_found -> ()
                 | i ->
                     Buffer.clear pending;
                     Buffer.add_string pending
                       (String.sub p (i + 4) (String.length p - i - 4));
                     let line = String.sub p 0 (String.index p '\r') in
                     let body = Printf.sprintf "conn %d: %s" conn line in
                     Server.send (Lazy.force server)
                       (Printf.sprintf
                          "HTTP/1.1 200 OK\r\nContent-Length: %d\r\n\r\n%s"
                          (String.length body) body);
                     heads ()
               in
               heads ()))
      in
      Lazy.force server)

(* What a CONNECT proxy does once it has the request's head. *)
type answer =
  | Open of (unit -> Server.t)  (** 200, then the tunnel to that server *)
  | Answer of string  (** these bytes, then it closes *)
  | Then of string  (** these bytes, and nothing more *)
  | Close
  | Silent

let connect_proxy answer =
  proxy_host (fun _ b ->
      let head = Buffer.create 100 and answered = ref false in
      let rec server =
        lazy
          (Server.raw (fun s ->
               Buffer.add_string b s;
               if not !answered then (
                 Buffer.add_string head s;
                 if contains (Buffer.contents head) "\r\n\r\n" then (
                   answered := true;
                   let t = Lazy.force server in
                   match answer with
                   | Open origin ->
                       Server.send t
                         "HTTP/1.1 200 Connection established\r\n\r\n";
                       Server.open_tunnel t (origin ())
                   | Answer s ->
                       Server.send t s;
                       Server.close t
                   | Then s -> Server.send t s
                   | Close -> Server.close t
                   | Silent -> ()))))
      in
      Lazy.force server)

let fetch ?(headers = []) ?(label = "") client url =
  let* r =
    Client.send client { meth = "GET"; url; headers; body = Client.Empty }
  in
  match r with
  | Error e ->
      let m = C.error_to_string e in
      no_secret "an error" m;
      print "  %s%s%s" label m (if e.sent then "" else " [sent = false]");
      Vrun.return ()
  | Ok resp -> (
      let* body = Client.Body.to_string resp.body in
      match body with
      | Ok body ->
          print "  %s%d %s" label resp.status body;
          Vrun.return ()
      | Error e ->
          print "  %sbody: %s" label (C.error_to_string e);
          Vrun.return ())

(* The tests send http requests to hosts that are not local: in cleartext
   to any host, unless the test says otherwise. *)
let test name ?(proxy = proxy_url) ?(no_proxy = "") ?(tls = C.No_tls)
    ?(cleartext = C.Cleartext_anywhere) f =
  print "== %s" name;
  Vrun.reset ();
  let config =
    {
      C.default_config with
      tls;
      proxy = Proxy { url = proxy; no_proxy };
      cleartext;
    }
  in
  let client = Client.create ~config () in
  (match Vrun.run (fun () -> f client) with
  | () -> ()
  | exception e -> check ("the run failed: " ^ Printexc.to_string e) false);
  Vrun.settle ~d:100. ();
  show_received ();
  Client.close client;
  Vrun.settle ~d:100. ();
  check "connections closed once idle"
    (List.for_all (fun s -> s.Vrun.closed) !Vrun.sockets);
  check "no timer left" (!Vrun.timers = []);
  print "  connections opened: %d" (Client.opened client)

let () =
  test "http through a proxy: absolute form, Host" (fun client ->
      forward_proxy ();
      let* () = fetch client "http://example.test/a?b=c" in
      fetch client "http://Example.Test:8080/d"
        ~headers:[ ("Authorization", "Bearer origin") ])

let () =
  test "http through a proxy: one connection for two hosts" (fun client ->
      forward_proxy ();
      let* () = fetch client "http://one.test/" in
      let* () = fetch client "http://two.test/" in
      fetch client "http://one.test/again")

let () =
  test "http through a proxy, with credentials on each request"
    ~proxy:proxy_url_with_password (fun client ->
      forward_proxy ();
      let* () = fetch client "http://example.test/1" in
      fetch client "http://example.test/2"
        ~headers:[ ("Proxy-Authorization", "Basic theirs") ])

let () =
  test "http, a host in the no-proxy list goes directly" ~no_proxy:"direct.test"
    (fun client ->
      forward_proxy ();
      let* () = fetch client "http://direct.test/" in
      fetch client "http://example.test/")

let () =
  test "http, a proxy that cannot be used"
    ~proxy:("socks5://user:" ^ secret ^ "@proxy.test")
    (fun client ->
      forward_proxy ();
      fetch client "http://example.test/")

let () =
  test "http, a proxy that refuses connections" (fun client ->
      (Vrun.hosts := fun _ -> Vrun.Refuse);
      fetch client "http://example.test/")

let ocaml_tls = C.Ocaml_tls authenticator

let () =
  test "https through a tunnel, ocaml-tls, HTTP/1.1" ~tls:ocaml_tls
    (fun client ->
      connect_proxy (Open (origin ~tls:(server_tls [ "http/1.1" ])));
      let* () = fetch client "https://example.test/a" in
      fetch client "https://example.test/b")

let () =
  test "https through a tunnel, ocaml-tls, HTTP/2" ~tls:ocaml_tls (fun client ->
      connect_proxy
        (Open (origin ~tls:(server_tls [ "h2"; "http/1.1" ]) ~h2:true));
      let* () = fetch client "https://example.test/a" in
      fetch client "https://example.test/b")

let () =
  test "https through a tunnel, the runner's TLS, HTTP/1.1" ~tls:Runner_tls
    (fun client ->
      connect_proxy (Open (origin ~h2:false));
      fetch client "https://example.test/")

let () =
  test "https through a tunnel, the runner's TLS, HTTP/2" ~tls:Runner_tls
    (fun client ->
      connect_proxy (Open (origin ~h2:true));
      let* () = fetch client "https://example.test/a" in
      fetch client "https://example.test/b")

let () =
  test "https: a tunnel for each host" ~tls:Runner_tls (fun client ->
      connect_proxy (Open (origin ~h2:false));
      let* () = fetch client "https://one.test/" in
      let* () = fetch client "https://two.test:8443/" in
      fetch client "https://[2001:db8::1]/")

let () =
  test
    "https through a tunnel, with credentials: the proxy's to the proxy, the \
     host's to the host"
    ~proxy:proxy_url_with_password ~tls:ocaml_tls (fun client ->
      connect_proxy (Open (origin ~tls:(server_tls [ "http/1.1" ])));
      fetch client "https://example.test/"
        ~headers:[ ("Authorization", "Bearer origin") ])

let () =
  test "https: the proxy wants credentials (407)" ~tls:Runner_tls (fun client ->
      connect_proxy
        (Answer
           "HTTP/1.1 407 Proxy Authentication Required\r\n\
            Proxy-Authenticate: Basic realm=\"proxy\"\r\n\
            Content-Length: 14\r\n\
            \r\n\
            the proxy body");
      fetch client "https://example.test/")

let () =
  test "https: the proxy refuses the credentials (407)"
    ~proxy:proxy_url_with_password ~tls:Runner_tls (fun client ->
      connect_proxy
        (Answer
           "HTTP/1.1 407 Proxy Authentication Required\r\n\
            Content-Length: 0\r\n\
            \r\n");
      fetch client "https://example.test/")

let () =
  test "https: a refusal fails the requests that wait for the tunnel"
    ~tls:Runner_tls (fun client ->
      connect_proxy
        (Answer "HTTP/1.1 403 Forbidden\r\nContent-Length: 0\r\n\r\n");
      let done_ = ref 0 in
      List.iter
        (fun label ->
          Vrun.spawn () (fun () ->
              let* () = fetch ~label client "https://example.test/" in
              incr done_;
              Vrun.return ()))
        [ "first: "; "second: " ];
      Vrun.wait (fun k ->
          let rec wait () = if !done_ = 2 then k () else Vrun.after 0.1 wait in
          wait ();
          ignore))

let () =
  test "https: the proxy closes during CONNECT" ~tls:Runner_tls (fun client ->
      connect_proxy Close;
      fetch client "https://example.test/")

let () =
  test "https: the proxy closes in the middle of its answer" ~tls:Runner_tls
    (fun client ->
      connect_proxy (Answer "HTTP/1.1 200 Conn");
      fetch client "https://example.test/")

let () =
  test "https: bytes after the proxy's 200" ~tls:ocaml_tls (fun client ->
      connect_proxy (Then "HTTP/1.1 200 OK\r\n\r\nHTTP/1.1 200 OK\r\n\r\n");
      fetch client "https://example.test/")

let () =
  test "https: the proxy does not answer CONNECT, the connect timeout"
    ~tls:Runner_tls (fun client ->
      connect_proxy Silent;
      fetch client "https://example.test/")

let () =
  test "https: an answer to CONNECT that is not HTTP" ~tls:Runner_tls
    (fun client ->
      connect_proxy (Answer "SSH-2.0-OpenSSH_9.6\r\n\r\n");
      fetch client "https://example.test/")

let () =
  test "https: an answer to CONNECT that never ends" ~tls:Runner_tls
    (fun client ->
      connect_proxy
        (Then
           ("HTTP/1.1 200 OK\r\n"
           ^ String.concat ""
               (List.init 300 (fun _ -> "X: " ^ String.make 1000 'a' ^ "\r\n"))
           ));
      fetch client "https://example.test/")

let () =
  test "https: the tunnel opens, and the host's TLS fails" ~tls:ocaml_tls
    (fun client ->
      connect_proxy
        (Open
           (fun () ->
             Server.raw ignore |> fun s ->
             Server.close s;
             s));
      fetch client "https://example.test/")

let () =
  test "https: the user's own CONNECT is still refused" (fun client ->
      forward_proxy ();
      let* r =
        Client.send client
          {
            meth = "CONNECT";
            url = "http://example.test:443/";
            headers = [];
            body = Empty;
          }
      in
      (match r with
      | Error e -> print "  %s" (C.error_to_string e)
      | Ok _ -> print "  sent");
      Vrun.return ())

(* A request that switches protocols goes through a tunnel, ws too: a proxy
   that forwards requests would not pass the switch on. *)
let () =
  test "ws through a proxy: a tunnel, in clear too" (fun client ->
      connect_proxy
        (Open
           (fun () ->
             let rec s =
               lazy
                 (Server.raw (fun data ->
                      if contains data "\r\n\r\n" then
                        Server.send (Lazy.force s)
                          "HTTP/1.1 101 Switching Protocols\r\n\
                           Upgrade: websocket\r\n\
                           Connection: Upgrade\r\n\
                           \r\n\
                           hi"))
             in
             Lazy.force s));
      let* r =
        Client.upgrade client ~protocol:"websocket"
          {
            meth = "GET";
            url = "ws://example.test/chat";
            headers = [];
            body = Client.Empty;
          }
      in
      match r with
      | Ok (`Upgraded u) ->
          let* first = Client.Upgraded.read u in
          print "  switched, then %s"
            (match first with
            | Ok (Some s) -> s
            | Ok None -> "the end"
            | Error e -> C.error_to_string e);
          Client.Upgraded.close u;
          Vrun.return ()
      | Ok (`Response resp) ->
          print "  %d" resp.status;
          Vrun.return ()
      | Error e ->
          print "  %s" (C.error_to_string e);
          Vrun.return ())

let () =
  test "cleartext, local only: through a proxy, by the host's name"
    ~cleartext:C.Cleartext_local (fun client ->
      forward_proxy ();
      let* () = fetch client "http://example.test/" in
      let* () = fetch client "http://localhost/" in
      let* () = fetch client "http://127.0.0.1:8080/" in
      fetch client "http://[::1]/")

let () =
  test "cleartext, local only: https through a proxy is not affected"
    ~cleartext:C.Cleartext_local ~tls:ocaml_tls (fun client ->
      connect_proxy (Open (origin ~tls:(server_tls [ "http/1.1" ])));
      fetch client "https://example.test/")

let () =
  test "no cleartext: http fails, through a proxy or not"
    ~cleartext:C.No_cleartext ~no_proxy:"direct.test" (fun client ->
      forward_proxy ();
      let* () = fetch client "http://localhost/" in
      fetch client "http://direct.test/")

let () =
  test "cleartext, local only: a proxy that is not local, http and https"
    ~cleartext:C.Cleartext_local ~tls:ocaml_tls (fun client ->
      (Vrun.remote :=
         function
         | "proxy.test" -> [ Ipaddr.of_string_exn "192.0.2.7" ]
         | _ -> []);
      connect_proxy (Open (origin ~tls:(server_tls [ "http/1.1" ])));
      let* () = fetch client "http://localhost/" in
      fetch client "https://example.test/")

let () = print "== %d failed checks" !failed
