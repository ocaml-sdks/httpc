open Httpc_test_support
(* Proxies: which one a URL goes through, from the environment as libcurl
   reads it, or from the configuration; the proxy's URL; its answer to
   CONNECT; SOCKS5's exchange; and, on the virtual runner, requests through
   a proxy: http in absolute form, https through a tunnel with either TLS
   and either protocol, over TLS to an https:// proxy too, and through a
   SOCKS5 proxy; refusals, proxies that close or send too much, and the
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
      Printf.sprintf "via %s%s%s"
        (match p.kind with
        | Http -> ""
        | Https -> "https "
        | Socks5 -> "socks5 "
        | Socks5h -> "socks5h ")
        (P.authority ~host:p.host ~port:p.port)
        (match (p.authorization, p.credentials) with
        | Some a, _ -> " (" ^ a ^ ")"
        | None, Some (u, pw) ->
            no_secret "a SOCKS5 user" u;
            Printf.sprintf " (user %s, a password of %d bytes)"
              (if String.length u <= 16 then Printf.sprintf "%S" u
               else Printf.sprintf "of %d bytes" (String.length u))
              (String.length pw)
        | None, None -> "")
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
      match Navette_kit.Url.parse url with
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
  env [ ("https_proxy", "socks5://user:" ^ secret ^ "@socks.test:1080") ] both;
  env
    [ ("all_proxy", "socks5h://socks.test"); ("https_proxy", "https://p.test") ]
    both;
  env [ ("https_proxy", "socks4://socks.test") ] both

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
    [ ("https_proxy", "socks4://socks.test"); ("NO_PROXY", "example.com") ]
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
  show (Proxy { url = "socks4://given.test"; no_proxy = "" })

(* {1 The proxy's URL} *)

let () =
  print "== the proxy's URL";
  List.iter
    (fun url ->
      print "  %s: %s"
        (if contains url secret then "(with the password)"
         else if String.length url > 60 then
           Printf.sprintf "%s... (%d bytes)" (String.sub url 0 30)
             (String.length url)
         else url)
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
      "HTTPS://user:" ^ secret ^ "@proxy.test:8443";
      "socks5://proxy.test";
      "socks5h://user:" ^ secret ^ "@proxy.test";
      "socks5://user@[::1]:9050";
      "socks5://us%3Aer:pa%40ss@proxy.test";
      "socks5://" ^ String.make 255 'u' ^ ":" ^ String.make 255 'p'
      ^ "@proxy.test";
      "socks5://" ^ String.make 256 'u' ^ "@proxy.test";
      "socks5://user:" ^ String.make 254 'p' ^ "%41%41@proxy.test";
      "socks5://:" ^ secret ^ "@proxy.test";
      "socks4://proxy.test";
      "socks4a://proxy.test";
      "socks://proxy.test";
      "ftp://proxy.test";
      "a b://user:" ^ secret ^ "@proxy.test";
    ];
  (* The pool keys proxies by their kind too: the same host and port as
     another kind, or with other credentials, is another proxy. *)
  let keys =
    List.map
      (fun u -> (Result.get_ok (P.of_url u)).key)
      [
        "http://p.test:1";
        "https://p.test:1";
        "socks5://p.test:1";
        "socks5h://p.test:1";
        "socks5://u:v@p.test:1";
        "socks5://u:w@p.test:1";
        "socks5://u%3Av@p.test:1";
        "http://u:v@p.test:1";
        "https://u:v@p.test:1";
      ]
  in
  print "  the keys of 9 proxies at p.test:1: %d distinct"
    (List.length (List.sort_uniq compare keys))

(* {1 The answer to CONNECT} *)

let show_feed = function
  | `More -> "more"
  | `Established "" -> "established"
  | `Established s -> Printf.sprintf "established, then %S" s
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
      "HTTP/1.1 103 Early Hints\r\n\
       Link: </>\r\n\
       \r\n\
       HTTP/1.1 100\r\n\
       \r\n\
       HTTP/1.1 407 No\r\n\
       \r\n";
      "HTTP/1.1 100 Continue\r\n\r\n";
      "HTTP/1.1 101 Switching Protocols\r\n\r\n";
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
  print "  lines without end: %s" (flood 1);
  let r = P.reader () in
  let rec interim n =
    match P.feed r "HTTP/1.1 100 Continue\r\n\r\n" with
    | `More when n < 100_000 -> interim (n + 1)
    | res -> show_feed res
  in
  print "  interim answers without end: %s" (interim 1)

(* {1 SOCKS5's exchange} *)

let show_socks = function
  | `More -> "more"
  | `Send b -> Printf.sprintf "send %S" b
  | `Established "" -> "established"
  | `Established s -> Printf.sprintf "established, then %S" s
  | `Failed m -> "failed: " ^ m

(* The exchange for [host], with the proxy's [answers], each given at once
   then in two pieces: what the client sends, and how it ends. The cuts
   give the same outcome, but where an answer's bytes go on into the next
   one's: in two pieces, the first answer may then be whole when the next
   comes. *)
let socks ?(url = "socks5h://proxy.test") ?address ~host answers =
  let p = Result.get_ok (P.of_url url) in
  let run pieces =
    match P.socks_start p ?address ~host ~port:443 () with
    | Error m -> ([], "error: " ^ m)
    | Ok (s, greeting) ->
        let rec go sent = function
          | [] -> (List.rev sent, "more")
          | piece :: rest -> (
              match P.socks_feed s piece with
              | `Send b -> go (b :: sent) rest
              | `More -> go sent rest
              | `Established s ->
                  let s = String.concat "" (s :: rest) in
                  (List.rev sent, show_socks (`Established s))
              | o -> (List.rev sent, show_socks o))
        in
        go [ greeting ] pieces
  in
  let sent, outcome = run answers in
  List.iteri
    (fun i a ->
      for k = 1 to String.length a - 1 do
        let cut =
          List.concat
            (List.mapi
               (fun j a ->
                 if i = j then
                   [ String.sub a 0 k; String.sub a k (String.length a - k) ]
                 else [ a ])
               answers)
        in
        let sent', outcome' = run cut in
        check
          (Printf.sprintf "answer %d cut at %d: %s" i k outcome')
          ((sent' = sent && outcome' = outcome)
          || contains outcome "bytes after the proxy's answer")
      done)
    answers;
  print "  %s, %s%s -> %s"
    (if contains url secret then "(with the password)" else url)
    (if String.length host > 40 then
       Printf.sprintf "a name of %d bytes" (String.length host)
     else host)
    (match address with Some a -> " at " ^ Ipaddr.to_string a | None -> "")
    (String.concat ", "
       (List.map (Printf.sprintf "%S") sent
       @ [
           (if answers = [] && outcome = "more" then "no answer"
            else "then " ^ outcome);
         ]))

let reply ?(code = 0) ?(atyp = "\001\127\000\000\001") () =
  Printf.sprintf "\005%c\000%s\001\187" (Char.chr code) atyp

let () =
  print "== SOCKS5's exchange";
  let with_password = "socks5h://user:" ^ secret ^ "@proxy.test" in
  (* The host as a name, an IPv4 address and an IPv6 one; given as an
     address (socks5://, resolved by the client). *)
  socks ~host:"example.test" [ "\005\000"; reply () ];
  socks ~host:"192.0.2.1" [ "\005\000"; reply () ];
  socks ~host:"2001:db8::1" [ "\005\000"; reply () ];
  socks ~url:"socks5://proxy.test" ~host:"example.test"
    ~address:(Ipaddr.of_string_exn "192.0.2.9")
    [ "\005\000"; reply () ];
  socks ~url:"socks5://proxy.test" ~host:"example.test"
    ~address:(Ipaddr.of_string_exn "2001:db8::9")
    [ "\005\000"; reply () ];
  socks ~host:(String.make 255 'a') [];
  socks ~host:(String.make 256 'a') [];
  (* The reply's address, of each type. *)
  socks ~host:"example.test"
    [ "\005\000"; reply ~atyp:"\003\012proxy.test.x" () ];
  socks ~host:"example.test"
    [ "\005\000"; reply ~atyp:("\004" ^ String.make 16 '\000') () ];
  socks ~host:"example.test" [ "\005\000"; reply ~atyp:"\003\000" () ];
  (* Authentication. *)
  socks ~url:with_password ~host:"example.test"
    [ "\005\002"; "\001\000"; reply () ];
  socks ~url:with_password ~host:"example.test"
    [ "\005\002"; "\005\000"; reply () ];
  socks ~url:with_password ~host:"example.test" [ "\005\000"; reply () ];
  socks ~url:with_password ~host:"example.test" [ "\005\002"; "\001\001" ];
  socks ~url:with_password ~host:"example.test" [ "\005\255" ];
  socks ~host:"example.test" [ "\005\255" ];
  socks ~host:"example.test" [ "\005\002" ];
  socks ~host:"example.test" [ "\005\001" ];
  socks ~url:with_password ~host:"example.test" [ "\005\003" ];
  (* Every reply code. *)
  List.iter
    (fun code -> socks ~host:"example.test" [ "\005\000"; reply ~code () ])
    [ 1; 2; 3; 4; 5; 6; 7; 8; 9; 255 ];
  (* Malformed answers. *)
  socks ~host:"example.test" [ "\004\000" ];
  socks ~host:"example.test" [ "HTTP/1.1 400 Bad Request\r\n\r\n" ];
  socks ~host:"example.test" [ "\005\000"; "\004\000\000\001" ];
  socks ~host:"example.test" [ "\005\000"; reply ~atyp:"\002abcd" () ];
  socks ~host:"example.test" [ "\005\000"; reply () ^ "HTTP/1.1" ];
  socks ~host:"example.test" [ "\005\000\005" ];
  socks ~url:with_password ~host:"example.test" [ "\005\002"; "\001\000\005" ];
  (* Cut short. *)
  socks ~host:"example.test" [ "\005" ];
  socks ~host:"example.test" [ "\005\000"; "\005\000\000\001\127" ]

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
let proxy_servers : Server.t list ref = ref []

let proxy_host make =
  let n = ref 0 in
  received := [];
  proxy_servers := [];
  Vrun.hosts :=
    fun (host, port) ->
      if host = "proxy.test" && port = 3128 then (
        incr n;
        let conn = !n in
        let b = Buffer.create 100 in
        received := (conn, b) :: !received;
        Vrun.Serve
          (fun () ->
            let s = make conn b in
            proxy_servers := s :: !proxy_servers;
            s))
      else Vrun.Serve (fun () -> origin ())

(* An http proxy: each request gets a response that says what it was. *)
let forward_proxy ?tls () =
  proxy_host (fun conn b ->
      let pending = Buffer.create 100 in
      let rec server =
        lazy
          (Server.raw ?tls (fun s ->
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
  | Open_with of string * (unit -> Server.t)
      (** the same, with these bytes from the server right after the 200 *)
  | Answer of string  (** these bytes, then it closes *)
  | Then of string  (** these bytes, and nothing more *)
  | Close
  | Silent

let connect_proxy ?tls answer =
  proxy_host (fun _ b ->
      let head = Buffer.create 100 and answered = ref false in
      let rec server =
        lazy
          (Server.raw ?tls (fun s ->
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
                   | Open_with (s, origin) ->
                       Server.send t
                         ("HTTP/1.1 200 Connection established\r\n\r\n" ^ s);
                       Server.open_tunnel t (origin ())
                   | Answer s ->
                       Server.send t s;
                       Server.close t
                   | Then s -> Server.send t s
                   | Close -> Server.close t
                   | Silent -> ()))))
      in
      Lazy.force server)

(* ocaml-tls's words for a failure, which may change: cut. *)
let brief m =
  match Str.search_forward (Str.regexp "TLS\\( to the proxy\\)?: ") m 0 with
  | _ -> String.sub m 0 (Str.match_end ()) ^ "..."
  | exception Not_found -> m

let fetch ?(headers = []) ?(label = "") client url =
  let* r =
    Client.send client { meth = `GET; url; headers; body = Client.Empty }
  in
  match r with
  | Error e ->
      let m = brief (C.error_to_string e) in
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
    ?(cleartext = C.Cleartext_anywhere) ?(cleartext_proxy_password = false)
    ?(protocols = C.default_config.protocols) f =
  print "== %s" name;
  Vrun.reset ();
  let config =
    {
      C.default_config with
      proxy = Proxy { url = proxy; no_proxy };
      cleartext;
      cleartext_proxy_password;
      protocols;
    }
  in
  let client = Client.create ~tls ~config () in
  (match Vrun.run (fun () -> f client) with
  | () -> ()
  | exception e -> check ("the run failed: " ^ Printexc.to_string e) false);
  Vrun.settle ~d:100. ();
  show_received ();
  List.iter
    (fun (s : Server.t) ->
      match s.tls with
      | Tls st -> (
          match Tls.Engine.epoch st with
          | Ok e ->
              print "  the proxy's TLS: ALPN %s"
                (Option.value e.alpn_protocol ~default:"none")
          | Error () -> print "  the proxy's TLS: no session")
      | _ -> ())
    (List.rev !proxy_servers);
  List.iter
    (fun (host, port, alpn) ->
      print "  the runner's TLS to %s (%s)" (P.authority ~host ~port)
        (String.concat ", " alpn))
    (List.rev !Vrun.tls_started);
  Client.close client;
  Vrun.settle ~d:100. ();
  List.iter
    (fun (s : Server.t) ->
      if s.tls <> No_tls then
        print "  the proxy got the client's close_notify: %b" s.close_notify)
    (List.rev !proxy_servers);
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
    ~proxy:("socks4://user:" ^ secret ^ "@proxy.test")
    (fun client ->
      forward_proxy ();
      fetch client "http://example.test/")

let () =
  test "http, a proxy that refuses connections" (fun client ->
      (Vrun.hosts := fun _ -> Vrun.Refuse);
      fetch client "http://example.test/")

let () =
  test "http, HTTP/2 in clear only: a tunnel, not the absolute form"
    ~protocols:[ `Http2_cleartext ] (fun client ->
      connect_proxy (Open (origin ~h2:true));
      let* () = fetch client "http://example.test/a" in
      fetch client "http://example.test/b")

(* An HTTP/2 server may send its settings first: here, in the same bytes
   as the proxy's answer. The origin did not send them itself, and closes the
   connection on their acknowledgement, after the first request. *)
let settings = "\000\000\000\004\000\000\000\000\000"

let () =
  test "HTTP/2 in cleartext through a tunnel, the server speaks first"
    ~protocols:[ `Http2_cleartext ] (fun client ->
      connect_proxy (Open_with (settings, origin ~h2:true));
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
            meth = `Other "CONNECT";
            url = "http://example.test:443/";
            headers = [];
            body = Empty;
          }
      in
      (match r with
      | Error e -> print "  %s" (C.error_to_string e)
      | Ok _ -> print "  sent");
      Vrun.return ())

(* A WebSocket's request to ws://example.test/chat, and what follows the
   switch. *)
let upgrade_ws client =
  let* r =
    Client.upgrade client ~protocol:"websocket"
      {
        meth = `GET;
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
      Vrun.return ()

(* A server that switches to WebSocket, then sends "hi". *)
let ws_server () =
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
  Lazy.force s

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
      upgrade_ws client)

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

let () =
  test "no cleartext: https, a proxy without a password"
    ~cleartext:C.No_cleartext ~tls:ocaml_tls (fun client ->
      connect_proxy (Open (origin ~tls:(server_tls [ "http/1.1" ])));
      fetch client "https://example.test/")

let () =
  test "no cleartext: https, the password of an http:// proxy"
    ~cleartext:C.No_cleartext ~proxy:proxy_url_with_password ~tls:ocaml_tls
    (fun client ->
      connect_proxy (Open (origin ~tls:(server_tls [ "http/1.1" ])));
      fetch client "https://example.test/")

(* {1 https:// proxies} *)

let https_proxy_url = "https://proxy.test:3128"

let https_proxy_url_with_password =
  "https://user:" ^ secret ^ "@proxy.test:3128"

(* The proxy's TLS: its certificate is for proxy.test, or another name. *)
let proxy_tls ?(cert = (Certs.proxy_cert, Certs.proxy_key))
    ?(alpn = [ "h2"; "http/1.1" ]) () =
  Result.get_ok
    (Tls.Config.server
       ~certificates:(`Single ([ fst cert ], snd cert))
       ~alpn_protocols:alpn ())

let () =
  test "https:// proxy, http: absolute form over TLS, with credentials"
    ~proxy:https_proxy_url_with_password ~tls:ocaml_tls (fun client ->
      forward_proxy ~tls:(proxy_tls ()) ();
      let* () = fetch client "http://example.test/a" in
      fetch client "http://other.test/b"
        ~headers:[ ("Authorization", "Bearer origin") ])

let () =
  test "https:// proxy, http: a body until the end, closed properly, then cut"
    ~proxy:https_proxy_url ~tls:ocaml_tls (fun client ->
      let serve close =
        proxy_host (fun _ _ ->
            let rec server =
              lazy
                (Server.raw ~tls:(proxy_tls ()) (fun _ ->
                     let s = Lazy.force server in
                     Server.send s
                       "HTTP/1.1 200 OK\r\nConnection: close\r\n\r\nsome";
                     close s))
            in
            Lazy.force server)
      in
      serve Server.close_tls;
      let* () = fetch client "http://example.test/" in
      serve Server.close;
      fetch client "http://example.test/")

let () =
  test "https:// proxy, https: TLS inside TLS, HTTP/1.1, with credentials"
    ~proxy:https_proxy_url_with_password ~tls:ocaml_tls (fun client ->
      connect_proxy ~tls:(proxy_tls ())
        (Open (origin ~tls:(server_tls [ "http/1.1" ])));
      let* () =
        fetch client "https://example.test/a"
          ~headers:[ ("Authorization", "Bearer origin") ]
      in
      fetch client "https://example.test/b")

let () =
  test "https:// proxy, https: TLS inside TLS, HTTP/2" ~proxy:https_proxy_url
    ~tls:ocaml_tls (fun client ->
      connect_proxy ~tls:(proxy_tls ())
        (Open (origin ~tls:(server_tls [ "h2"; "http/1.1" ]) ~h2:true));
      let done_ = ref 0 in
      List.iter
        (fun path ->
          Vrun.spawn () (fun () ->
              let* () = fetch client ("https://example.test" ^ path) in
              incr done_;
              Vrun.return ()))
        [ "/a"; "/b"; "/c" ];
      Vrun.wait (fun k ->
          let rec wait () = if !done_ = 3 then k () else Vrun.after 0.1 wait in
          wait ();
          ignore))

let () =
  test "https:// proxy: a certificate for another name" ~proxy:https_proxy_url
    ~tls:ocaml_tls (fun client ->
      connect_proxy
        ~tls:(proxy_tls ~cert:(Certs.cert, Certs.key) ())
        (Open (origin ~tls:(server_tls [ "http/1.1" ])));
      let* () = fetch client "https://example.test/" in
      fetch client "http://example.test/")

(* A proxy's name that ocaml-tls cannot check a certificate against:
   refused before any connection. *)
let () =
  test "https:// proxy: a name that cannot be checked"
    ~proxy:"https://my_proxy.test:3128" ~tls:ocaml_tls (fun client ->
      connect_proxy ~tls:(proxy_tls ())
        (Open (origin ~tls:(server_tls [ "http/1.1" ])));
      fetch client "https://example.test/")

(* A proxy that answers the client's TLS hello with [answer]. *)
let hello_proxy answer =
  proxy_host (fun _ b ->
      let rec s =
        lazy
          (Server.raw (fun data ->
               let first = Buffer.length b = 0 in
               Buffer.add_string b
                 (if String.length data < 2 then data
                  else
                    match String.sub data 0 2 with
                    | "\022\003" -> "a TLS hello"
                    | "\021\003" -> ", then an alert"
                    | _ -> data);
               if first then (
                 let t = Lazy.force s in
                 Server.send t answer;
                 Server.close t)))
      in
      Lazy.force s)

let () =
  test "https:// proxy: a proxy that speaks no TLS" ~proxy:https_proxy_url
    ~tls:ocaml_tls (fun client ->
      hello_proxy "HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\n\r\n";
      fetch client "http://example.test/")

let () =
  test "https:// proxy: it closes during the TLS handshake"
    ~proxy:https_proxy_url ~tls:ocaml_tls (fun client ->
      hello_proxy "";
      fetch client "https://example.test/")

let () =
  test "https:// proxy: it wants credentials (407), over TLS"
    ~proxy:https_proxy_url ~tls:ocaml_tls (fun client ->
      connect_proxy ~tls:(proxy_tls ())
        (Answer
           "HTTP/1.1 407 Proxy Authentication Required\r\n\
            Content-Length: 0\r\n\
            \r\n");
      fetch client "https://example.test/")

let () =
  test "https:// proxy: it closes before answering CONNECT"
    ~proxy:https_proxy_url ~tls:ocaml_tls (fun client ->
      connect_proxy ~tls:(proxy_tls ()) Close;
      fetch client "https://example.test/")

let () =
  test "https:// proxy: bytes after its 200, over TLS" ~proxy:https_proxy_url
    ~tls:ocaml_tls (fun client ->
      connect_proxy ~tls:(proxy_tls ())
        (Then "HTTP/1.1 200 OK\r\n\r\nHTTP/1.1 200 OK\r\n\r\n");
      fetch client "https://example.test/")

let () =
  test "https:// proxy: the tunnel opens, and the host's TLS fails"
    ~proxy:https_proxy_url ~tls:ocaml_tls (fun client ->
      connect_proxy ~tls:(proxy_tls ())
        (Open
           (fun () ->
             Server.raw ignore |> fun s ->
             Server.close s;
             s));
      fetch client "https://example.test/")

(* The origin, for bodies larger than TLS records: [/big] is 300 000
   bytes; a POST gets back the length of its body. [/hang] gets no
   answer. *)
let big_origin () =
  Server.create ~tls:(server_tls [ "http/1.1" ]) (fun reqd ->
      let r = H.Reqd.request reqd in
      match (r.meth, r.target) with
      | `GET, "/big" -> respond reqd `OK (String.make 300_000 'x')
      | `GET, "/hang" -> ()
      | _ ->
          let body = H.Reqd.request_body reqd in
          let n = ref 0 in
          let rec read () =
            H.Body.Reader.schedule_read body
              ~on_eof:(fun () -> respond reqd `OK (string_of_int !n))
              ~on_read:(fun _ ~off:_ ~len ->
                n := !n + len;
                read ())
          in
          read ())

let () =
  test "https:// proxy: bodies larger than a TLS record, both ways"
    ~proxy:https_proxy_url ~tls:ocaml_tls (fun client ->
      connect_proxy ~tls:(proxy_tls ()) (Open big_origin);
      let* r =
        Client.send client
          {
            meth = `GET;
            url = "https://example.test/big";
            headers = [];
            body = Client.Empty;
          }
      in
      let* () =
        match r with
        | Ok resp -> (
            let* body = Client.Body.to_string resp.body in
            match body with
            | Ok b ->
                print "  %d, %d bytes, all x: %b" resp.status (String.length b)
                  (String.for_all (fun c -> c = 'x') b);
                Vrun.return ()
            | Error e ->
                print "  body: %s" (C.error_to_string e);
                Vrun.return ())
        | Error e ->
            print "  %s" (C.error_to_string e);
            Vrun.return ()
      in
      let* r =
        Client.send client
          {
            meth = `POST;
            url = "https://example.test/up";
            headers = [];
            body = Client.String (String.make 250_000 'y');
          }
      in
      match r with
      | Ok resp ->
          let* body = Client.Body.to_string resp.body in
          print "  %d, the server got %s bytes" resp.status
            (match body with Ok b -> b | Error e -> C.error_to_string e);
          Vrun.return ()
      | Error e ->
          print "  %s" (C.error_to_string e);
          Vrun.return ())

let () =
  test "https:// proxy: its TLS fails once the tunnel is open"
    ~proxy:https_proxy_url ~tls:ocaml_tls (fun client ->
      connect_proxy ~tls:(proxy_tls ()) (Open big_origin);
      (* A record that the proxy's TLS did not make, from the proxy, while
         the request waits. *)
      Vrun.after 1. (fun () ->
          match !proxy_servers with
          | s :: _ -> Buffer.add_string s.out "\023\003\003\000\005hello"
          | [] -> ());
      fetch client "https://example.test/hang")

let () =
  test "https:// proxy, the runner's TLS: http"
    ~proxy:https_proxy_url_with_password ~tls:Runner_tls (fun client ->
      forward_proxy ();
      fetch client "http://example.test/a")

let () =
  test "https:// proxy, the runner's TLS: ws, in a tunnel"
    ~proxy:https_proxy_url_with_password ~tls:Runner_tls (fun client ->
      connect_proxy (Open ws_server);
      upgrade_ws client)

let () =
  test "https:// proxy, ocaml-tls: ws, in a tunnel over TLS"
    ~proxy:https_proxy_url ~tls:ocaml_tls (fun client ->
      connect_proxy ~tls:(proxy_tls ()) (Open ws_server);
      upgrade_ws client)

let () =
  test "https:// proxy, the runner's TLS: https is refused"
    ~proxy:https_proxy_url_with_password ~tls:Runner_tls (fun client ->
      connect_proxy (Open (origin ~h2:false));
      fetch client "https://example.test/")

let () =
  test "https:// proxy, and a client without TLS" ~proxy:https_proxy_url
    (fun client ->
      forward_proxy ();
      fetch client "http://example.test/")

let () =
  test "cleartext, local only: an https:// proxy that is not local"
    ~cleartext:C.Cleartext_local ~proxy:https_proxy_url ~tls:ocaml_tls
    (fun client ->
      (Vrun.remote :=
         function
         | "proxy.test" -> [ Ipaddr.of_string_exn "192.0.2.7" ]
         | "example.test" -> [ Ipaddr.of_string_exn "192.0.2.8" ]
         | _ -> []);
      forward_proxy ~tls:(proxy_tls ()) ();
      let* () = fetch client "http://localhost/" in
      fetch client "http://example.test/")

(* {1 SOCKS5 proxies} *)

let socks_url = "socks5h://proxy.test:3128"
let socks_url_with_password = "socks5h://user:" ^ secret ^ "@proxy.test:3128"

(* What a SOCKS5 proxy does: open the tunnel, after checking the user and
   password if it has some; or answer each of the client's messages with
   these bytes, then close. *)
type socks_answer =
  | Socks_open of { auth : (string * string) option; origin : unit -> Server.t }
  | Script of string list
  | Script_then_close of string list

let socks_proxy ?(early = "") answer =
  proxy_host (fun _ b ->
      let n = ref 0 in
      let rec server =
        lazy
          (Server.raw (fun data ->
               Buffer.add_string b data;
               let t = Lazy.force server in
               incr n;
               match answer with
               | Script l | Script_then_close l -> (
                   (match List.nth_opt l (!n - 1) with
                   | Some a -> Server.send t a
                   | None -> ());
                   match answer with
                   | Script_then_close l when !n >= List.length l ->
                       Server.close t
                   | _ -> ())
               | Socks_open { auth; origin } -> (
                   let byte i = Char.code data.[i] in
                   match (!n, auth) with
                   | 1, None -> Server.send t "\005\000"
                   | 1, Some _ ->
                       if String.contains (String.sub data 2 (byte 1)) '\002'
                       then Server.send t "\005\002"
                       else (
                         Server.send t "\005\255";
                         Server.close t)
                   | 2, Some (user, password) ->
                       let ulen = byte 1 in
                       let u = String.sub data 2 ulen in
                       let p = String.sub data (3 + ulen) (byte (2 + ulen)) in
                       if u = user && p = password then Server.send t "\001\000"
                       else (
                         Server.send t "\001\001";
                         Server.close t)
                   | _ ->
                       Server.send t
                         ("\005\000\000\001\127\000\000\001\004\000" ^ early);
                       Server.open_tunnel t (origin ()))))
      in
      Lazy.force server)

let () =
  test "socks5h, http: origin form, the host's name to the proxy"
    ~proxy:socks_url (fun client ->
      socks_proxy (Socks_open { auth = None; origin });
      let* () =
        fetch client "http://example.test/a"
          ~headers:[ ("Authorization", "Bearer origin") ]
      in
      let* () = fetch client "http://example.test/b" in
      fetch client "http://other.test:8080/c")

let () =
  test "socks5h, HTTP/2 in cleartext, the server speaks first" ~proxy:socks_url
    ~protocols:[ `Http2_cleartext ] (fun client ->
      socks_proxy ~early:settings
        (Socks_open { auth = None; origin = origin ~h2:true });
      fetch client "http://example.test/")

let () =
  test "socks5h, https, ocaml-tls, HTTP/2, with a user and password"
    ~proxy:socks_url_with_password ~tls:ocaml_tls (fun client ->
      socks_proxy
        (Socks_open
           {
             auth = Some ("user", secret);
             origin = origin ~tls:(server_tls [ "h2"; "http/1.1" ]) ~h2:true;
           });
      let* () = fetch client "https://example.test/a" in
      fetch client "https://example.test/b"
        ~headers:[ ("Proxy-Authorization", "Basic theirs") ])

let () =
  test "socks5h, https, the runner's TLS" ~proxy:socks_url ~tls:Runner_tls
    (fun client ->
      socks_proxy (Socks_open { auth = None; origin = origin ~h2:true });
      fetch client "https://[2001:db8::1]:8443/")

let () =
  test "socks5, the client resolves the name: IPv4"
    ~proxy:"socks5://proxy.test:3128" (fun client ->
      (Vrun.addresses :=
         function
         | "example.test" ->
             Some
               [
                 Ipaddr.of_string_exn "192.0.2.1";
                 Ipaddr.of_string_exn "192.0.2.2";
               ]
         | _ -> None);
      socks_proxy (Socks_open { auth = None; origin });
      let* () = fetch client "http://example.test/" in
      let* () = fetch client "http://10.0.0.1/" in
      print "  names resolved: %d" !Vrun.resolved;
      Vrun.return ())

let () =
  test "socks5, the client resolves the name: IPv6 first"
    ~proxy:"socks5://proxy.test:3128" ~tls:ocaml_tls (fun client ->
      (Vrun.addresses :=
         function
         | "example.test" ->
             Some
               [
                 Ipaddr.of_string_exn "2001:db8::1";
                 Ipaddr.of_string_exn "192.0.2.1";
               ]
         | _ -> None);
      socks_proxy
        (Socks_open
           { auth = None; origin = origin ~tls:(server_tls [ "http/1.1" ]) });
      fetch client "https://example.test/")

let () =
  test "socks5, a name without an address" ~proxy:"socks5://proxy.test:3128"
    (fun client ->
      (Vrun.addresses := fun _ -> Some []);
      socks_proxy (Socks_open { auth = None; origin });
      fetch client "http://nowhere.test/")

let () =
  test "socks5h: a user and password refused" ~proxy:socks_url_with_password
    (fun client ->
      socks_proxy (Socks_open { auth = Some ("user", "other"); origin });
      fetch client "http://example.test/")

let () =
  test "socks5h: the proxy wants a user and password, the URL has none"
    ~proxy:socks_url (fun client ->
      socks_proxy (Socks_open { auth = Some ("user", secret); origin });
      fetch client "http://example.test/")

let () =
  test "socks5h: each reply code" ~proxy:socks_url (fun client ->
      let rec go code =
        if code > 9 then Vrun.return ()
        else (
          socks_proxy
            (Script_then_close
               [
                 "\005\000";
                 Printf.sprintf "\005%c\000\001\000\000\000\000\000\000"
                   (Char.chr code);
               ]);
          let* () = fetch client (Printf.sprintf "http://host%d.test/" code) in
          go (code + 1))
      in
      go 1)

let () =
  test "socks5h: the proxy closes after the greeting" ~proxy:socks_url
    (fun client ->
      socks_proxy (Script_then_close [ "" ]);
      fetch client "http://example.test/")

let () =
  test "socks5h: the proxy closes after its choice of method" ~proxy:socks_url
    (fun client ->
      socks_proxy (Script_then_close [ "\005\000"; "" ]);
      fetch client "http://example.test/")

let () =
  test "socks5h: the proxy closes in the middle of its reply" ~proxy:socks_url
    (fun client ->
      socks_proxy (Script_then_close [ "\005\000"; "\005\000\000\001\127" ]);
      fetch client "http://example.test/")

let () =
  test "socks5h: the proxy does not answer, the connect timeout"
    ~proxy:socks_url (fun client ->
      socks_proxy (Script []);
      fetch client "http://example.test/")

let () =
  test "socks5h: malformed answers" ~proxy:socks_url (fun client ->
      let rec go = function
        | [] -> Vrun.return ()
        | (i, script) :: rest ->
            socks_proxy (Script script);
            let* () = fetch client (Printf.sprintf "http://host%d.test/" i) in
            go rest
      in
      go
        [
          (1, [ "\004\000" ]);
          (2, [ "HTTP/1.1 400 Bad Request\r\n\r\n" ]);
          (3, [ "\005\000"; "\004\000\000\001\000\000\000\000\000\000" ]);
          (4, [ "\005\000"; "\005\000\000\007\000\000\000\000\000\000" ]);
          (5, [ "\005\000\005" ]);
          (6, [ "\005\000"; "\005\000\000\001\000\000\000\000\000\000HTTP/1.1" ]);
          (7, [ "\005\001" ]);
        ])

let () =
  test "socks5h: a host's name longer than 255 bytes" ~proxy:socks_url
    (fun client ->
      socks_proxy (Socks_open { auth = None; origin });
      fetch client
        ("http://"
        ^ String.concat "." (List.init 5 (fun _ -> String.make 60 'a'))
        ^ "/"))

let () =
  test "socks5h: a host in the no-proxy list goes directly" ~proxy:socks_url
    ~no_proxy:"direct.test" (fun client ->
      socks_proxy (Socks_open { auth = None; origin });
      let* () = fetch client "http://direct.test/" in
      fetch client "http://example.test/")

let () =
  test "socks5h: ws through the tunnel" ~proxy:socks_url (fun client ->
      socks_proxy
        (Socks_open
           {
             auth = None;
             origin =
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
                 Lazy.force s);
           });
      upgrade_ws client)

let () =
  test "cleartext, local only: socks5h, by the host's name"
    ~cleartext:C.Cleartext_local ~proxy:socks_url (fun client ->
      socks_proxy (Socks_open { auth = None; origin });
      let* () = fetch client "http://example.test/" in
      fetch client "http://localhost/")

let () =
  test "cleartext, local only: socks5, by the host's address"
    ~cleartext:C.Cleartext_local ~proxy:"socks5://proxy.test:3128"
    (fun client ->
      (Vrun.addresses :=
         function
         | "example.test" -> Some [ Ipaddr.of_string_exn "192.0.2.1" ]
         | "metadata.test" -> Some [ Ipaddr.of_string_exn "169.254.169.254" ]
         | _ -> None);
      socks_proxy (Socks_open { auth = None; origin });
      let* () = fetch client "http://example.test/" in
      let* () = fetch client "http://metadata.test/" in
      let* () = fetch client "http://10.0.0.1/" in
      let* () = fetch client "http://127.0.0.1/" in
      fetch client "http://[::1]/")

let () =
  test "cleartext, local only: a SOCKS5 proxy that is not local"
    ~cleartext:C.Cleartext_local ~proxy:socks_url ~tls:ocaml_tls (fun client ->
      (Vrun.remote :=
         function
         | "proxy.test" -> [ Ipaddr.of_string_exn "192.0.2.7" ]
         | _ -> []);
      socks_proxy
        (Socks_open
           { auth = None; origin = origin ~tls:(server_tls [ "http/1.1" ]) });
      let* () = fetch client "http://localhost/" in
      fetch client "https://example.test/")

let () =
  test "no cleartext: https, the password of a SOCKS5 proxy"
    ~cleartext:C.No_cleartext ~proxy:socks_url_with_password ~tls:ocaml_tls
    (fun client ->
      socks_proxy
        (Socks_open
           { auth = None; origin = origin ~tls:(server_tls [ "http/1.1" ]) });
      fetch client "https://example.test/")

let () =
  test "no cleartext: https, the password of an https:// proxy"
    ~cleartext:C.No_cleartext ~proxy:https_proxy_url_with_password
    ~tls:ocaml_tls (fun client ->
      connect_proxy ~tls:(proxy_tls ())
        (Open (origin ~tls:(server_tls [ "http/1.1" ])));
      fetch client "https://example.test/")

(* The password of a proxy, for https requests, with the default
   [cleartext]. *)
let () =
  let remote_proxy () =
    Vrun.remote :=
      function "proxy.test" -> [ Ipaddr.of_string_exn "192.0.2.7" ] | _ -> []
  in
  let connect () =
    connect_proxy (Open (origin ~tls:(server_tls [ "http/1.1" ])))
  in
  let socks auth =
    socks_proxy
      (Socks_open { auth; origin = origin ~tls:(server_tls [ "http/1.1" ]) })
  in
  let test = test ~cleartext:C.Cleartext_local ~tls:ocaml_tls in
  test "proxy password: a local http:// proxy" ~proxy:proxy_url_with_password
    (fun client ->
      connect ();
      fetch client "https://example.test/");
  test "proxy password: an http:// proxy that is not local"
    ~proxy:proxy_url_with_password (fun client ->
      remote_proxy ();
      connect ();
      fetch client "https://example.test/");
  test "proxy password: allowed; http URLs still are not"
    ~cleartext_proxy_password:true ~proxy:proxy_url_with_password (fun client ->
      remote_proxy ();
      connect ();
      let* () = fetch client "https://example.test/" in
      let* () = fetch client "http://example.test/" in
      fetch client "http://localhost/");
  test "proxy password: a SOCKS5 proxy that is not local"
    ~proxy:socks_url_with_password (fun client ->
      remote_proxy ();
      socks (Some ("user", secret));
      fetch client "https://example.test/");
  test "proxy password: allowed, SOCKS5" ~cleartext_proxy_password:true
    ~proxy:socks_url_with_password (fun client ->
      remote_proxy ();
      socks (Some ("user", secret));
      fetch client "https://example.test/")

let () =
  test "proxy password: allowed, with no cleartext" ~cleartext:C.No_cleartext
    ~cleartext_proxy_password:true ~proxy:proxy_url_with_password ~tls:ocaml_tls
    (fun client ->
      connect_proxy (Open (origin ~tls:(server_tls [ "http/1.1" ])));
      let* () = fetch client "https://example.test/" in
      fetch client "http://localhost/")

let () =
  print "== stricter URL, no_proxy, CONNECT and SOCKS5 checks";
  List.iter
    (fun u -> check ("reject " ^ u) (Result.is_error (P.of_url u)))
    [
      "http://[::1]8080";
      "http://a:b:8080";
      "http://[foo[bar]:8080";
      "http://foo]bar:8080";
    ];
  check "no_proxy dot on dot" (not (P.no_proxy "." ~host:"."));
  check "no_proxy dot on trailing dots"
    (not (P.no_proxy "." ~host:"example.com.."));
  check "authority does not double-bracket"
    (P.authority ~host:"[::1]" ~port:443 = "[::1]:443");
  let feed_malformed s =
    let r = P.reader () in
    match P.feed r s with `Malformed _ -> true | _ -> false
  in
  check "CONNECT rejects HTTP/1.X" (feed_malformed "HTTP/1.X 200 OK\r\n\r\n");
  check "CONNECT rejects bare CR in status"
    (feed_malformed "HTTP/1.1 200\rgarbage\n\n");
  let p = Result.get_ok (P.of_url "socks5://proxy.test:1080") in
  check "SOCKS5 rejects negative port"
    (Result.is_error (P.socks_start p ~host:"example.test" ~port:(-1) ()));
  check "SOCKS5 rejects port > 65535"
    (Result.is_error (P.socks_start p ~host:"example.test" ~port:65536 ()))

let () = print "== %d failed checks" !failed
