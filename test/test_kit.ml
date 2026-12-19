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
