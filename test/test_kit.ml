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
  print "`Other \"GET\" is idempotent: %b" (Method.is_idempotent (`Other "GET"))

let () =
  print "== headers";
  let h =
    [ ("Accept", "a"); ("X-One", "1"); ("accept", "b"); ("X-Two", "2") ]
  in
  print "get accept: %s" (Option.value (Headers.get h "ACCEPT") ~default:"-");
  print "get_all accept: %s" (String.concat ", " (Headers.get_all h "accept"));
  print "mem x-two: %b, mem x-three: %b" (Headers.mem h "x-two")
    (Headers.mem h "x-three");
  print "set accept: %s" (show (Headers.set h "accept" "c"));
  print "set x-three: %s" (show (Headers.set h "X-Three" "3"));
  print "add accept: %s" (show (Headers.add h "Accept" "d"));
  print "remove ACCEPT: %s" (show (Headers.remove h "ACCEPT"));
  List.iter
    (fun n -> print "is_name %S: %b" n (Headers.is_name n))
    [ "x-api-key"; ""; "a b"; "a:b"; "é" ];
  List.iter
    (fun v -> print "is_value %S: %b" v (Headers.is_value v))
    [ "a b\tc"; ""; "a\r\nb"; "a\000"; "caf\195\169"; "\127" ]

let () =
  print "== URLs";
  List.iter
    (fun s ->
      match Url.parse s with
      | Ok u ->
          print "%s: https %b, host %s, port %d, target %s, authority %s" s
            u.https u.host u.port u.target u.authority
      | Error m -> print "%s: %s" s m)
    [
      "https://Example.TEST";
      "http://example.test:8080/a%7Cb?q=a|b#frag";
      "HTTPS://[::1]:8443?x";
      "https://user:secret@example.test/";
      "ftp://example.test/";
      "example.test/path";
      "https://exämple.test/";
      "https://example.test/a b";
      "https://example.test:99999/";
      "https://:443/";
      "http://example.test:/";
      "http://[foo!bar]/";
    ]
