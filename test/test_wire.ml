open Httpc_test_support
(* What goes on the wire, exactly: the guarantees that a signature, such as
   AWS's SigV4, relies on. httpc sends the path, the query and the headers
   as it is given them; it adds or replaces Host (when absent),
   Content-Length or Transfer-Encoding, and Accept-Encoding with
   [decompress]. Over HTTP/1.1, the bytes that the server receives; over
   HTTP/2, the request as the server decodes it. *)

module C = Httpc.Client
module Client = C.Make (Vrun)

let print fmt = Printf.printf (fmt ^^ "\n%!")
let ( let* ) = Vrun.bind

(* What [with_response]'s function returned, whatever it is. *)
let ok p =
  let* v = p in
  Vrun.return (Ok v)

(* A stream of the given pieces. *)
let stream ?length pieces : Client.body =
  let rest = ref pieces in
  Stream
    {
      length;
      next =
        (fun () ->
          match !rest with
          | [] -> Vrun.return None
          | p :: tl ->
              rest := tl;
              Vrun.return (Some p));
      release = ignore;
    }

let cases :
    (string
    * C.meth
    * string
    * (string * string) list
    * (unit -> Client.body)
    * bool)
    list =
  [
    ( "a path and a query as they are: dot segments, %2F, //, + and %20, \
       parameters out of order; the fragment dropped",
      `GET,
      "/a/./b/../%2F//c%7e?z=1&a=%20+x&a=2&b#frag",
      [],
      (fun () -> Empty),
      false );
    ( "an explicit default port stays in Host",
      `GET,
      ":PORT/",
      [],
      (fun () -> Empty),
      false );
    ( "the caller's Host is kept",
      `GET,
      "/",
      [ ("host", "other.test") ],
      (fun () -> Empty),
      false );
    ( "headers in their order and case, duplicates kept, values as given",
      `GET,
      "/",
      [
        ("X-Amz-Date", "20261218T120000Z");
        ("x-dup", "one");
        ("X-Spaces", "a  b   c");
        ("x-dup", "two");
        ( "Authorization",
          "AWS4-HMAC-SHA256 Credential=K/20261218/r/s/aws4_request" );
      ],
      (fun () -> Empty),
      false );
    ( "a string body: Content-Length computed, the caller's replaced",
      `PUT,
      "/k",
      [
        ("Content-Length", "999"); ("x-amz-content-sha256", "UNSIGNED-PAYLOAD");
      ],
      (fun () -> String "hello"),
      false );
    ( "a stream with a length: Content-Length, and the bytes as they are",
      `PUT,
      "/k",
      [ ("Content-Encoding", "aws-chunked") ],
      (fun () -> stream ~length:16L [ "5;sig=a\r\nhello"; "\r\n" ]),
      false );
    ( "a stream without a length: chunked over HTTP/1.1",
      `PUT,
      "/k",
      [],
      (fun () -> stream [ "hello" ]),
      false );
    ("decompress: Accept-Encoding added", `GET, "/", [], (fun () -> Empty), true);
  ]

(* HTTP/1.1: a raw server that keeps the bytes of one request, then
   answers and closes. *)
let complete input =
  match Str.search_forward (Str.regexp_string "\r\n\r\n") input 0 with
  | exception Not_found -> false
  | j -> (
      let head = String.lowercase_ascii (String.sub input 0 j) in
      let body = String.length input - j - 4 in
      match
        Str.search_forward (Str.regexp "content-length: *\\([0-9]+\\)") head 0
      with
      | _ -> body >= int_of_string (Str.matched_group 1 head)
      | exception Not_found ->
          let chunked =
            match
              Str.search_forward
                (Str.regexp_string "transfer-encoding: chunked")
                head 0
            with
            | _ -> true
            | exception Not_found -> false
          in
          (not chunked)
          || String.length input >= 5
             && String.sub input (String.length input - 5) 5 = "0\r\n\r\n")

let show_bytes s =
  String.concat "\\r\\n\n    "
    (List.map String.escaped (Str.split_delim (Str.regexp_string "\r\n") s))

let h1 () =
  print "== HTTP/1.1: the bytes the server receives";
  List.iter
    (fun (label, meth, path, headers, body, decompress) ->
      Vrun.reset ();
      let got = ref "" in
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               let rec s =
                 lazy
                   (Server.raw (fun data ->
                        got := !got ^ data;
                        if complete !got then
                          Server.send (Lazy.force s)
                            "HTTP/1.1 200 OK\r\n\
                             Content-Length: 0\r\n\
                             Connection: close\r\n\
                             \r\n"))
               in
               Lazy.force s));
      let client = Client.create ~tls:C.No_tls () in
      let url =
        if String.starts_with ~prefix:":PORT" path then
          "http://example.test:80" ^ String.sub path 5 (String.length path - 5)
        else "http://example.test" ^ path
      in
      let r =
        Vrun.run (fun () ->
            let* r =
              Client.with_response client ~decompress ~headers ~body:(body ())
                meth url (fun resp -> ok (Vrun.return resp.status))
            in
            Vrun.return
              (match r with
              | Ok s -> string_of_int s
              | Error e -> C.error_to_string e))
      in
      print "-- %s (%s)" label r;
      print "    %s" (show_bytes !got))
    cases

(* HTTP/2: the request as the server decodes it. *)
let h2 () =
  print "== HTTP/2: the request as the server decodes it";
  List.iter
    (fun (label, meth, path, headers, body, decompress) ->
      Vrun.reset ();
      let seen = ref [] in
      (Vrun.hosts :=
         fun _ ->
           Vrun.Serve
             (fun () ->
               Server.create
                 ~h2:(fun reqd ->
                   let req = H2.Reqd.request reqd in
                   (* In the order of the wire, pseudo-headers first. *)
                   seen :=
                     List.map
                       (fun (n, v) -> Printf.sprintf "%s %s" n v)
                       (H2.Headers.to_list req.headers);
                   let rb = H2.Reqd.request_body reqd in
                   let body = ref "" in
                   let rec drain () =
                     H2.Body.Reader.schedule_read rb
                       ~on_eof:(fun () ->
                         if !body <> "" then
                           seen := !seen @ [ Printf.sprintf "body %S" !body ];
                         H2.Reqd.respond_with_string reqd
                           (H2.Response.create `OK) "")
                       ~on_read:(fun b ~off ~len ->
                         body := !body ^ Bigstringaf.substring b ~off ~len;
                         drain ())
                   in
                   drain ())
                 (fun _ -> assert false)));
      let client = Client.create ~tls:C.Runner_tls () in
      let url =
        if String.starts_with ~prefix:":PORT" path then
          "https://example.test:443" ^ String.sub path 5 (String.length path - 5)
        else "https://example.test" ^ path
      in
      let r =
        Vrun.run (fun () ->
            let* r =
              Client.with_response client ~decompress ~headers ~body:(body ())
                meth url (fun resp -> ok (Vrun.return resp.status))
            in
            Vrun.return
              (match r with
              | Ok s -> string_of_int s
              | Error e -> C.error_to_string e))
      in
      print "-- %s (%s)" label r;
      List.iter (print "    %s") !seen)
    cases

let () =
  h1 ();
  h2 ()
