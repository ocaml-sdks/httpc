open Httpc_test_support
(* Httpc.Client's decompression, on the virtual runner (Vrun), over
   HTTP/1.1 (httpun's server, or one that sends its own bytes) and HTTP/2
   (h2's server): when a request asks for gzip, what the response's headers
   and body become, the body cut in pieces anywhere, its errors, and the
   limit on its size. *)

module C = Httpc.Client
module Client = C.Make (Vrun)
module H = Httpun

let print fmt = Printf.printf (fmt ^^ "\n%!")
let ( let* ) = Vrun.bind

(* gzip data made by decompress's encoder: its bytes may change from a
   version to the next, so neither they nor their size are printed. *)
let gzip s =
  let i = De.bigstring_create De.io_buffer_size
  and o = De.bigstring_create De.io_buffer_size in
  let w = De.Lz77.make_window ~bits:15 and q = De.Queue.create 4096 in
  let pos = ref 0 and out = Buffer.create 256 in
  let refill buf =
    let n = min (String.length s - !pos) (Bigstringaf.length buf) in
    Bigstringaf.blit_from_string s ~src_off:!pos buf ~dst_off:0 ~len:n;
    pos := !pos + n;
    n
  in
  let flush buf n =
    Buffer.add_string out (Bigstringaf.substring buf ~off:0 ~len:n)
  in
  let cfg = Gz.Higher.configuration Gz.Unix (fun () -> 0l) in
  Gz.Higher.compress ~level:6 ~w ~q ~refill ~flush () cfg i o;
  Buffer.contents out

(* Python's [gzip.compress(b"hello, world\n", mtime=0)]. *)
let hello =
  "\x1f\x8b\x08\x00\x00\x00\x00\x00\x02\xff\xcb\x48\xcd\xc9\xc9\xd7\x51\x28\xcf\x2f\xca\x49\xe1\x02\x00\x53\x74\x24\xf4\x0d\x00\x00\x00"

(* [gzip -n] of 24 a's: decompress's inflater reads a byte of the trailer
   as part of the deflate data. *)
let a24 =
  "\x1f\x8b\x08\x00\x00\x00\x00\x00\x00\x03\x4b\x4c\xc4\x0e\x00\x84\x7a\x02\xe6\x18\x00\x00\x00"

(* What a server sends: a status, headers, and a body in pieces, each
   written a millisecond after the one before, so that the client reads
   them apart. [length]: with a Content-Length; or else chunked over
   HTTP/1.1. *)
type answer = {
  status : int;
  headers : (string * string) list;
  pieces : string list;
  length : bool;
}

let answer ?(status = 200) ?(headers = [ ("Content-Encoding", "gzip") ])
    ?(length = true) pieces =
  { status; headers; pieces; length }

let total a = String.concat "" a.pieces

(* What each request asked for: its method, and its Accept-Encoding. *)
let seen = ref []

let saw meth headers =
  seen :=
    Printf.sprintf "%s, Accept-Encoding: %s" meth
      (match headers with [] -> "none" | l -> String.concat ", " l)
    :: !seen

let headers_of a =
  if a.length then
    ("Content-Length", string_of_int (String.length (total a))) :: a.headers
  else a.headers

(* The bytes of [a], over HTTP/1.1, in pieces. *)
let answer_h1 server meth a =
  let send = Server.send server in
  send (Printf.sprintf "HTTP/1.1 %d X\r\n" a.status);
  List.iter
    (fun (n, v) -> send (Printf.sprintf "%s: %s\r\n" n v))
    (headers_of a);
  let bodiless = meth = "HEAD" || a.status = 204 || a.status = 304 in
  let chunked = (not a.length) && not bodiless in
  if chunked then send "Transfer-Encoding: chunked\r\n";
  send "\r\n";
  let rec go = function
    | [] -> if chunked then send "0\r\n\r\n"
    | p :: rest ->
        if chunked then send (Printf.sprintf "%x\r\n%s\r\n" (String.length p) p)
        else send p;
        Vrun.after 0.001 (fun () -> go rest)
  in
  if not bodiless then go a.pieces

(* An HTTP/1.1 server that writes its own bytes: [respond server meth]
   answers each request's head. *)
let h1_server respond =
  let input = ref "" in
  let rec server =
    lazy
      (Server.raw (fun s ->
           input := !input ^ s;
           let rec heads () =
             match
               Str.search_forward (Str.regexp_string "\r\n\r\n") !input 0
             with
             | exception Not_found -> ()
             | j ->
                 let head = String.sub !input 0 j in
                 input :=
                   String.sub !input (j + 4) (String.length !input - j - 4);
                 let lines = String.split_on_char '\n' head in
                 let meth =
                   List.hd (String.split_on_char ' ' (List.hd lines))
                 in
                 saw meth
                   (List.filter_map
                      (fun l ->
                        match String.index_opt l ':' with
                        | Some k
                          when String.lowercase_ascii (String.sub l 0 k)
                               = "accept-encoding" ->
                            Some
                              (String.trim
                                 (String.sub l (k + 1)
                                    (String.length l - k - 1)))
                        | _ -> None)
                      (List.tl lines));
                 respond (Lazy.force server) meth;
                 heads ()
           in
           heads ()))
  in
  Lazy.force server

let h2_handler respond reqd =
  let req = H2.Reqd.request reqd in
  saw
    (H2.Method.to_string req.meth)
    (H2.Headers.get_multi req.headers "accept-encoding");
  let a = respond () in
  let response =
    H2.Response.create
      ~headers:
        (H2.Headers.of_list
           (List.map
              (fun (n, v) -> (String.lowercase_ascii n, v))
              (headers_of a)))
      (H2.Status.of_code a.status)
  in
  let w = H2.Reqd.respond_with_streaming reqd response in
  let rec go = function
    | [] -> H2.Body.Writer.close w
    | p :: rest ->
        H2.Body.Writer.write_string w p;
        H2.Body.Writer.flush w ignore;
        Vrun.after 0.001 (fun () -> go rest)
  in
  go a.pieces

(* Each request gets [respond ()]: over HTTP/2 when [h2]. *)
let serve ~h2 respond =
  Vrun.hosts :=
    fun _ ->
      Vrun.Serve
        (fun () ->
          if h2 then
            Server.create ~h2:(h2_handler respond) (fun _ -> assert false)
          else h1_server (fun server meth -> answer_h1 server meth (respond ())))

(* A server that sends [bytes] after a request's head, then closes. *)
let serve_raw bytes =
  Vrun.hosts :=
    fun _ ->
      Vrun.Serve
        (fun () ->
          h1_server (fun server _ ->
              Server.send server bytes;
              Server.close server))

let show_headers headers =
  String.concat ", "
    (List.filter_map
       (fun (n, v) ->
         match String.lowercase_ascii n with
         | "content-encoding" | "content-length" -> Some (n ^ ": " ^ v)
         | _ -> None)
       headers)

let show_body b =
  if b = hello then "(the gzip data, as it came)"
  else if String.length b <= 64 then Printf.sprintf "%S" b
  else Printf.sprintf "%d bytes" (String.length b)

let url ~h2 = if h2 then "https://example.test/" else "http://example.test/"

(* Sends a request, reads its body (with [Body.to_string], or chunk by
   chunk), and gives what came. *)
let fetch ?decompress ?(meth = `GET) ?(headers = []) ?max ?(chunks = false) ~h2
    client =
  let* r = Client.send client ?decompress ~headers meth (url ~h2) in
  match r with
  | Error e -> Vrun.return ("error: " ^ C.error_to_string e)
  | Ok resp -> (
      let head =
        Printf.sprintf "%d [%s]" resp.status (show_headers resp.headers)
      in
      let* body =
        if not chunks then Client.Body.to_string ?max resp.body
        else
          (* Chunk by chunk: each one at most 16 KiB. *)
          let b = Buffer.create 100 in
          let rec go () =
            let* c = Client.Body.next_slice resp.body in
            match c with
            | Ok (Some { buf; off; len }) ->
                if len > 16384 then print "  a chunk of %d bytes" len;
                Buffer.add_string b (Bigstringaf.substring buf ~off ~len);
                go ()
            | Ok None -> Vrun.return (Ok (Buffer.contents b))
            | Error e ->
                Vrun.return
                  (Error
                     (Printf.sprintf "%s, after %d bytes" (C.error_to_string e)
                        (Buffer.length b)))
          in
          let* r = go () in
          Vrun.return
            (Result.map_error
               (fun m -> { C.sent = true; reused = false; reason = `Failed m })
               r)
      in
      match body with
      | Ok b -> Vrun.return (Printf.sprintf "%s %s" head (show_body b))
      | Error e ->
          Vrun.return
            (Printf.sprintf "%s, body: %s" head
               (match e.reason with `Failed m -> m | _ -> C.error_to_string e)))

let config ~h2:_ = { C.default_config with decompress = true }
let tls ~h2 = if h2 then C.Runner_tls else No_tls

(* Runs [f], then prints what the server saw and the connections. *)
let test ?config:(cfg = config) ~h2 name f =
  print "== %s%s" name (if h2 then " (HTTP/2)" else "");
  Vrun.reset ();
  seen := [];
  let client = Client.create ~tls:(tls ~h2) ~config:(cfg ~h2) () in
  let outcomes = Vrun.run (fun () -> f client) in
  Vrun.settle ~d:100. ();
  List.iter (fun s -> print "  asked: %s" s) (List.rev !seen);
  List.iter (fun o -> print "  %s" o) outcomes;
  print "  connections opened: %d, open: %d"
    (Client.stats client).Httpc.Client.opened
    (Client.connections client);
  if !Vrun.timers <> [] then print "  TIMERS LEFT"

(* [n] requests, one after the other. *)
let rec repeat n f =
  if n = 0 then Vrun.return []
  else
    let* o = f () in
    let* os = repeat (n - 1) f in
    Vrun.return (o :: os)

let one ?config ?decompress ?meth ?headers ?max ?chunks ~h2 name a =
  test ?config ~h2 name (fun client ->
      serve ~h2 (fun () -> a);
      let* o = fetch ?decompress ?meth ?headers ?max ?chunks ~h2 client in
      Vrun.return [ o ])

let text n =
  let words =
    [| "the "; "body "; "of "; "a "; "response, "; "{\"id\": 42}\n" |]
  in
  let b = Buffer.create n in
  let i = ref 0 in
  while Buffer.length b < n do
    Buffer.add_string b words.(!i * 7 mod Array.length words);
    incr i
  done;
  Buffer.sub b 0 n

let () =
  List.iter
    (fun h2 ->
      test ~h2 "twice, on one connection" (fun client ->
          serve ~h2 (fun () -> answer [ hello ]);
          repeat 2 (fun () -> fetch ~h2 client));
      one ~h2 "off in the configuration"
        ~config:(fun ~h2 -> { (config ~h2) with decompress = false })
        (answer [ hello ]);
      one ~h2 "off for the request" ~decompress:false (answer [ hello ]);
      test ~h2 "on for the request"
        ~config:(fun ~h2 -> { (config ~h2) with decompress = false })
        (fun client ->
          serve ~h2 (fun () -> answer [ hello ]);
          let* o = fetch ~decompress:true ~h2 client in
          Vrun.return [ o ]);
      one ~h2 "the caller's own Accept-Encoding"
        ~headers:[ ("accept-encoding", "gzip") ]
        (answer [ hello ]);
      one ~h2 "a range" ~headers:[ ("Range", "bytes=0-") ] (answer [ hello ]);
      one ~h2 "HEAD" ~meth:`HEAD
        (answer ~length:false
           ~headers:[ ("Content-Encoding", "gzip"); ("Content-Length", "33") ]
           []);
      one ~h2 "204" (answer ~status:204 ~length:false []);
      one ~h2 "304" (answer ~status:304 ~length:false []);
      one ~h2 "an empty body" (answer []);
      one ~h2 "x-gzip, in capitals"
        (answer ~headers:[ ("Content-Encoding", "X-GZIP") ] [ hello ]);
      one ~h2 "br, which was not asked for"
        (answer ~headers:[ ("Content-Encoding", "br") ] [ "not brotli" ]);
      one ~h2 "gzip twice"
        (answer ~headers:[ ("Content-Encoding", "gzip, gzip") ] [ hello ]);
      one ~h2 "gzip twice, in two headers"
        (answer
           ~headers:
             [ ("Content-Encoding", "gzip"); ("Content-Encoding", "gzip") ]
           [ hello ]);
      one ~h2 "two members" (answer [ hello; a24 ]);
      one ~h2 "not gzip" (answer [ "{\"id\": 42}" ]);
      one ~h2 "garbage after the member" (answer [ hello ^ "\x00" ]);
      one ~h2 "a truncated member" (answer [ String.sub hello 0 30 ]);
      one ~h2 "a wrong CRC-32"
        (answer [ String.sub hello 0 25 ^ "\x00" ^ String.sub hello 26 7 ]);
      let big = text 100_000 in
      let pieces s =
        List.init
          ((String.length s + 999) / 1000)
          (fun i ->
            String.sub s (i * 1000) (min 1000 (String.length s - (i * 1000))))
      in
      one ~h2 "100 000 bytes, read chunk by chunk" ~chunks:true
        (answer (pieces (gzip big)));
      test ~h2 "over the limit, then a request on the same host"
        ~config:(fun ~h2 -> { (config ~h2) with max_decompressed = 50_000 })
        (fun client ->
          let n = ref 0 in
          serve ~h2 (fun () ->
              incr n;
              if !n = 1 then answer (pieces (gzip big)) else answer [ hello ]);
          let* a = fetch ~chunks:true ~h2 client in
          let* b = fetch ~h2 client in
          Vrun.return [ a; b ]);
      test ~h2 "Body.to_string's limit"
        ~config:(fun ~h2 -> { (config ~h2) with decompress = false })
        (fun client ->
          serve ~h2 (fun () -> answer ~headers:[] [ "0123456789" ]);
          let* a = fetch ~max:10 ~h2 client in
          let* b = fetch ~max:9 ~h2 client in
          Vrun.return [ a; b ]))
    [ false; true ]

let () =
  test ~h2:false "chunked, in pieces of a byte" (fun client ->
      serve ~h2:false (fun () ->
          answer ~length:false (List.init 33 (fun i -> String.make 1 hello.[i])));
      let* o = fetch ~h2:false client in
      Vrun.return [ o ]);
  test ~h2:false "until the connection closes, truncated" (fun client ->
      serve_raw
        ("HTTP/1.1 200 OK\r\nContent-Encoding: gzip\r\n\r\n"
       ^ String.sub hello 0 30);
      let* o = fetch ~h2:false client in
      Vrun.return [ o ]);
  test ~h2:false "until the connection closes, whole" (fun client ->
      serve_raw ("HTTP/1.1 200 OK\r\nContent-Encoding: gzip\r\n\r\n" ^ hello);
      let* o = fetch ~h2:false client in
      Vrun.return [ o ]);
  test ~h2:false "a Content-Length that the connection does not reach"
    (fun client ->
      serve_raw
        ("HTTP/1.1 200 OK\r\n\
          Content-Encoding: gzip\r\n\
          Content-Length: 33\r\n\
          \r\n" ^ String.sub hello 0 30);
      let* o = fetch ~h2:false client in
      Vrun.return [ o ])

(* A caller that takes its time with each chunk while the server sends
   more: each slice is still as it came when the caller reads again, and
   the body as sent, decompressed or not. Over HTTP/2, a chunk that comes
   while the caller waits is a slice of the bytes read (h2 reads in place),
   which the connection must leave as it is. The pieces come in pairs, a
   millisecond apart, every 10 ms; the caller holds each chunk for 2 ms. *)
let () =
  (* Words drawn at random: a piece of the gzip data makes several
     chunks. *)
  let random = Random.State.make [| 7 |] in
  let words =
    [| "the "; "body "; "of "; "a "; "response, "; "{\"id\": 42}\n" |]
  in
  let body =
    let b = Buffer.create 300_000 in
    while Buffer.length b < 300_000 do
      Buffer.add_string b words.(Random.State.int random (Array.length words))
    done;
    Buffer.sub b 0 300_000
  in
  let pieces s =
    List.init
      ((String.length s + 8191) / 8192)
      (fun i ->
        String.sub s (i * 8192) (min 8192 (String.length s - (i * 8192))))
  in
  let serve_pairs headers pieces =
    Vrun.hosts :=
      fun _ ->
        Vrun.Serve
          (fun () ->
            Server.create
              ~h2:(fun reqd ->
                let w =
                  H2.Reqd.respond_with_streaming reqd
                    (H2.Response.create
                       ~headers:(H2.Headers.of_list headers)
                       `OK)
                in
                let rec go i = function
                  | [] -> H2.Body.Writer.close w
                  | p :: rest ->
                      H2.Body.Writer.write_string w p;
                      H2.Body.Writer.flush w ignore;
                      Vrun.after
                        (if i mod 2 = 0 then 0.001 else 0.01)
                        (fun () -> go (i + 1) rest)
                in
                go 0 pieces)
              (fun _ -> assert false))
  in
  List.iter
    (fun (name, headers, data) ->
      test ~h2:true name (fun client ->
          serve_pairs headers (pieces data);
          let* r = Client.send client `GET (url ~h2:true) in
          match r with
          | Error e -> Vrun.return [ "error: " ^ C.error_to_string e ]
          | Ok resp ->
              let b = Buffer.create 100 and kept = ref true in
              let rec go () =
                let* c = Client.Body.next_slice resp.body in
                match c with
                | Ok (Some { buf; off; len }) ->
                    let s = Bigstringaf.substring buf ~off ~len in
                    Buffer.add_string b s;
                    let* () =
                      Vrun.wait (fun k ->
                          Vrun.after 0.002 k;
                          ignore)
                    in
                    if Bigstringaf.substring buf ~off ~len <> s then
                      kept := false;
                    go ()
                | Ok None ->
                    Vrun.return
                      (Printf.sprintf "%d bytes, %s; slices kept: %b"
                         (Buffer.length b)
                         (if Buffer.contents b = body then "as sent"
                          else "changed")
                         !kept)
                | Error e -> Vrun.return ("error: " ^ C.error_to_string e)
              in
              let* o = go () in
              Vrun.return [ o ]))
    [
      ("a large body, read slowly", [], body);
      ( "a large gzip body, read slowly",
        [ ("content-encoding", "gzip") ],
        gzip body );
    ]

(* A gzip member whose deflate data copies the byte before 258 times,
   again and again: [copies] times, in 13 bits each. Its trailer is left
   out, as the limit comes first. *)
let bomb copies =
  let b = Buffer.create 1024 and acc = ref 0 and n = ref 0 in
  let bits v k =
    acc := !acc lor (v lsl !n);
    n := !n + k;
    while !n >= 8 do
      Buffer.add_char b (Char.chr (!acc land 0xff));
      acc := !acc lsr 8;
      n := !n - 8
    done
  in
  (* A Huffman code goes from its first bit. *)
  let code c k =
    for i = k - 1 downto 0 do
      bits ((c lsr i) land 1) 1
    done
  in
  (* The last block, with fixed codes; the byte 0; then [copies] times a
     length of 258 at a distance of 1. *)
  bits 1 1;
  bits 1 2;
  code 0x30 8;
  for _ = 1 to copies do
    code 0xc5 8;
    code 0 5
  done;
  (* The end of the block. *)
  bits 0 7;
  "\x1f\x8b\x08\x00\x00\x00\x00\x00\x00\x03" ^ Buffer.contents b

let () =
  let body = bomb 300_000 in
  print "(the bomb: %d bytes, for %d)" (String.length body) (1 + (258 * 300_000));
  test ~h2:false "the default limit" (fun client ->
      serve ~h2:false (fun () -> answer [ body ]);
      let* o = fetch ~chunks:true ~h2:false client in
      Vrun.return [ o ])

(* The same gzip data, cut in two at each byte, a byte at a time, and at
   random, over HTTP/1.1 with a Content-Length and chunked, and over
   HTTP/2: the body must not depend on the cuts. *)
let () =
  let data = hello ^ a24 in
  let expected = "hello, world\n" ^ String.make 24 'a' in
  let n = String.length data in
  let cuts =
    ("a byte at a time", List.init n (fun i -> String.make 1 data.[i]))
    :: List.init (n - 1) (fun i ->
        ( Printf.sprintf "cut at %d" (i + 1),
          [ String.sub data 0 (i + 1); String.sub data (i + 1) (n - i - 1) ] ))
  in
  List.iter
    (fun (h2, length) ->
      let runs = ref 0 and wrong = ref 0 in
      List.iter
        (fun (how, pieces) ->
          Vrun.reset ();
          let client = Client.create ~tls:(tls ~h2) ~config:(config ~h2) () in
          serve ~h2 (fun () -> answer ~length pieces);
          let o = Vrun.run (fun () -> fetch ~h2 client) in
          Vrun.settle ~d:100. ();
          incr runs;
          let want = Printf.sprintf "200 [] %S" expected in
          if o <> want then (
            incr wrong;
            print "  %s: %s" how o))
        cuts;
      print "== cut in pieces%s%s: %d runs, %d wrong"
        (if length then ", with a Content-Length" else ", chunked")
        (if h2 then " (HTTP/2)" else "")
        !runs !wrong)
    [ (false, true); (false, false); (true, true) ]

(* A prefix of a decompressed body whose compressed bytes have all come:
   the rest is dropped, the body aborted, its decoder closed. And a decoder
   named "*" is refused. *)
let () =
  List.iter
    (fun h2 ->
      test ~h2 "a prefix, the compressed body all come" (fun client ->
          serve ~h2 (fun () -> answer [ gzip (text 100_000) ]);
          let* r = Client.send client `GET (url ~h2) in
          match r with
          | Error e -> Vrun.return [ "error: " ^ C.error_to_string e ]
          | Ok resp -> (
              (* Let every compressed byte come. *)
              let* () =
                Vrun.wait (fun k ->
                    Vrun.after 1. k;
                    ignore)
              in
              let* p = Client.Body.to_string_prefix ~max:10 resp.body in
              let* after = Client.Body.next resp.body in
              match p with
              | Ok (s, truncated) ->
                  Vrun.return
                    [
                      Printf.sprintf "%S truncated %b, aborted %b" s truncated
                        (match after with
                        | Error { reason = `Aborted; _ } -> true
                        | _ -> false);
                    ]
              | Error e -> Vrun.return [ "error: " ^ C.error_to_string e ])))
    [ false; true ];
  match
    Client.create ~tls:C.No_tls
      ~config:
        {
          C.default_config with
          decoders = [ { C.encoding = "*"; create = (fun () -> assert false) } ];
        }
      ()
  with
  | _ -> print "a decoder named *: accepted?!"
  | exception Invalid_argument m -> print "a decoder named *: %s" m

(* Complete gzip stream buffered before a truncated Content-Length closes:
   Body.to_string and Body.to_string_prefix drain the buffered undecoded bytes
   before surfacing the transport error. *)
let () =
  let raw_truncated =
    "HTTP/1.1 200 OK\r\nContent-Encoding: gzip\r\nContent-Length: 999\r\n\r\n"
    ^ hello
  in
  test ~h2:false "to_string drains undecoded gzip before transport error"
    (fun client ->
      serve_raw raw_truncated;
      let* r = Client.send client `GET (url ~h2:false) in
      match r with
      | Error e -> Vrun.return [ "error: " ^ C.error_to_string e ]
      | Ok resp -> (
          let* () =
            Vrun.wait (fun k ->
                Vrun.after 1. k;
                ignore)
          in
          let* s = Client.Body.to_string ~max:5 resp.body in
          match s with
          | Ok body -> Vrun.return [ Printf.sprintf "ok %S" body ]
          | Error { reason = `Too_large n; _ } ->
              Vrun.return [ Printf.sprintf "too large (%d)" n ]
          | Error e -> Vrun.return [ "error: " ^ C.error_to_string e ]));
  test ~h2:false "to_string_prefix drains undecoded gzip before transport error"
    (fun client ->
      serve_raw raw_truncated;
      let* r = Client.send client `GET (url ~h2:false) in
      match r with
      | Error e -> Vrun.return [ "error: " ^ C.error_to_string e ]
      | Ok resp -> (
          let* () =
            Vrun.wait (fun k ->
                Vrun.after 1. k;
                ignore)
          in
          let* p = Client.Body.to_string_prefix ~max:5 resp.body in
          match p with
          | Ok (s, truncated) ->
              Vrun.return [ Printf.sprintf "ok %S truncated=%b" s truncated ]
          | Error e -> Vrun.return [ "error: " ^ C.error_to_string e ]))
