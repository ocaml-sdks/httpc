(* Tests for Navette_zstd: streaming codec invariants, DoS caps, and
   end-to-end HTTP/1.1 + HTTP/2 negotiation across Httpc, Httpd,
   Httpc_session, and Httpd_router. *)

open Navette_kit
module C = Httpc.Client
module Client = C.Make (Vrun)
module S = Httpd.Server.Make (Vrun)
module Session = Httpc_session.Make (Client)
module App = Httpd_router.Make (S)

let return = Vrun.return
let ( let* ) = Vrun.bind

(* What [with_response]'s function returned, whatever it is. *)
let ok p =
  let* v = p in
  Vrun.return (Ok v)

(* The status and the body, for the tests that need no more. *)
let get_string s ?query ?headers ?max ?headers_timeout url =
  let* r = Session.request s ?query ?headers ?max ?headers_timeout `GET url in
  return
    (Result.map (fun (r : string Session.response_of) -> (r.status, r.body)) r)

let print fmt = Printf.printf (fmt ^^ "\n%!")

let decode_chunked ?window_log_max ?(buffer_size = 16384) ~chunk_size compressed
    =
  let dec = (Navette_zstd.decoder ?window_log_max ~buffer_size ()).create () in
  let out = Buffer.create 256 in
  let len = String.length compressed in
  let pos = ref 0 in
  let rec loop () =
    match dec.next () with
    | `Output (ba, off, n) ->
        Buffer.add_string out (Bigstringaf.substring ba ~off ~len:n);
        loop ()
    | `End -> Ok (Buffer.contents out)
    | `Error m -> Error m
    | `Await ->
        if !pos < len then (
          let n = min chunk_size (len - !pos) in
          let ba = Bigstringaf.of_string ~off:!pos ~len:n compressed in
          pos := !pos + n;
          dec.input ba ~off:0 ~len:n;
          loop ())
        else (
          dec.finish ();
          loop ())
  in
  Fun.protect ~finally:dec.close loop

let stream_compress ?level ~chunk_size s =
  let enc = (Navette_zstd.encoder ?level ()).create_stream () in
  let out = Buffer.create 256 in
  let len = String.length s in
  let rec feed off =
    if off < len then (
      let n = min chunk_size (len - off) in
      (match enc.feed (String.sub s off n) with
      | Some c -> Buffer.add_string out c
      | None -> ());
      feed (off + n))
  in
  Fun.protect ~finally:enc.close (fun () ->
      feed 0;
      (match enc.finish () with
      | Some c -> Buffer.add_string out c
      | None -> ());
      Buffer.contents out)

let () =
  print "== navette-zstd unit & framing";
  let maj, _min, _pat = Navette_zstd.version () in
  print "zstd major >= 1: %b" (maj >= 1);

  (* Empty input *)
  print "empty raw: %b" (Navette_zstd.decompress_string "" = Ok "");
  let z_empty = Navette_zstd.compress_string "" in
  print "empty frame roundtrip: %b"
    (Navette_zstd.decompress_string z_empty = Ok "");

  (* Small, repetitive (larger than 16 KiB buffer -> exercises pending_out!),
     and pseudo-random binary *)
  let payloads =
    [
      ("small", "hello zstd world!");
      ("big-repeat", String.make 80_000 'A');
      ( "binary",
        String.init 12_345 (fun i ->
            Char.chr (((i * 37 lxor (i lsr 3)) + 17) land 0xff)) );
    ]
  in
  List.iter
    (fun (label, data) ->
      let z1 = Navette_zstd.compress_string data in
      let z2 = stream_compress ~chunk_size:1111 data in
      let ok1 = Navette_zstd.decompress_string z1 = Ok data in
      let ok2 = Navette_zstd.decompress_string z2 = Ok data in
      (* Test chunk-split invariance across tiny output buffer & tiny input chunks *)
      let ok_split =
        List.for_all
          (fun cs ->
            decode_chunked ~buffer_size:257 ~chunk_size:cs z2 = Ok data)
          [ 1; 2; 3; 7; 19; 1024 ]
      in
      print "%s: oneshot=%b stream=%b splits=%b smaller=%b" label ok1 ok2
        ok_split
        (String.length z1 < String.length data || String.length data < 32))
    payloads;

  (* Multi-frame concatenated zstd (RFC 8878 §3.1.1) *)
  let multi =
    Navette_zstd.compress_string "part-one|"
    ^ stream_compress ~chunk_size:3 "part-two|"
    ^ Navette_zstd.compress_string "part-three"
  in
  print "multi-frame: %b"
    (decode_chunked ~buffer_size:7 ~chunk_size:5 multi
    = Ok "part-one|part-two|part-three");

  (* Truncated frame, corrupted bytes, trailing garbage *)
  let z_sample = Navette_zstd.compress_string "hello zstd truncation check" in
  let trunc = String.sub z_sample 0 (String.length z_sample - 3) in
  print "truncated err=%b"
    (Result.is_error (Navette_zstd.decompress_string trunc));
  print "garbage err=%b"
    (Result.is_error (Navette_zstd.decompress_string "not a zstd frame"));
  print "trailing garbage err=%b"
    (Result.is_error (Navette_zstd.decompress_string (z_sample ^ "junk")));

  (* A frame whose header declares 85 bytes, with an empty block: libzstd
     refuses it in one piece, and the decoder in pieces too. *)
  let lying = "\x28\xb5\x2f\xfd\x24\x55\x01\x00\x00\x99\xe9\xd8\x51" in
  print "declared size not met: err=%b, in pieces err=%b"
    (Result.is_error (Navette_zstd.decompress_string lying))
    (List.for_all
       (fun cs -> Result.is_error (decode_chunked ~chunk_size:cs lying))
       [ 1; 3; 7 ]);
  (* A skippable frame declares its own length, and gives no output. *)
  let skippable = "\x50\x2a\x4d\x18\x03\x00\x00\x00abc" in
  print "skippable frame, then a frame, in pieces: %b"
    (List.for_all
       (fun cs ->
         decode_chunked ~chunk_size:cs (skippable ^ z_sample)
         = Ok "hello zstd truncation check")
       [ 1; 3; 7 ]);
  print "a frame of a declared size, in pieces: %b"
    (List.for_all
       (fun cs ->
         decode_chunked ~chunk_size:cs z_sample
         = Ok "hello zstd truncation check")
       [ 1; 3; 7 ]);
  (* A compressed block of size 0 has not even the headers of its literals
     and sequences: libzstd refuses it in one piece, but its streaming
     decoder takes it for an empty block when it comes in pieces. *)
  let empty_compressed =
    "\x28\xb5\x2f\xfd\x24\x00\x05\x00\x00\x99\xe9\xd8\x51"
  in
  print "empty compressed block: err=%b, in pieces err=%b"
    (Result.is_error (Navette_zstd.decompress_string empty_compressed))
    (List.for_all
       (fun cs ->
         Result.is_error (decode_chunked ~chunk_size:cs empty_compressed))
       [ 1; 3; 7 ]);
  (* Empty raw blocks are allowed. *)
  let empty_raw =
    "\x28\xb5\x2f\xfd\x24\x00\x00\x00\x00\x00\x00\x00\x01\x00\x00\x99\xe9\xd8\x51"
  in
  print "empty raw blocks: %b, in pieces %b"
    (Navette_zstd.decompress_string empty_raw = Ok "")
    (List.for_all
       (fun cs -> decode_chunked ~chunk_size:cs empty_raw = Ok "")
       [ 1; 3; 7 ]);
  (* A streamed frame declares no size, and has a window descriptor. *)
  let streamed =
    let e = (Navette_zstd.encoder ()).create_stream () in
    let a = Option.value (e.feed (String.make 5000 'q' ^ "tail")) ~default:"" in
    a ^ Option.value (e.finish ()) ~default:""
  in
  print "frames of each kind, in pieces: %b"
    (List.for_all
       (fun cs ->
         decode_chunked ~chunk_size:cs
           (z_sample ^ streamed ^ skippable ^ empty_raw ^ z_sample)
         = Ok
             ("hello zstd truncation check" ^ String.make 5000 'q' ^ "tail"
            ^ "hello zstd truncation check"))
       [ 1; 3; 7; 4096 ]);

  (* Decompression bomb cap (max) & window_log_max cap *)
  let bomb = Navette_zstd.compress_string (String.make 100_000 'Z') in
  print "max cap enforced=%b"
    (Result.is_error (Navette_zstd.decompress_string ~max:1024 bomb));
  let wide = Navette_zstd.compress_string ~level:10 (String.make 65_536 'W') in
  print "window_log_max cap enforced=%b default_ok=%b"
    (Result.is_error (Navette_zstd.decompress_string ~window_log_max:10 wide))
    (Navette_zstd.decompress_string wide = Ok (String.make 65_536 'W'));
  (* Frames that ask for a window, with one raw block of one byte: RFC 9659
     allows 8 MiB, which is the default limit, and no more. *)
  let window_frame descriptor =
    "\x28\xb5\x2f\xfd\x00" ^ String.make 1 descriptor ^ "\x09\x00\x00x"
  in
  let show = function Ok s -> Printf.sprintf "Ok %S" s | Error _ -> "Error" in
  print "window 8 MiB: %s, 9 MiB: %s, 16 MiB: %s, 16 MiB with a limit of 24: %s"
    (show (Navette_zstd.decompress_string (window_frame '\x68')))
    (show (Navette_zstd.decompress_string (window_frame '\x69')))
    (show (Navette_zstd.decompress_string (window_frame '\x70')))
    (show
       (Navette_zstd.decompress_string ~window_log_max:24 (window_frame '\x70')));
  print "window 16 MiB, streamed: %s"
    (show (decode_chunked ~chunk_size:3 (window_frame '\x70')));
  (* A frame of zstd v0.7, whose decoder, in libzstd, has its own limit for
     the window: refused, however it comes. *)
  let legacy =
    "\x27\xb5\x2f\xfd\x00\x88"
    ^ String.concat ""
        (List.init 511 (fun _ -> "\x00\x00\x05\xf2\x00\x00\x78\x00"))
    ^ "\xc0\x00\x00"
  in
  print "a frame of v0.7: %s, in pieces: %s, after another frame: %s"
    (show (Navette_zstd.decompress_string legacy))
    (String.concat " "
       (List.map
          (fun chunk_size -> show (decode_chunked ~chunk_size legacy))
          [ 1; 3; 7 ]))
    (show (Navette_zstd.decompress_string (z_sample ^ legacy)));
  (* The encoder keeps to 8 MiB at every level. *)
  let data = String.init 100_000 (fun i -> Char.chr (i * 7 mod 251)) in
  print "levels 19 to 22, decoded by default: %s"
    (String.concat " "
       (List.map
          (fun level ->
            let e = (Navette_zstd.encoder ~level ()).create_stream () in
            let a = Option.value (e.feed data) ~default:"" in
            let z = a ^ Option.value (e.finish ()) ~default:"" in
            string_of_bool
              (Navette_zstd.decompress_string z = Ok data
              && Navette_zstd.decompress_string
                   (Navette_zstd.compress_string ~level data)
                 = Ok data))
          [ 19; 20; 21; 22 ]));

  (* Each piece fed can be decompressed at once, a large one too, which takes
     several outputs. *)
  let enc = (Navette_zstd.encoder ()).create_stream () in
  let dec = (Navette_zstd.decoder ()).create () in
  let noise =
    let st = Random.State.make [| 7 |] in
    String.init 200_000 (fun _ -> Char.chr (Random.State.int st 256))
  in
  let sent_now piece =
    match enc.feed piece with
    | None -> piece = ""
    | Some c ->
        let got = Buffer.create 256 in
        ignore (dec.next ());
        dec.input
          (Bigstringaf.of_string c ~off:0 ~len:(String.length c))
          ~off:0 ~len:(String.length c);
        let rec drain () =
          match dec.next () with
          | `Output (b, off, len) ->
              Buffer.add_string got (Bigstringaf.substring b ~off ~len);
              drain ()
          | _ -> ()
        in
        drain ();
        Buffer.contents got = piece
  in
  print "pieces flushed: %s"
    (String.concat " "
       (List.map
          (fun p -> string_of_bool (sent_now p))
          [ "data: one\n\n"; ""; "data: two\n\n"; noise; "x" ]));
  enc.close ();
  dec.close ();

  (* Invalid arguments *)
  let raises_invalid f =
    try
      ignore (f ());
      false
    with Invalid_argument _ -> true
  in
  print "invalid args level=%b wlog=%b buf=%b"
    (raises_invalid (fun () -> Navette_zstd.encoder ~level:999 ()))
    (raises_invalid (fun () -> Navette_zstd.decoder ~window_log_max:5 ()))
    (raises_invalid (fun () -> Navette_zstd.decoder ~buffer_size:0 ()));

  (* End-to-end HTTP/1.1 & HTTP/2 with Httpc, Httpd, Session, Router *)
  let run_e2e label protocols =
    print "== e2e %s" label;
    Vrun.reset ();
    let big = String.make 4096 'x' in
    let routes =
      [
        App.get "/str" (fun _ ->
            return (App.Resp.text big |> App.Resp.with_etag "\"s1\""));
        App.get "/stream" (fun _ ->
            let chunks =
              ref
                [
                  String.make 1500 'a';
                  String.make 1500 'b';
                  String.make 1500 'c';
                ]
            in
            let next () =
              match !chunks with
              | [] -> return None
              | x :: xs ->
                  chunks := xs;
                  return (Some x)
            in
            return
              (S.response
                 ~headers:[ ("content-type", "text/plain") ]
                 200 (S.stream next)));
        App.get "/bomb" (fun _ ->
            return (App.Resp.text (String.make 20_000 'B')));
      ]
    in
    let handler =
      App.to_handler routes
      |> App.Middleware.compress ~encoders:[ Navette_zstd.encoder () ]
    in
    let srv = S.create () handler in
    (Vrun.hosts :=
       fun _ ->
         Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve srv sock)));
    Vrun.run (fun () ->
        let zstd_client =
          Client.create ~tls:C.No_tls
            ~config:
              {
                C.default_config with
                protocols;
                cleartext = C.Cleartext_anywhere;
                decompress = true;
                decoders = [ Navette_zstd.decoder () ];
                max_decompressed = 8192;
              }
            ()
        in
        let gzip_client =
          Client.create ~tls:C.No_tls
            ~config:
              {
                C.default_config with
                protocols;
                cleartext = C.Cleartext_anywhere;
                decompress = true;
              }
            ()
        in
        let raw_client =
          Client.create ~tls:C.No_tls
            ~config:
              {
                C.default_config with
                protocols;
                cleartext = C.Cleartext_anywhere;
                decompress = false;
              }
            ()
        in
        let s_zstd = Session.create ~base_url:"http://z.test" zstd_client in
        (* 1. Auto zstd decompression on String + Stream *)
        let* r1 = get_string s_zstd "/str" in
        (match r1 with
        | Ok (st, b) -> print "auto-zstd str: %d ok=%b" st (b = big)
        | Error e -> print "auto-zstd str err: %s" (Session.error_to_string e));
        let* r2 = get_string s_zstd "/stream" in
        (match r2 with
        | Ok (st, b) ->
            let expected =
              String.make 1500 'a' ^ String.make 1500 'b' ^ String.make 1500 'c'
            in
            print "auto-zstd stream: %d ok=%b" st (b = expected)
        | Error e ->
            print "auto-zstd stream err: %s" (Session.error_to_string e));

        (* 2. Raw inspect verifies server picked Content-Encoding: zstd, Vary, weak ETag *)
        let* r_raw =
          Client.with_response raw_client
            ~headers:[ ("Accept-Encoding", "zstd, gzip") ]
            `GET "http://z.test/str"
            (fun resp ->
              ok
                (let* b = Client.Body.to_string resp.body in
                 return (resp.status, resp.headers, Result.value b ~default:"")))
        in
        (match r_raw with
        | Ok (st, hs, raw_body) ->
            let ce =
              Option.value (Headers.get hs "content-encoding") ~default:"-"
            in
            let vary = Option.value (Headers.get hs "vary") ~default:"-" in
            let etag = Option.value (Headers.get hs "etag") ~default:"-" in
            let dec_ok = Navette_zstd.decompress_string raw_body = Ok big in
            print "raw zstd: %d ce=%s vary=%s etag=%s dec=%b" st ce vary etag
              dec_ok
        | Error e -> print "raw err: %s" (C.error_to_string e));

        (* 3. Client with only gzip still negotiates gzip cleanly *)
        let* r_gz =
          Client.with_response gzip_client `GET "http://z.test/str" (fun resp ->
              ok
                (let* b = Client.Body.to_string resp.body in
                 return (resp.status, Result.value b ~default:"")))
        in
        (match r_gz with
        | Ok (st, b) -> print "gzip fallback: %d ok=%b" st (b = big)
        | Error e -> print "gzip err: %s" (C.error_to_string e));

        (* 4. max_decompressed enforces cap on zstd decompression bomb *)
        let* r_bomb = get_string s_zstd "/bomb" in
        (match r_bomb with
        | Error (`Http { reason = `Too_large n; _ }) ->
            print "bomb capped: Too_large %d" n
        | Ok (st, b) -> print "bomb NOT capped: %d len=%d" st (String.length b)
        | Error e -> print "bomb other err: %s" (Session.error_to_string e));

        Client.close zstd_client;
        Client.close gzip_client;
        Client.close raw_client;
        return ());
    Vrun.settle ()
  in
  run_e2e "HTTP/1.1" [ `Http1 ];
  run_e2e "HTTP/2" [ `Http2_cleartext ];

  (* Crafted zstd frame header with 8-byte Frame_Content_Size = 2^63 - 1
     (exceeds OCaml 63-bit Max_long) must be rejected, not treated as unknown. *)
  let huge_fcs =
    "\x28\xb5\x2f\xfd" (* zstd magic *)
    ^ "\xe0" (* FCS_Flag=3 (8 bytes), Single_Segment=1, no dict *)
    ^ "\xff\xff\xff\xff\xff\xff\xff\x7f" (* 2^63 - 1 *)
    ^ "\x01\x00\x00" (* last raw block, size 0 *)
  in
  print "huge fcs rejected=%b"
    (Result.is_error (Navette_zstd.decompress_string huge_fcs))
