open Httpc_test_support
module C = Httpc.Client
module Client = C.Make (Vrun)
module S = Httpd.Server.Make (Vrun)
module App = Httpd_router.Make (S)
module Ws_client = Navette_ws.Client.Make (Client)
module Ws_server = Navette_ws.Server.Make (S)
module Frame = Navette_ws.Frame
module Close_code = Navette_ws.Close_code
module Handshake = Navette_ws.Handshake

let ( let* ) = Vrun.bind

(* What [with_response]'s function returned, whatever it is. *)
let ok p =
  let* v = p in
  Vrun.return (Ok v)

let return = Vrun.return
let print fmt = Printf.printf (fmt ^^ "\n%!")

let deterministic_rng seed =
  let state = ref seed in
  fun n ->
    let b = Bytes.create n in
    for i = 0 to n - 1 do
      state := ((!state * 1103515245) + 12345) land 0x7fffffff;
      Bytes.set_uint8 b i ((!state lsr 16) land 0xff)
    done;
    Bytes.unsafe_to_string b

let raises_invalid f =
  try
    ignore (f ());
    false
  with Invalid_argument _ -> true

let parse_all ?(max_data_len = Navette_ws.default_max_message) ~mode ~chunk_size
    wire =
  let p = Frame.Parser.create ~mode in
  let len = String.length wire in
  let acc = ref [] in
  let rec feed off =
    if off >= len then Ok (List.rev !acc)
    else
      let take = min chunk_size (len - off) in
      let rec drain sub_off sub_len =
        let consumed, ev =
          Frame.Parser.step_string ~max_data_len p wire ~off:sub_off
            ~len:sub_len
        in
        match ev with
        | `Need_input ->
            if consumed < sub_len then failwith "Need_input with leftover"
            else feed (off + take)
        | `Frame f ->
            acc := f :: !acc;
            let rem = sub_len - consumed in
            if rem > 0 then drain (sub_off + consumed) rem else feed (off + take)
        | `Error err -> Error err
      in
      drain off take
  in
  feed 0

let parse_all_bigstring ?(max_data_len = Navette_ws.default_max_message) ~mode
    ~chunk_size wire =
  let p = Frame.Parser.create ~mode in
  let len = String.length wire in
  let bs = Bigstringaf.of_string ~off:0 ~len wire in
  let acc = ref [] in
  let rec feed off =
    if off >= len then Ok (List.rev !acc)
    else
      let take = min chunk_size (len - off) in
      let rec drain sub_off sub_len =
        let consumed, ev =
          Frame.Parser.step_bigstring ~max_data_len p bs ~off:sub_off
            ~len:sub_len
        in
        match ev with
        | `Need_input -> feed (off + take)
        | `Frame f ->
            acc := f :: !acc;
            let rem = sub_len - consumed in
            if rem > 0 then drain (sub_off + consumed) rem else feed (off + take)
        | `Error err -> Error err
      in
      drain off take
  in
  feed 0

let show_proto_err = function
  | `Protocol_error m -> "protocol:" ^ m
  | `Invalid_utf8 -> "invalid_utf8"
  | `Message_too_big -> "message_too_big"

let show_msg = function
  | Navette_ws.Text s -> Printf.sprintf "Text(%d,%S)" (String.length s) s
  | Navette_ws.Binary s -> Printf.sprintf "Binary(%d)" (String.length s)

let raw_scripted_server ~response ?(after = "") ?(on_client_data = fun _ -> ())
    () =
  let head_end s =
    let n = String.length s in
    let rec go i =
      if i + 4 > n then None
      else if String.sub s i 4 = "\r\n\r\n" then Some (i + 4)
      else go (i + 1)
    in
    go 0
  in
  Vrun.hosts :=
    fun _ ->
      Vrun.Serve
        (fun () ->
          let buf = Buffer.create 256 in
          let switched = ref false in
          let rec srv =
            lazy
              (Server.raw (fun data ->
                   let t = Lazy.force srv in
                   if !switched then on_client_data data
                   else (
                     Buffer.add_string buf data;
                     let s = Buffer.contents buf in
                     match head_end s with
                     | None -> ()
                     | Some i ->
                         switched := true;
                         let head = String.sub s 0 i in
                         let key =
                           List.find_map
                             (fun line ->
                               let line = String.trim line in
                               match String.index_opt line ':' with
                               | Some c
                                 when String.lowercase_ascii
                                        (String.trim (String.sub line 0 c))
                                      = "sec-websocket-key" ->
                                   Some
                                     (String.trim
                                        (String.sub line (c + 1)
                                           (String.length line - c - 1)))
                               | _ -> None)
                             (String.split_on_char '\n' head)
                         in
                         let resp = response (Option.value key ~default:"") in
                         Server.send t (resp ^ after);
                         let rest = String.sub s i (String.length s - i) in
                         if rest <> "" then on_client_data rest)))
          in
          Lazy.force srv)

let ok_101 ?(extra = "") key =
  Printf.sprintf
    "HTTP/1.1 101 Switching Protocols\r\n\
     Upgrade: websocket\r\n\
     Connection: Upgrade\r\n\
     Sec-WebSocket-Accept: %s\r\n\
     %s\r\n"
    (Handshake.accept_key key) extra

let check_vrun_clean label =
  Vrun.settle ~d:100. ();
  let all_closed = List.for_all (fun s -> s.Vrun.closed) !Vrun.sockets in
  let timers = List.length !Vrun.timers in
  if (not all_closed) || timers <> 0 then
    print "  LEAK in %s: closed=%b timers=%d" label all_closed timers

let () =
  Mirage_crypto_rng_unix.use_default ();

  (* 1. Handshake & RFC 6455 SHA-1 vector *)
  print "== handshake";
  let rfc_key = "dGhlIHNhbXBsZSBub25jZQ==" in
  let rfc_accept = Handshake.accept_key rfc_key in
  print "rfc6455 accept=%s ok=%b" rfc_accept
    (rfc_accept = "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=");
  print "valid keys: rfc=%b padded=%b zeros=%b"
    (Handshake.is_valid_key rfc_key)
    (Handshake.is_valid_key ("  " ^ rfc_key ^ "\t"))
    (Handshake.is_valid_key "AAAAAAAAAAAAAAAAAAAAAA==");
  print "invalid keys: short=%b long=%b no_pad=%b bad_char=%b non_zero_pad=%b"
    (Handshake.is_valid_key "dGhlIHNhbXBsZSBub25jZQ=")
    (Handshake.is_valid_key "dGhlIHNhbXBsZSBub25jZQ==A")
    (Handshake.is_valid_key "AAAAAAAAAAAAAAAAAAAAAAAA")
    (Handshake.is_valid_key "dGhlIHNhbXBsZSBub25jZ!==")
    (Handshake.is_valid_key "AAAAAAAAAAAAAAAAAAAAAB==");
  (match Handshake.parse_protocols [ "chat, superchat"; "v2" ] with
  | Ok ps -> print "protocols ok: %s" (String.concat ";" ps)
  | Error e -> print "protocols err: %s" e);
  (match Handshake.parse_protocols [ "chat, chat" ] with
  | Ok _ -> print "dup unexpected ok"
  | Error e -> print "protocols dup: %s" e);
  (match Handshake.parse_protocols [ "bad proto" ] with
  | Ok _ -> print "invalid unexpected ok"
  | Error e -> print "protocols bad: %s" e);

  (* 2. Close codes & close payload validation *)
  print "== close codes";
  let valid_codes = [ 1000; 1001; 1002; 1003; 1007; 1011; 1014; 3000; 4999 ] in
  let invalid_codes =
    [ 0; 999; 1004; 1005; 1006; 1015; 1016; 2999; 5000; 65535 ]
  in
  print "valid=%b invalid=%b"
    (List.for_all Close_code.is_valid_wire valid_codes)
    (List.for_all (fun c -> not (Close_code.is_valid_wire c)) invalid_codes);
  print "close decode: empty=%b len1=%s badcode=%s badutf8=%s good=%b"
    (Frame.decode_close_payload "" = Ok None)
    (match Frame.decode_close_payload "\x03" with
    | Error e -> show_proto_err e
    | Ok _ -> "ok")
    (match Frame.decode_close_payload "\x03\xed" (* 1005 *) with
    | Error e -> show_proto_err e
    | Ok _ -> "ok")
    (match Frame.decode_close_payload "\x03\xe8\xff\xfe" with
    | Error e -> show_proto_err e
    | Ok _ -> "ok")
    (Frame.decode_close_payload "\x03\xe8bye" = Ok (Some (1000, "bye")));
  print
    "encode_close guards: reason_no_code=%b bad_code=%b too_long=%b bad_utf8=%b"
    (raises_invalid (fun () -> Frame.encode_close ~reason:"x" ~mask:None ()))
    (raises_invalid (fun () -> Frame.encode_close ~code:1005 ~mask:None ()))
    (raises_invalid (fun () ->
         Frame.encode_close ~code:1000 ~reason:(String.make 124 'a') ~mask:None
           ()))
    (raises_invalid (fun () ->
         Frame.encode_close ~code:1000 ~reason:"\xff" ~mask:None ()));

  (* 3. Frame codec & incremental parser *)
  print "== frame codec & parser";
  let mask = Some "\x37\xfa\x21\x3d" in
  let lengths = [ 0; 1; 125; 126; 127; 65535; 65536; 70000 ] in
  let roundtrip_ok =
    List.for_all
      (fun n ->
        let payload = String.init n (fun i -> Char.chr (i mod 251)) in
        let f = { Frame.fin = true; opcode = Binary; payload } in
        let w_srv = Frame.encode ~mask:None f in
        let w_cli = Frame.encode ~mask f in
        let ok1 =
          parse_all ~mode:`Client ~chunk_size:13 w_srv = Ok [ f ]
          && parse_all_bigstring ~mode:`Client ~chunk_size:7 w_srv = Ok [ f ]
        in
        let ok2 =
          parse_all ~mode:`Server ~chunk_size:13 w_cli = Ok [ f ]
          && parse_all_bigstring ~mode:`Server ~chunk_size:7 w_cli = Ok [ f ]
        in
        ok1 && ok2)
      lengths
  in
  print "boundary roundtrips (0..70000, masked+unmasked): %b" roundtrip_ok;
  (* Byte-by-byte masked & coalesced frames *)
  let f1 = { Frame.fin = true; opcode = Text; payload = "hello" } in
  let f2 = { Frame.fin = true; opcode = Ping; payload = "p" } in
  let f3 = { Frame.fin = true; opcode = Binary; payload = "\x00\xff\x7f" } in
  let coalesced =
    Frame.encode ~mask f1 ^ Frame.encode ~mask f2 ^ Frame.encode ~mask f3
  in
  print "byte-by-byte coalesced: %b"
    (parse_all ~mode:`Server ~chunk_size:1 coalesced = Ok [ f1; f2; f3 ]
    && parse_all_bigstring ~mode:`Server ~chunk_size:2 coalesced
       = Ok [ f1; f2; f3 ]);
  (* Protocol violations *)
  let check_err name mode ?max_data_len raw =
    match parse_all ?max_data_len ~mode ~chunk_size:1 raw with
    | Ok _ -> print "  %s: UNEXPECTED OK" name
    | Error e -> print "  %s: %s" name (show_proto_err e)
  in
  check_err "rsv1" `Client "\xc1\x00";
  check_err "rsv2" `Client "\xa1\x00";
  check_err "rsv3" `Client "\x91\x00";
  check_err "reserved_op3" `Client "\x83\x00";
  check_err "reserved_opB" `Client "\x8b\x00";
  check_err "server_unmasked" `Server "\x81\x00";
  check_err "client_masked" `Client "\x81\x80\x01\x02\x03\x04";
  check_err "frag_ping" `Client "\x09\x00";
  check_err "big_ping" `Client "\x89\x7e\x00\x7e";
  check_err "msb64" `Client "\x82\x7f\x80\x00\x00\x00\x00\x00\x00\x00";
  check_err "huge64_before_alloc" `Client ~max_data_len:1024
    "\x82\x7f\x7f\xff\xff\xff\xff\xff\xff\xff";
  check_err "over_cap_16bit" `Client ~max_data_len:200 "\x82\x7e\x01\x00";
  check_err "over_cap_7bit" `Client ~max_data_len:10 "\x82\x0b";
  (* A header that declares 16 MiB, and no payload: the parser must not
     take the 16 MiB before they come. *)
  let allocated header =
    let p = Frame.Parser.create ~mode:`Server in
    let before = Gc.allocated_bytes () in
    let _, ev =
      Frame.Parser.step_string p header ~off:0 ~len:(String.length header)
    in
    assert (ev = `Need_input);
    Gc.allocated_bytes () -. before
  in
  let mib = 1024. *. 1024. in
  print "16 MiB declared, allocated under 1 MiB: %b"
    (allocated "\x82\xff\x00\x00\x00\x00\x01\x00\x00\x00\x01\x02\x03\x04" < mib);
  (* And the payload still comes whole, in pieces of all sizes. *)
  let big = String.init 300_000 (fun i -> Char.chr (i * 7 mod 256)) in
  let fbig = { Frame.fin = true; opcode = Binary; payload = big } in
  print "large payload in pieces: %b"
    (List.for_all
       (fun chunk_size ->
         parse_all ~mode:`Server ~chunk_size (Frame.encode ~mask fbig)
         = Ok [ fbig ])
       [ 1000; 65535; 65536; 70000; 300_014 ]);

  (* 4. End-to-end client <-> server (cleartext & TLS) *)
  let run_echo_e2e label ~https =
    print "== e2e %s" label;
    Vrun.reset ();
    let tls_srv =
      if https then
        Some
          (Result.get_ok
             (Tls.Config.server
                ~certificates:(`Single ([ Certs.cert ], Certs.key))
                ~alpn_protocols:[ "http/1.1" ] ()))
      else None
    in
    let tls_cli =
      if https then
        C.Ocaml_tls
          (X509.Authenticator.chain_of_trust
             ~time:(fun () -> Some (Ptime_clock.now ()))
             [ Certs.ca ])
      else C.No_tls
    in
    let scheme = if https then "wss" else "ws" in
    let server_seen_proto = ref None in
    let server_seen_close = ref (None, None) in
    let handler req =
      return
        (Ws_server.upgrade
           ~headers:[ ("X-Server", "navette-ws") ]
           ~select_protocol:(fun ps ->
             if List.mem "superchat" ps then Some "superchat" else None)
           req
           (fun ws ->
             server_seen_proto := Ws_server.protocol ws;
             let rec loop () =
               let* r = Ws_server.receive ws in
               match r with
               | Ok (Some (Text s)) ->
                   let* _ = Ws_server.send_text ws ("echo:" ^ s) in
                   loop ()
               | Ok (Some (Binary b)) ->
                   let* _ = Ws_server.send_binary ws b in
                   loop ()
               | Ok None ->
                   server_seen_close :=
                     (Ws_server.close_code ws, Ws_server.close_reason ws);
                   return ()
               | Error e ->
                   print "  server err: %s" (Ws_server.error_to_string e);
                   return ()
             in
             loop ()))
    in
    let srv = S.create ?tls:tls_srv () handler in
    (Vrun.hosts :=
       fun _ ->
         Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve srv sock)));
    Vrun.run (fun () ->
        let client =
          Client.create ~tls:tls_cli
            ~config:{ C.default_config with cleartext = C.Cleartext_anywhere }
            ()
        in
        let pongs = ref [] in
        let* r =
          Ws_client.connect client
            ~headers:[ ("Authorization", "Bearer tok") ]
            ~protocols:[ "chat"; "superchat" ]
            ~on_pong:(fun p -> pongs := p :: !pongs)
            ~rng:(deterministic_rng 42)
            (scheme ^ "://example.test/chat?room=1")
        in
        (match r with
          | Error e ->
              print "  connect err: %s" (Ws_client.error_to_string e);
              return ()
          | Ok (`Rejected resp) ->
              print "  unexpected reject %d" resp.status;
              Client.Body.abort resp.body;
              return ()
          | Ok (`Connected ws) ->
              print "  connected proto=%s x-server=%s"
                (Option.value (Ws_client.protocol ws) ~default:"none")
                (Option.value
                   (Navette_kit.Headers.get (Ws_client.headers ws) "x-server")
                   ~default:"none");
              let* _ = Ws_client.send_text ws "hello \xF0\x9F\x98\x80" in
              let* m1 = Ws_client.receive ws in
              let* _ = Ws_client.send_text ws "" in
              let* m2 = Ws_client.receive ws in
              let big = String.init 70_000 (fun i -> Char.chr (i mod 256)) in
              let* _ = Ws_client.send_binary ws big in
              let* m3 = Ws_client.receive ws in
              let* _ = Ws_client.ping ~payload:"keepalive" ws in
              let* _ = Ws_client.send_text ws "after-ping" in
              let* m4 = Ws_client.receive ws in
              (* Invalid UTF-8 on send is rejected locally *)
              let* bad_send = Ws_client.send_text ws "\xff\xfe" in
              print "  m1=%b m2=%b m3_len=%b m4=%b pongs=%s bad_send=%s"
                (m1 = Ok (Some (Text "echo:hello \xF0\x9F\x98\x80")))
                (m2 = Ok (Some (Text "echo:")))
                (m3 = Ok (Some (Binary big)))
                (m4 = Ok (Some (Text "echo:after-ping")))
                (String.concat "," !pongs)
                (match bad_send with
                | Error `Invalid_utf8 -> "invalid_utf8"
                | _ -> "other");
              (* Graceful close handshake via send_close + receive *)
              let* _ = Ws_client.send_close ~code:1000 ~reason:"done" ws in
              let* after_close_send = Ws_client.send_text ws "nope" in
              let* m5 = Ws_client.receive ws in
              let* m6 = Ws_client.receive ws in
              let* c2 = Ws_client.close ws in
              print "  after_close_send=%s eof=%b again=%b close2=%b code=%s"
                (match after_close_send with
                | Error `Closed -> "closed"
                | _ -> "other")
                (m5 = Ok None) (m6 = Ok None) (c2 = Ok ())
                (match Ws_client.close_code ws with
                | Some c -> string_of_int c
                | None -> "none");
              return ())
        |> fun io ->
        let* () = io in
        Client.close client;
        S.close srv;
        return ());
    print "  server proto=%s close=(%s,%s)"
      (Option.value !server_seen_proto ~default:"none")
      (match fst !server_seen_close with
      | Some c -> string_of_int c
      | None -> "none")
      (Option.value (snd !server_seen_close) ~default:"none");
    check_vrun_clean label
  in
  run_echo_e2e "ws cleartext" ~https:false;
  run_echo_e2e "wss tls" ~https:true;

  (* 5. Httpd_router integration: Bearer auth 401 refusal + room param + compress middleware *)
  print "== httpd-router integration";
  Vrun.reset ();
  let routes =
    [
      App.get "/ws/:room" (fun ctx ->
          let room = Option.value (App.Req.param ctx "room") ~default:"" in
          return
            (Ws_server.upgrade (App.Req.raw ctx) (fun ws ->
                 let* _ = Ws_server.send_text ws ("joined:" ^ room) in
                 let* _ = Ws_server.close ~code:1000 ~reason:"bye" ws in
                 return ())));
    ]
  in
  let handler =
    App.to_handler routes
    |> App.Middleware.bearer_auth
         ~is_secure:(fun _ -> true)
         ~realm:"ws"
         ~check:(fun tok ->
           return (Navette_kit.Auth.constant_time_equal tok "secret"))
    |> App.Middleware.compress ?level:None
  in
  let srv = S.create () handler in
  (Vrun.hosts :=
     fun _ -> Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve srv sock)));
  Vrun.run (fun () ->
      let client =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with cleartext = C.Cleartext_anywhere }
          ()
      in
      (* Unauthorized -> Rejected 401 with readable body *)
      let* r1 =
        Ws_client.connect client
          ~headers:[ ("Authorization", "Bearer wrong") ]
          "ws://r.test/ws/lobby"
      in
      let* () =
        match r1 with
        | Ok (`Rejected resp) -> (
            let* body = Client.Body.to_string resp.body in
            match body with
            | Ok b ->
                print "  unauth: status=%d body_nonempty=%b" resp.status
                  (b <> "");
                return ()
            | Error e ->
                print "  body err: %s" (C.error_to_string e);
                return ())
        | _ ->
            print "  unauth: unexpected";
            return ()
      in
      (* Authorized -> Connected *)
      let* r2 =
        Ws_client.connect client
          ~headers:[ ("Authorization", "Bearer secret") ]
          "ws://r.test/ws/lobby"
      in
      let* () =
        match r2 with
        | Ok (`Connected ws) ->
            let* m1 = Ws_client.receive ws in
            let* m2 = Ws_client.receive ws in
            print "  auth: msg=%s eof=%b code=%s reason=%s"
              (match m1 with Ok (Some m) -> show_msg m | _ -> "err")
              (m2 = Ok None)
              (match Ws_client.close_code ws with
              | Some c -> string_of_int c
              | None -> "none")
              (Option.value (Ws_client.close_reason ws) ~default:"none");
            return ()
        | _ ->
            print "  auth: unexpected";
            return ()
      in
      Client.close client;
      S.close srv;
      return ());
  check_vrun_clean "router";

  (* 6. Server handshake validation rejections *)
  print "== server handshake rejections";
  Vrun.reset ();
  let srv =
    S.create () (fun req -> return (Ws_server.upgrade req (fun _ -> return ())))
  in
  (Vrun.hosts :=
     fun _ -> Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve srv sock)));
  Vrun.run (fun () ->
      let client =
        Client.create ~tls:C.No_tls
          ~config:
            {
              C.default_config with
              protocols = [ `Http1 ];
              cleartext = C.Cleartext_anywhere;
            }
          ()
      in
      let check_req label meth headers body =
        let* r = Client.send client ~headers ~body meth "http://s.test/ws" in
        match r with
        | Ok resp ->
            let* _ = Client.Body.to_string resp.body in
            print "  %s: %d ver=%s" label resp.status
              (Option.value
                 (Navette_kit.Headers.get resp.headers "sec-websocket-version")
                 ~default:"-");
            return ()
        | Error e ->
            print "  %s: err %s" label (C.error_to_string e);
            return ()
      in
      let* () = check_req "post" `POST [] Empty in
      let* () = check_req "no_upgrade" `GET [] Empty in
      let* () =
        check_req "bad_version" `GET
          [
            ("Upgrade", "websocket");
            ("Connection", "Upgrade");
            ("Sec-WebSocket-Version", "8");
            ("Sec-WebSocket-Key", rfc_key);
          ]
          Empty
      in
      let* () =
        check_req "bad_key" `GET
          [
            ("Upgrade", "websocket");
            ("Connection", "Upgrade");
            ("Sec-WebSocket-Version", "13");
            ("Sec-WebSocket-Key", "not-a-valid-key");
          ]
          Empty
      in
      let* () =
        check_req "dup_proto" `GET
          [
            ("Upgrade", "websocket");
            ("Connection", "Upgrade");
            ("Sec-WebSocket-Version", "13");
            ("Sec-WebSocket-Key", rfc_key);
            ("Sec-WebSocket-Protocol", "a, a");
          ]
          Empty
      in
      let* () =
        check_req "with_body" `GET
          [
            ("Upgrade", "websocket");
            ("Connection", "Upgrade");
            ("Sec-WebSocket-Version", "13");
            ("Sec-WebSocket-Key", rfc_key);
          ]
          (String "hello")
      in
      Client.close client;
      S.close srv;
      return ());
  check_vrun_clean "server_rejects";

  (* 7. Client handshake rejections against scripted server *)
  print "== client handshake rejections";
  let run_client_hs_reject label ?(protocols = []) response =
    Vrun.reset ();
    raw_scripted_server ~response ();
    Vrun.run (fun () ->
        let client =
          Client.create ~tls:C.No_tls
            ~config:{ C.default_config with cleartext = C.Cleartext_anywhere }
            ()
        in
        let* r = Ws_client.connect client ~protocols "ws://h.test/ws" in
        (match r with
        | Error (`Handshake m) -> print "  %s: handshake(%s)" label m
        | Error e -> print "  %s: other(%s)" label (Ws_client.error_to_string e)
        | Ok _ -> print "  %s: UNEXPECTED OK" label);
        Client.close client;
        return ());
    check_vrun_clean label
  in
  run_client_hs_reject "bad_accept" (fun _ ->
      "HTTP/1.1 101 Switching Protocols\r\n\
       Upgrade: websocket\r\n\
       Connection: Upgrade\r\n\
       Sec-WebSocket-Accept: wrong\r\n\
       \r\n");
  run_client_hs_reject "missing_accept" (fun _ ->
      "HTTP/1.1 101 Switching Protocols\r\n\
       Upgrade: websocket\r\n\
       Connection: Upgrade\r\n\
       \r\n");
  run_client_hs_reject "unexpected_ext" (fun key ->
      ok_101 ~extra:"Sec-WebSocket-Extensions: permessage-deflate\r\n" key);
  run_client_hs_reject "unoffered_proto" ~protocols:[ "a" ] (fun key ->
      ok_101 ~extra:"Sec-WebSocket-Protocol: b\r\n" key);
  run_client_hs_reject "proto_when_none_offered" (fun key ->
      ok_101 ~extra:"Sec-WebSocket-Protocol: a\r\n" key);

  (* 8. Fragmented UTF-8 across boundary + interleaved Ping + coalesced frames *)
  print "== fragmentation, interleaved ping, coalesced frames";
  Vrun.reset ();
  let client_frames = ref [] in
  let srv_parser = Frame.Parser.create ~mode:`Server in
  let on_client_data data =
    let rec drain off rem =
      if rem > 0 then
        let c, ev = Frame.Parser.step_string srv_parser data ~off ~len:rem in
        match ev with
        | `Frame f ->
            client_frames := f :: !client_frames;
            drain (off + c) (rem - c)
        | `Need_input | `Error _ -> ()
    in
    drain 0 (String.length data)
  in
  (* Emoji U+1F600 = F0 9F 98 80 split right in half across fragments, with Ping between! *)
  let wire =
    Frame.encode ~mask:None
      { fin = false; opcode = Text; payload = "hi \xF0\x9F" }
    ^ Frame.encode ~mask:None { fin = true; opcode = Ping; payload = "p1" }
    ^ Frame.encode ~mask:None
        { fin = true; opcode = Continuation; payload = "\x98\x80!" }
    ^ Frame.encode ~mask:None { fin = true; opcode = Text; payload = "second" }
    ^ Frame.encode_close ~code:1001 ~reason:"going" ~mask:None ()
  in
  raw_scripted_server ~response:ok_101 ~after:wire ~on_client_data ();
  Vrun.run (fun () ->
      let client =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with cleartext = C.Cleartext_anywhere }
          ()
      in
      let* r = Ws_client.connect client "ws://f.test/ws" in
      let* () =
        match r with
        | Ok (`Connected ws) ->
            let* m1 = Ws_client.receive ws in
            let* m2 = Ws_client.receive ws in
            let* m3 = Ws_client.receive ws in
            print "  m1=%b m2=%b m3=%b code=%s reason=%s"
              (m1 = Ok (Some (Text "hi \xF0\x9F\x98\x80!")))
              (m2 = Ok (Some (Text "second")))
              (m3 = Ok None)
              (match Ws_client.close_code ws with
              | Some c -> string_of_int c
              | None -> "none")
              (Option.value (Ws_client.close_reason ws) ~default:"none");
            return ()
        | _ ->
            print "  unexpected";
            return ()
      in
      Client.close client;
      return ());
  check_vrun_clean "fragmentation";
  let got =
    List.rev !client_frames
    |> List.map (fun (f : Frame.t) ->
        Printf.sprintf "%s(%d)"
          (Frame.opcode_to_string f.opcode)
          (String.length f.payload))
  in
  print "  client sent back: %s" (String.concat "," got);

  (* 9. Abrupt EOF without Close frame (both clean TCP FIN and broken socket) *)
  print "== abrupt EOF";
  Vrun.reset ();
  let srv =
    S.create () (fun req ->
        return
          (Ws_server.upgrade req (fun ws ->
               let* _ = Ws_server.send_text ws "last-event" in
               (* Drop the connection without a WebSocket Close frame -> TCP
                  FIN *)
               Ws_server.abort ws;
               return ())))
  in
  (Vrun.hosts :=
     fun _ -> Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve srv sock)));
  Vrun.run (fun () ->
      let client =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with cleartext = C.Cleartext_anywhere }
          ()
      in
      let* r = Ws_client.connect client "ws://eof.test/ws" in
      let* () =
        match r with
        | Ok (`Connected ws) ->
            let* m1 = Ws_client.receive ws in
            let* r1 = Ws_client.receive ws in
            let* s1 = Ws_client.send_text ws "x" in
            let* c1 = Ws_client.close ws in
            let* r2 = Ws_client.receive ws in
            print "  fin: m1=%b recv=%s send=%s close=%b recv_after_close=%b"
              (m1 = Ok (Some (Text "last-event")))
              (match r1 with
              | Error `Closed -> "closed"
              | Error (`Http _) -> "http_err"
              | _ -> "other")
              (match s1 with Error `Closed -> "closed" | _ -> "other")
              (c1 = Ok ()) (r2 = Ok None);
            return ()
        | _ ->
            print "  fin: unexpected";
            return ()
      in
      Client.close client;
      S.close srv;
      return ());
  check_vrun_clean "abrupt_eof_fin";

  (* 9b. Empty Close frame (0-byte payload) & auto_pong=false *)
  print "== empty close & auto_pong=false";
  Vrun.reset ();
  let client_frames2 = ref [] in
  let srv_parser2 = Frame.Parser.create ~mode:`Server in
  let on_client_data2 data =
    let rec drain off rem =
      if rem > 0 then
        let c, ev = Frame.Parser.step_string srv_parser2 data ~off ~len:rem in
        match ev with
        | `Frame f ->
            client_frames2 := f :: !client_frames2;
            drain (off + c) (rem - c)
        | `Need_input | `Error _ -> ()
    in
    drain 0 (String.length data)
  in
  let wire2 =
    Frame.encode ~mask:None { fin = true; opcode = Ping; payload = "nopong" }
    ^ Frame.encode_close ~mask:None ()
  in
  raw_scripted_server ~response:ok_101 ~after:wire2
    ~on_client_data:on_client_data2 ();
  Vrun.run (fun () ->
      let client =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with cleartext = C.Cleartext_anywhere }
          ()
      in
      let* r =
        Ws_client.connect client
          ~config:{ Navette_ws.default_config with auto_pong = false }
          "ws://np.test/ws"
      in
      let* () =
        match r with
        | Ok (`Connected ws) ->
            let* m = Ws_client.receive ws in
            print "  eof=%b code=%b reason=%b" (m = Ok None)
              (Ws_client.close_code ws = None)
              (Ws_client.close_reason ws = None);
            return ()
        | _ ->
            print "  unexpected";
            return ()
      in
      Client.close client;
      return ());
  check_vrun_clean "empty_close";
  print "  client echoed: %s"
    (String.concat ","
       (List.map
          (fun (f : Frame.t) ->
            Printf.sprintf "%s(%d)"
              (Frame.opcode_to_string f.opcode)
              (String.length f.payload))
          (List.rev !client_frames2)));

  (* 9c. Concurrent close unblocks pending receive cleanly *)
  print "== concurrent close while receiving";
  Vrun.reset ();
  let srv =
    S.create () (fun req ->
        return
          (Ws_server.upgrade req (fun ws ->
               let rec wait () =
                 let* r = Ws_server.receive ws in
                 match r with
                 | Ok (Some _) -> wait ()
                 | Ok None | Error _ -> return ()
               in
               wait ())))
  in
  (Vrun.hosts :=
     fun _ -> Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve srv sock)));
  Vrun.run (fun () ->
      let client =
        Client.create ~tls:C.No_tls
          ~config:{ C.default_config with cleartext = C.Cleartext_anywhere }
          ()
      in
      let* r = Ws_client.connect client "ws://cc.test/ws" in
      let* () =
        match r with
        | Ok (`Connected ws) ->
            let recv_result = ref None in
            Vrun.spawn () (fun () ->
                let* rr = Ws_client.receive ws in
                recv_result := Some rr;
                return ());
            let* () = Client.Io.sleep client 0.01 in
            let* cr = Ws_client.close ~code:1000 ~reason:"stop" ws in
            let* () = Client.Io.sleep client 0.01 in
            print "  close=%b recv_unblocked_none=%b" (cr = Ok ())
              (!recv_result = Some (Ok None));
            return ()
        | _ ->
            print "  unexpected";
            return ()
      in
      Client.close client;
      S.close srv;
      return ());
  check_vrun_clean "concurrent_close";

  (* 9d. HTTP/2 request rejected by Ws_server.upgrade with 426 *)
  print "== http2 upgrade rejection";
  Vrun.reset ();
  let srv =
    S.create () (fun req -> return (Ws_server.upgrade req (fun _ -> return ())))
  in
  (Vrun.hosts :=
     fun _ -> Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve srv sock)));
  Vrun.run (fun () ->
      let client =
        Client.create ~tls:C.No_tls
          ~config:
            {
              C.default_config with
              protocols = [ `Http2_cleartext ];
              cleartext = C.Cleartext_anywhere;
            }
          ()
      in
      let* r =
        Client.send client
          ~headers:
            [ ("Sec-WebSocket-Version", "13"); ("Sec-WebSocket-Key", rfc_key) ]
          `GET "http://h2.test/ws"
      in
      let* () =
        match r with
        | Ok resp ->
            let* _ = Client.Body.to_string resp.body in
            print "  h2 status=%d" resp.status;
            return ()
        | Error e ->
            print "  h2 err=%s" (C.error_to_string e);
            return ()
      in
      Client.close client;
      S.close srv;
      return ());
  check_vrun_clean "h2_reject";

  (* 10. Peer protocol violations trigger Close 1007 / 1009 / 1002 *)
  print "== peer protocol violations";
  let run_peer_violation label ?(max_message = 1024) wire =
    Vrun.reset ();
    let sent_close_code = ref None in
    let srv_parser = Frame.Parser.create ~mode:`Server in
    let on_client_data data =
      let rec drain off rem =
        if rem > 0 then
          let c, ev = Frame.Parser.step_string srv_parser data ~off ~len:rem in
          match ev with
          | `Frame ({ opcode = Close; payload; _ } : Frame.t) -> (
              match Frame.decode_close_payload payload with
              | Ok (Some (code, _)) -> sent_close_code := Some code
              | _ -> ())
          | `Frame _ -> drain (off + c) (rem - c)
          | `Need_input | `Error _ -> ()
      in
      drain 0 (String.length data)
    in
    raw_scripted_server ~response:ok_101 ~after:wire ~on_client_data ();
    Vrun.run (fun () ->
        let client =
          Client.create ~tls:C.No_tls
            ~config:{ C.default_config with cleartext = C.Cleartext_anywhere }
            ()
        in
        let* r =
          Ws_client.connect client
            ~config:{ Navette_ws.default_config with max_message }
            "ws://v.test/ws"
        in
        let* () =
          match r with
          | Ok (`Connected ws) ->
              let* res = Ws_client.receive ws in
              let* again = Ws_client.receive ws in
              if again <> res then print "  %s: another result later" label;
              print "  %s: err=%s sent_close=%s" label
                (match res with
                | Error (`Protocol_error _) -> "protocol_error"
                | Error `Invalid_utf8 -> "invalid_utf8"
                | Error `Message_too_big -> "message_too_big"
                | Error e -> Ws_client.error_to_string e
                | Ok _ -> "UNEXPECTED OK")
                (match !sent_close_code with
                | Some c -> string_of_int c
                | None -> "none");
              return ()
          | _ ->
              print "  %s: connect failed" label;
              return ()
        in
        Client.close client;
        return ());
    check_vrun_clean label
  in
  run_peer_violation "invalid_utf8_text"
    (Frame.encode ~mask:None
       { fin = true; opcode = Text; payload = "\xff\xfe" });
  run_peer_violation "invalid_utf8_frag"
    (Frame.encode ~mask:None
       { fin = false; opcode = Text; payload = "\xF0\x9F" }
    ^ Frame.encode ~mask:None
        { fin = true; opcode = Continuation; payload = "ab" });
  run_peer_violation "frag_too_big" ~max_message:10
    (Frame.encode ~mask:None
       { fin = false; opcode = Binary; payload = "123456" }
    ^ Frame.encode ~mask:None
        { fin = true; opcode = Continuation; payload = "78901" });
  run_peer_violation "unexpected_continuation"
    (Frame.encode ~mask:None
       { fin = true; opcode = Continuation; payload = "x" });
  run_peer_violation "interleaved_data"
    (Frame.encode ~mask:None { fin = false; opcode = Text; payload = "a" }
    ^ Frame.encode ~mask:None { fin = true; opcode = Text; payload = "b" });
  run_peer_violation "bad_close_code_1005"
    (Frame.encode ~mask:None
       { fin = true; opcode = Close; payload = "\x03\xed" });
  run_peer_violation "close_len_1"
    (Frame.encode ~mask:None { fin = true; opcode = Close; payload = "\x03" });
  print "done"

let () =
  print "== origins";
  let check label origins headers =
    let headers =
      [
        ("Host", "ws.test:8080");
        ("Upgrade", "websocket");
        ("Connection", "Upgrade");
        ("Sec-WebSocket-Version", "13");
        ("Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ==");
      ]
      @ headers
    in
    let status = ref 0 in
    Vrun.reset ();
    let srv =
      S.create () (fun req ->
          let resp =
            Ws_server.upgrade ?origins { req with headers } (fun _ -> return ())
          in
          status := resp.status;
          return (S.response 200 Empty))
    in
    (Vrun.hosts :=
       fun _ ->
         Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve srv sock)));
    Vrun.run (fun () ->
        let client =
          Client.create ~tls:C.No_tls
            ~config:
              {
                C.default_config with
                protocols = [ `Http1 ];
                cleartext = C.Cleartext_anywhere;
              }
            ()
        in
        let* _ =
          Client.with_response client `GET "http://ws.test/" (fun _ ->
              ok (return ()))
        in
        Client.close client;
        return ());
    print "  %s: %d" label !status
  in
  let origin o = [ ("Origin", o) ] in
  check "none" None [];
  check "same host" None (origin "http://ws.test:8080");
  check "same host, https" None (origin "https://WS.test:8080");
  check "other port" None (origin "http://ws.test");
  check "other site" None (origin "https://evil.test");
  check "null" None (origin "null");
  check "two" None (origin "http://ws.test:8080" @ origin "https://evil.test");
  check "other site, any" (Some `Any) (origin "https://evil.test");
  let listed = Some (`List [ "https://app.test" ]) in
  check "listed" listed (origin "https://app.test");
  check "not listed" listed (origin "http://ws.test:8080")

(* The closing handshake's time limit, the keep-alive, and the end of a
   server's handler. *)

let new_client () =
  Client.create ~tls:C.No_tls
    ~config:{ C.default_config with cleartext = C.Cleartext_anywhere }
    ()

let serve srv =
  Vrun.hosts :=
    fun _ -> Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve srv sock))

let show_recv = function
  | Ok (Some m) -> show_msg m
  | Ok None -> "end"
  | Error e -> Ws_client.error_to_string e

let show_unit = function
  | Ok () -> "ok"
  | Error e -> Ws_client.error_to_string e

let show_code ws =
  match Ws_client.close_code ws with
  | Some c -> string_of_int c
  | None -> "none"

(* Connects to [url], and gives the connection to [f]. *)
let with_ws ?config ?on_pong url f =
  Vrun.run (fun () ->
      let client = new_client () in
      let* r = Ws_client.connect client ?config ?on_pong url in
      let* () =
        match r with
        | Ok (`Connected ws) -> f client ws
        | _ ->
            print "  connect failed";
            return ()
      in
      Client.close client;
      return ())

let rec receive_all ws =
  let* r = Ws_client.receive ws in
  match r with Ok (Some _) -> receive_all ws | _ -> return r

let forever () = Vrun.wait (fun _ -> ignore)

let () =
  print "== the end of a server's handler";
  let run label handler =
    Vrun.reset ();
    let errors = ref [] in
    let srv =
      S.create
        ~on_error:(fun _ e _ -> errors := Printexc.to_string e :: !errors)
        ()
        (fun req -> return (Ws_server.upgrade req handler))
    in
    serve srv;
    with_ws "ws://end.test/ws" (fun _ ws ->
        let* m = Ws_client.receive ws in
        let* e = receive_all ws in
        print "  %s: %s, then %s, code %s" label (show_recv m) (show_recv e)
          (show_code ws);
        return ());
    Vrun.settle ();
    print "  on_error: %s" (String.concat ", " !errors);
    S.close srv;
    check_vrun_clean label
  in
  run "returns" (fun ws ->
      let* _ = Ws_server.send_text ws "bye" in
      return ());
  run "raises" (fun ws ->
      let* _ = Ws_server.send_text ws "bye" in
      failwith "boom");
  run "closes" (fun ws ->
      let* _ = Ws_server.send_text ws "bye" in
      let* _ = Ws_server.close ~code:4000 ws in
      return ());
  (* A handler that returns waits for the client's Close, up to
     close_timeout. *)
  Vrun.reset ();
  let started = ref nan and ended = ref nan in
  let srv =
    S.create () (fun req ->
        return
          ( Ws_server.upgrade
              ~config:{ Navette_ws.default_config with close_timeout = 3. } req
              (fun _ ->
                started := Vrun.now ();
                return ())
          |> fun resp ->
            match resp.body with
            | Upgrade f ->
                {
                  resp with
                  body =
                    Upgrade
                      (fun u ->
                        let* () = f u in
                        ended := Vrun.now ();
                        return ());
                }
            | _ -> resp ))
  in
  serve srv;
  with_ws "ws://end.test/ws" (fun client _ ->
      (* The client does not read, so never answers the Close. *)
      let* () = Client.Io.sleep client 10. in
      print "  silent client: the handler's connection closed after %gs"
        (!ended -. !started);
      S.close srv;
      return ());
  check_vrun_clean "silent client"

let () =
  print "== close_timeout";
  (* A peer that takes everything and never answers a Close. *)
  let mute () =
    Vrun.reset ();
    raw_scripted_server ~response:ok_101 ()
  in
  mute ();
  with_ws "ws://mute.test/ws" (fun _ ws ->
      let t0 = Vrun.now () in
      let* r = Ws_client.send_close ws in
      let* m = Ws_client.receive ws in
      print "  send_close: %s, receive: %s after %gs" (show_unit r)
        (show_recv m)
        (Vrun.now () -. t0);
      return ());
  check_vrun_clean "send_close";
  (* A peer that hangs up, without a Close, after send_close. *)
  Vrun.reset ();
  raw_scripted_server ~response:ok_101
    ~on_client_data:(fun _ ->
      match !Vrun.sockets with s :: _ -> Server.close s.Vrun.server | [] -> ())
    ();
  with_ws "ws://mute.test/ws" (fun _ ws ->
      let* r = Ws_client.send_close ws in
      let* m = Ws_client.receive ws in
      print "  send_close, peer hangs up: %s, receive: %s, timers left: %d"
        (show_unit r) (show_recv m) (List.length !Vrun.timers);
      return ());
  check_vrun_clean "send_close, peer hangs up";
  mute ();
  with_ws "ws://mute.test/ws" (fun _ ws ->
      let t0 = Vrun.now () in
      let* r = Ws_client.close ws in
      print "  close: %s after %gs, socket closed: %b" (show_unit r)
        (Vrun.now () -. t0)
        (List.for_all (fun s -> s.Vrun.closed) !Vrun.sockets);
      return ());
  check_vrun_clean "close";
  mute ();
  with_ws ~config:{ Navette_ws.default_config with close_timeout = 1. }
    "ws://mute.test/ws" (fun client ws ->
      let t0 = Vrun.now () in
      let closed = ref None in
      Vrun.spawn () (fun () ->
          let* r = Ws_client.close ws in
          closed := Some (Vrun.now () -. t0, r);
          return ());
      let* () = Client.Io.sleep client 0.1 in
      (* While close waits for the peer's Close. *)
      let* m = Ws_client.receive ws in
      let* () = Client.Io.sleep client 5. in
      print "  close_timeout 1: receive meanwhile: %s; close: %s" (show_recv m)
        (match !closed with
        | Some (d, r) -> Printf.sprintf "%s after %gs" (show_unit r) d
        | None -> "still waiting");
      return ());
  check_vrun_clean "close 1s";
  (* The Close frame itself, behind a send that the server does not read:
     the review's case, where close must return even though the write that
     waits is never woken. *)
  Vrun.reset ();
  let srv =
    S.create () (fun req ->
        return (Ws_server.upgrade req (fun _ -> Vrun.bind (forever ()) return)))
  in
  serve srv;
  with_ws "ws://full.test/ws" (fun client ws ->
      let piece = String.make 16384 'x' in
      let sent = ref 0 in
      Vrun.spawn () (fun () ->
          let rec loop () =
            let* r = Ws_client.send_binary ws piece in
            match r with
            | Ok () ->
                incr sent;
                loop ()
            | Error _ -> return ()
          in
          loop ());
      let* () = Client.Io.sleep client 10. in
      let t0 = Vrun.now () in
      let* r = Ws_client.close ws in
      print "  client's close behind a full socket: %s after %gs (%b)"
        (show_unit r)
        (Vrun.now () -. t0)
        (!sent > 0);
      Ws_client.abort ws;
      S.close srv;
      return ());
  (* The same on the server, whose own write_timeout is 30 s. *)
  Vrun.reset ();
  let result = ref "" in
  let srv =
    S.create () (fun req ->
        return
          (Ws_server.upgrade req (fun ws ->
               let piece = String.make 16384 'x' in
               let rec loop n =
                 let* r =
                   Vrun.with_timeout () 10. (fun () ->
                       Ws_server.send_binary ws piece)
                 in
                 match r with `Ok (Ok ()) -> loop (n + 1) | _ -> return n
               in
               let* n = loop 0 in
               let t0 = Vrun.now () in
               let* r = Ws_server.close ws in
               result :=
                 Printf.sprintf "%s after %gs (%b)"
                   (match r with
                   | Ok () -> "ok"
                   | Error e -> Ws_server.error_to_string e)
                   (Vrun.now () -. t0)
                   (n > 0);
               return ())))
  in
  serve srv;
  with_ws "ws://full.test/ws" (fun client _ ->
      (* Never reads. *)
      let* () = Client.Io.sleep client 60. in
      print "  server's close behind a full socket: %s" !result;
      S.close srv;
      return ())

let () =
  print "== keep-alive";
  (* A server that answers pings: the connection stays. *)
  Vrun.reset ();
  let srv =
    S.create () (fun req ->
        return
          (Ws_server.upgrade req (fun ws ->
               let* _ = Ws_server.receive ws in
               return ())))
  in
  serve srv;
  let pongs = ref 0 in
  with_ws
    ~config:{ Navette_ws.default_config with ping_interval = Some 10. }
    ~on_pong:(fun _ -> incr pongs)
    "ws://ka.test/ws"
    (fun client ws ->
      let got = ref None in
      Vrun.spawn () (fun () ->
          let* r = Ws_client.receive ws in
          got := Some r;
          return ());
      let* () = Client.Io.sleep client 100. in
      print "  answered: after 100s, pongs %d, receive %s" !pongs
        (match !got with Some r -> show_recv r | None -> "waiting");
      let* _ = Ws_client.close ws in
      S.close srv;
      return ());
  check_vrun_clean "keep-alive answered";
  (* A peer that never answers, while a receive waits. *)
  Vrun.reset ();
  raw_scripted_server ~response:ok_101 ();
  with_ws
    ~config:
      {
        Navette_ws.default_config with
        ping_interval = Some 10.;
        ping_timeout = Some 5.;
      } "ws://ka.test/ws" (fun _ ws ->
      let t0 = Vrun.now () in
      let* r = Ws_client.receive ws in
      let* again = Ws_client.receive ws in
      let* s = Ws_client.send_text ws "x" in
      print "  unanswered: %s after %gs, then %s; send: %s" (show_recv r)
        (Vrun.now () -. t0)
        (show_recv again) (show_unit s);
      return ());
  check_vrun_clean "keep-alive unanswered";
  (* Nobody reads: the pings go, the connection stays. *)
  Vrun.reset ();
  let pings = ref 0 in
  let parser = Frame.Parser.create ~mode:`Server in
  raw_scripted_server ~response:ok_101
    ~on_client_data:(fun data ->
      let rec go off =
        if off < String.length data then (
          let c, ev =
            Frame.Parser.step_string parser data ~off
              ~len:(String.length data - off)
          in
          (match ev with `Frame { opcode = Ping; _ } -> incr pings | _ -> ());
          if c > 0 then go (off + c))
      in
      go 0)
    ();
  with_ws ~config:{ Navette_ws.default_config with ping_interval = Some 10. }
    "ws://ka.test/ws" (fun client ws ->
      let* () = Client.Io.sleep client 100. in
      let* s = Ws_client.send_text ws "still there" in
      print "  nobody reads: pings %d, send: %s" !pings (show_unit s);
      Ws_client.abort ws;
      return ());
  check_vrun_clean "keep-alive without reader";
  (* On the server, against a client that does not read. *)
  Vrun.reset ();
  let result = ref "" in
  let srv =
    S.create () (fun req ->
        return
          (Ws_server.upgrade
             ~config:{ Navette_ws.default_config with ping_interval = Some 10. }
             req (fun ws ->
               let t0 = Vrun.now () in
               let* r = Ws_server.receive ws in
               result :=
                 Printf.sprintf "%s after %gs"
                   (match r with
                   | Ok _ -> "ok"
                   | Error e -> Ws_server.error_to_string e)
                   (Vrun.now () -. t0);
               return ())))
  in
  serve srv;
  with_ws "ws://ka.test/ws" (fun client _ ->
      let* () = Client.Io.sleep client 60. in
      print "  server, client that does not read: %s" !result;
      S.close srv;
      return ());
  check_vrun_clean "server keep-alive"

(* What the peer sent is still read after an error: the socket of the client,
   the only one here, is [List.hd !Vrun.sockets]. *)
let () =
  print "== after an error";
  let socket () = List.hd !Vrun.sockets in
  (* One packet: [on_pong] raises for the Pong, the messages stay. *)
  Vrun.reset ();
  raw_scripted_server ~response:ok_101
    ~after:"\x8a\x01p\x81\x01x\x81\x01y\x88\x02\x03\xe8" ();
  with_ws
    ~on_pong:(fun _ -> failwith "on_pong")
    "ws://err.test/ws"
    (fun _ ws ->
      let receive () =
        Client.Io.catch
          (fun () -> Client.Io.map show_recv (Ws_client.receive ws))
          (fun e -> return (Printexc.to_string e))
      in
      let* a = receive () in
      let* b = receive () in
      let* c = receive () in
      let* d = receive () in
      print "  on_pong raises: %s, %s, %s, %s" a b c d;
      return ());
  check_vrun_clean "on_pong raises";
  (* The server refuses a message, says why, and closes: the write fails, and
     the reason comes with the next [receive]. *)
  let refused label ~after ~wait =
    Vrun.reset ();
    raw_scripted_server ~response:ok_101 ();
    with_ws "ws://err.test/ws" (fun client ws ->
        Vrun.break (socket ());
        let* s = Ws_client.send_text ws "too long" in
        let* s' = Ws_client.send_text ws "another" in
        let server = (socket ()).server in
        Server.send server after;
        let* () = if wait then Client.Io.sleep client 10. else return () in
        let t0 = Vrun.now () in
        let* r = Ws_client.receive ws in
        print "  %s: send %s, then %s; receive %s after %gs, code %s" label
          (show_unit s) (show_unit s') (show_recv r)
          (Vrun.now () -. t0)
          (show_code ws);
        return ());
    check_vrun_clean label
  in
  refused "a write fails, a Close is there" ~after:"\x88\x02\x03\xf1"
    ~wait:false;
  refused "a write fails, a Ping and a Close are there"
    ~after:"\x89\x00\x88\x02\x03\xf1" ~wait:false;
  refused "a write fails, nothing comes" ~after:"" ~wait:false;
  refused "a write fails, nobody reads for 10s" ~after:"" ~wait:true;
  (* The Close that answers the peer's cannot leave, and its [receive] is
     cancelled: the connection does not stay. *)
  let cancelled label bytes =
    Vrun.reset ();
    raw_scripted_server ~response:ok_101 ();
    with_ws "ws://err.test/ws" (fun client ws ->
        Vrun.stall (socket ());
        Server.send (socket ()).server bytes;
        let r = Ws_client.receive ws in
        let* () = Client.Io.sleep client 1. in
        r.Vrun.cancel ();
        let* () = Client.Io.sleep client 10. in
        print "  %s, cancelled: connections %d" label
          (Client.connections client);
        return ());
    check_vrun_clean label
  in
  cancelled "a Close to answer" "\x88\x02\x03\xe8";
  cancelled "an error to report" "\x83\x00"

(* [headers_timeout] covers the connection's opening, as [attempt_timeout] does
   not. *)
let () =
  print "== the limits of the opening";
  let connect label ?attempt_timeout ?headers_timeout () =
    Vrun.reset ();
    raw_scripted_server ~response:ok_101 ();
    let hosts = !Vrun.hosts in
    (Vrun.hosts :=
       fun h ->
         match hosts h with
         | Vrun.Serve server -> Vrun.Slow (1., server)
         | other -> other);
    Vrun.run (fun () ->
        let client = new_client () in
        let* r =
          Ws_client.connect client ?attempt_timeout ?headers_timeout
            "ws://slow.test/ws"
        in
        print "  %s: %s after %gs" label
          (match r with
          | Ok (`Connected ws) ->
              Ws_client.abort ws;
              "connected"
          | Ok (`Rejected _) -> "rejected"
          | Error e -> Ws_client.error_to_string e)
          (Vrun.now ());
        Client.close client;
        return ());
    check_vrun_clean label
  in
  connect "attempt_timeout" ~attempt_timeout:0.5 ();
  connect "headers_timeout" ~headers_timeout:0.5 ();
  connect "a longer headers_timeout" ~headers_timeout:1.5 ()

let () =
  print "== ws security & framing regressions";
  (* Same_host rejects plaintext http:// Origin when request is HTTPS. *)
  let check_origin ~https origin =
    Vrun.reset ();
    let srv =
      S.create
        ~config:
          {
            Httpd.Server.default_config with
            tls_proxy =
              (if https then Httpd.Server.Https_only
               else Httpd.Server.No_tls_proxy);
          }
        ()
        (fun req ->
          return
            (Ws_server.upgrade ~origins:`Same_host req (fun ws ->
                 let* _ = Ws_server.close ws in
                 return ())))
    in
    serve srv;
    let res = ref "" in
    Vrun.run (fun () ->
        let client = new_client () in
        let* r =
          Ws_client.connect client
            ~headers:[ ("Origin", origin) ]
            "ws://app.test/ws"
        in
        (match r with
        | Ok (`Connected ws) ->
            res := "connected";
            Ws_client.abort ws
        | Ok (`Rejected resp) ->
            res := Printf.sprintf "rejected %d" resp.status;
            Client.Body.abort resp.body
        | Error e -> res := Ws_client.error_to_string e);
        Client.close client;
        S.close srv;
        return ());
    check_vrun_clean ("origin " ^ origin);
    !res
  in
  print "same_host https http=%s https=%s; plain http=%s"
    (check_origin ~https:true "http://app.test")
    (check_origin ~https:true "https://app.test")
    (check_origin ~https:false "http://app.test");
  (* Client handshake rejects 101 missing Connection: Upgrade. *)
  Vrun.reset ();
  raw_scripted_server
    ~response:(fun key ->
      Printf.sprintf
        "HTTP/1.1 101 Switching Protocols\r\n\
         Upgrade: websocket\r\n\
         Sec-WebSocket-Accept: %s\r\n\
         \r\n"
        (Handshake.accept_key key))
    ();
  Vrun.run (fun () ->
      let client = new_client () in
      let* r = Ws_client.connect client "ws://bad.test/ws" in
      print "client handshake missing connection: %s"
        (match r with
        | Ok (`Connected ws) ->
            Ws_client.abort ws;
            "connected"
        | Ok (`Rejected resp) ->
            Client.Body.abort resp.body;
            "rejected"
        | Error e -> Ws_client.error_to_string e);
      Client.close client;
      return ());
  check_vrun_clean "missing connection header";
  (* Non-minimal 16-bit and 64-bit payload lengths rejected. *)
  let nonmin16 = "\x81\x7e\x00\x05hello" in
  let nonmin64 = "\x81\x7f\x00\x00\x00\x00\x00\x00\x00\x05hello" in
  print "non-minimal 16=%b 64=%b"
    (Result.is_error (parse_all ~mode:`Client ~chunk_size:64 nonmin16))
    (Result.is_error (parse_all ~mode:`Client ~chunk_size:64 nonmin64));
  (* Empty continuation frame flood rejected. *)
  Vrun.reset ();
  let flood =
    let b = Buffer.create 2100 in
    Buffer.add_string b "\x01\x00";
    for _ = 1 to 1025 do
      Buffer.add_string b "\x00\x00"
    done;
    Buffer.add_string b "\x80\x00";
    Buffer.contents b
  in
  raw_scripted_server ~response:ok_101 ~after:flood ();
  with_ws "ws://flood.test/ws" (fun _ ws ->
      let* r = Ws_client.receive ws in
      print "empty continuation flood: %s" (show_recv r);
      return ());
  check_vrun_clean "empty continuation flood"
