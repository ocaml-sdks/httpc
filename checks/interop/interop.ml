(* External interoperability checks for httpd using curl, openssl s_client,
   and (if installed) h2spec. Run with:

     dune exec checks/interop/interop.exe

   Starts real Httpd_eio_ssl servers (cleartext H1+h2c, TLS via ocaml-tls,
   TLS via OpenSSL) on loopback and drives them with external clients. *)

let failures = ref 0
let passed = ref 0

let check name cond detail =
  if cond then (
    incr passed;
    Printf.printf "  [OK]   %s\n%!" name)
  else (
    incr failures;
    Printf.printf "  [FAIL] %s: %s\n%!" name detail)

let has_substring ~sub s =
  let n = String.length s and m = String.length sub in
  let rec go i =
    if i + m > n then false
    else if String.sub s i m = sub then true
    else go (i + 1)
  in
  go 0

let has_ci_substring ~sub s =
  has_substring ~sub:(String.lowercase_ascii sub) (String.lowercase_ascii s)

let run_cmd ?(stdin_data = "") prog args =
  Eio_unix.run_in_systhread (fun () ->
      let in_r, in_w = Unix.pipe ~cloexec:true () in
      let out_r, out_w = Unix.pipe ~cloexec:true () in
      let err_r, err_w = Unix.pipe ~cloexec:true () in
      let pid =
        Unix.create_process prog (Array.of_list (prog :: args)) in_r out_w err_w
      in
      Unix.close in_r;
      Unix.close out_w;
      Unix.close err_w;
      let read_all fd =
        let ic = Unix.in_channel_of_descr fd in
        let buf = Buffer.create 4096 in
        let tmp = Bytes.create 4096 in
        let rec loop () =
          match input ic tmp 0 4096 with
          | 0 -> ()
          | n ->
              Buffer.add_subbytes buf tmp 0 n;
              loop ()
        in
        loop ();
        close_in_noerr ic;
        Buffer.contents buf
      in
      let t_in =
        Thread.create
          (fun () ->
            let oc = Unix.out_channel_of_descr in_w in
            (try
               output_string oc stdin_data;
               flush oc
             with _ -> ());
            close_out_noerr oc)
          ()
      in
      let err_res = ref "" in
      let t_err = Thread.create (fun () -> err_res := read_all err_r) () in
      let stdout = read_all out_r in
      Thread.join t_in;
      Thread.join t_err;
      let _, status = Unix.waitpid [] pid in
      let code =
        match status with
        | Unix.WEXITED c -> c
        | Unix.WSIGNALED s -> 128 + s
        | Unix.WSTOPPED s -> 128 + s
      in
      (code, stdout, !err_res))

let command_exists name =
  let code, _, _ =
    run_cmd "sh" [ "-c"; "command -v " ^ name ^ " >/dev/null" ]
  in
  code = 0

module Certs = struct
  let () = Mirage_crypto_rng_unix.use_default ()

  let dn cn =
    X509.Distinguished_name.
      [ Relative_distinguished_name.singleton (CN (Common_name.v cn)) ]

  let sign ~extensions key subject ~issuer_key ~issuer =
    let now = Ptime_clock.now () in
    let valid_from =
      Option.get (Ptime.sub_span now (Ptime.Span.of_int_s 3600))
    in
    let valid_until =
      Option.get (Ptime.add_span now (Ptime.Span.of_int_s 3600))
    in
    let csr = Result.get_ok (X509.Signing_request.create subject key) in
    Result.get_ok
      (X509.Signing_request.sign csr ~valid_from ~valid_until ~extensions
         issuer_key issuer)

  let ca, cert, key =
    let ca_key = X509.Private_key.generate `ED25519 in
    let ca_ext =
      X509.Extension.(
        add Basic_constraints
          (true, (true, None))
          (singleton Key_usage (true, [ `Key_cert_sign ])))
    in
    let ca =
      sign ~extensions:ca_ext ca_key (dn "Interop CA") ~issuer_key:ca_key
        ~issuer:(dn "Interop CA")
    in
    let leaf_key = X509.Private_key.generate `ED25519 in
    let leaf_ext =
      X509.Extension.(
        singleton Subject_alt_name
          ( false,
            X509.General_name.(
              add IP
                [ Ipaddr.V4.to_octets Ipaddr.V4.localhost ]
                (singleton DNS [ "localhost" ])) ))
    in
    let cert =
      sign ~extensions:leaf_ext leaf_key (dn "localhost") ~issuer_key:ca_key
        ~issuer:(X509.Certificate.subject ca)
    in
    (ca, cert, leaf_key)

  let ca_file =
    let f = Filename.temp_file "httpd_interop_ca" ".pem" in
    at_exit (fun () -> try Sys.remove f with _ -> ());
    Out_channel.with_open_bin f (fun oc ->
        output_string oc (X509.Certificate.encode_pem ca));
    f

  let ocaml_tls_server =
    Result.get_ok
      (Tls.Config.server
         ~certificates:(`Single ([ cert ], key))
         ~alpn_protocols:[ "h2"; "http/1.1" ] ())
end

let compressible_payload =
  let b = Buffer.create 4096 in
  for i = 0 to 127 do
    Buffer.add_string b
      (Printf.sprintf "line-%03d: hello compressible world!\n" i)
  done;
  Buffer.contents b

let stream_payload =
  String.concat ""
    (List.init 64 (fun i ->
         Printf.sprintf "chunk-%02d:%s\n" i (String.make 1500 'z')))

let big_payload = String.make (1024 * 1024) 'M'

let make_handler () =
  let base (req : Httpd_eio_ssl.request) =
    match (req.meth, req.target) with
    | (`GET | `HEAD), "/hello" ->
        Httpd_eio_ssl.response 200 (String "hello interop")
    | `GET, "/big" -> Httpd_eio_ssl.response 200 (String big_payload)
    | (`GET | `HEAD), "/compress" ->
        Httpd_eio_ssl.response
          ~headers:[ ("content-type", "text/plain"); ("etag", "\"v1\"") ]
          200 (String compressible_payload)
    | `GET, "/compress-stream" ->
        let off = ref 0 in
        let total = String.length stream_payload in
        let next () =
          if !off >= total then None
          else
            let len = min 4096 (total - !off) in
            let s = String.sub stream_payload !off len in
            off := !off + len;
            Some s
        in
        Httpd_eio_ssl.response 200 (Stream { length = None; next })
    | `GET, "/compress-small" -> Httpd_eio_ssl.response 200 (String "tiny")
    | `GET, "/no-transform" ->
        Httpd_eio_ssl.response
          ~headers:[ ("cache-control", "no-transform") ]
          200 (String compressible_payload)
    | `GET, "/trailers" ->
        Httpd_eio_ssl.response
          ~headers:[ ("trailer", "Grpc-Status, X-Digest") ]
          ~trailers:(fun () ->
            [ ("Grpc-Status", "0"); ("X-Digest", "sha256=ok") ])
          200 (String "body-with-trailers")
    | `GET, "/trailers-stream" ->
        let chunks = ref [ "part1-"; "part2" ] in
        let next () =
          match !chunks with
          | [] -> None
          | x :: rest ->
              chunks := rest;
              Some x
        in
        Httpd_eio_ssl.response
          ~headers:[ ("trailer", "X-Stream-Trailer") ]
          ~trailers:(fun () -> [ ("X-Stream-Trailer", "done") ])
          200
          (Stream { length = None; next })
    | `POST, "/echo" -> (
        match Httpd_eio_ssl.Body.to_string req.body with
        | Ok body -> Httpd_eio_ssl.response 200 (String body)
        | Error _ -> Httpd_eio_ssl.response 400 (String "body error"))
    | `POST, "/reject-413" ->
        (* Respond without reading body: verifies Expect: 100-continue reject *)
        Httpd_eio_ssl.response 413 (String "too large")
    | _ -> Httpd_eio_ssl.response 404 (String "not found")
  in
  Httpd_eio_ssl.compress base

let run_curl_suite ~label ~scheme ~port ~extra_args ~expect_ver ~is_h2 =
  Printf.printf "\n== %s (port %d) ==\n%!" label port;
  let url path = Printf.sprintf "%s://127.0.0.1:%d%s" scheme port path in
  let curl args =
    run_cmd "curl" ("-sS" :: "--max-time" :: "10" :: (extra_args @ args))
  in
  (* 1. Simple GET + HTTP version *)
  let c, out, err =
    curl [ "-w"; "\n%{http_code} %{http_version}"; url "/hello" ]
  in
  let expected = Printf.sprintf "hello interop\n200 %s" expect_ver in
  check (label ^ ": GET /hello")
    (c = 0 && out = expected)
    (Printf.sprintf "rc=%d out=%S err=%S" c out err);

  (* 2. HEAD *)
  let c, out, err = curl [ "-I"; url "/hello" ] in
  check (label ^ ": HEAD /hello")
    (c = 0 && has_ci_substring ~sub:"content-length: 13" out)
    (Printf.sprintf "rc=%d out=%S err=%S" c out err);

  (* 3. Keep-alive / connection reuse *)
  let c, out, err =
    curl
      [
        "-w";
        "%{num_connects},";
        "-o";
        "/dev/null";
        url "/hello";
        "-o";
        "/dev/null";
        url "/hello";
      ]
  in
  check
    (label ^ ": connection reuse (2 requests, 1 connect)")
    (c = 0 && out = "1,0,")
    (Printf.sprintf "rc=%d out=%S err=%S" c out err);

  (* 4. POST fixed echo & 256 KiB upload *)
  let payload = String.make (256 * 1024) 'P' in
  let tmp_up = Filename.temp_file "interop_up" ".bin" in
  Out_channel.with_open_bin tmp_up (fun oc -> output_string oc payload);
  let c, out, err =
    curl [ "-X"; "POST"; "--data-binary"; "@" ^ tmp_up; url "/echo" ]
  in
  Sys.remove tmp_up;
  check
    (label ^ ": POST 256 KiB upload echo")
    (c = 0 && String.length out = String.length payload && out = payload)
    (Printf.sprintf "rc=%d len=%d err=%S" c (String.length out) err);

  (* 5. Chunked POST upload (HTTP/1.1) or streaming POST (HTTP/2) *)
  let c, out, err =
    let hdr = if is_h2 then [] else [ "-H"; "Transfer-Encoding: chunked" ] in
    run_cmd ~stdin_data:"chunked-upload-body" "curl"
      (("-sS" :: "--max-time" :: "10" :: extra_args)
      @ hdr
      @ [ "-X"; "POST"; "-T"; "-"; url "/echo" ])
  in
  check
    (label ^ ": streaming/chunked upload")
    (c = 0 && out = "chunked-upload-body")
    (Printf.sprintf "rc=%d out=%S err=%S" c out err);

  (* 6. Expect: 100-continue accept and reject *)
  let c, out, err =
    curl
      [
        "-H";
        "Expect: 100-continue";
        "-X";
        "POST";
        "-d";
        "after-100";
        url "/echo";
      ]
  in
  check
    (label ^ ": Expect: 100-continue accept")
    (c = 0 && out = "after-100")
    (Printf.sprintf "rc=%d out=%S err=%S" c out err);

  let c, out, err =
    curl
      [
        "-H";
        "Expect: 100-continue";
        "-X";
        "POST";
        "-d";
        "rejected-body";
        "-w";
        " %{http_code}";
        url "/reject-413";
      ]
  in
  check
    (label ^ ": Expect: 100-continue early 413")
    (c = 0 && out = "too large 413")
    (Printf.sprintf "rc=%d out=%S err=%S" c out err);

  (* 7. Response trailers (String and Stream) *)
  let hdr_file = Filename.temp_file "interop_hdr" ".txt" in
  let c, out, err = curl [ "-D"; hdr_file; url "/trailers" ] in
  let hdrs = In_channel.with_open_bin hdr_file In_channel.input_all in
  Sys.remove hdr_file;
  check
    (label ^ ": GET /trailers (String + trailers)")
    (c = 0 && out = "body-with-trailers"
    && has_ci_substring ~sub:"grpc-status: 0" hdrs
    && has_ci_substring ~sub:"x-digest: sha256=ok" hdrs)
    (Printf.sprintf "rc=%d out=%S hdrs=%S err=%S" c out hdrs err);

  let hdr_file = Filename.temp_file "interop_hdr" ".txt" in
  let c, out, err = curl [ "-D"; hdr_file; url "/trailers-stream" ] in
  let hdrs = In_channel.with_open_bin hdr_file In_channel.input_all in
  Sys.remove hdr_file;
  check
    (label ^ ": GET /trailers-stream (Stream + trailers)")
    (c = 0 && out = "part1-part2"
    && has_ci_substring ~sub:"x-stream-trailer: done" hdrs)
    (Printf.sprintf "rc=%d out=%S hdrs=%S err=%S" c out hdrs err);

  (* 8. Response compression: gzip, deflate, stream, exclusions *)
  let hdr_file = Filename.temp_file "interop_hdr" ".txt" in
  let c, out, err = curl [ "--compressed"; "-D"; hdr_file; url "/compress" ] in
  let hdrs = In_channel.with_open_bin hdr_file In_channel.input_all in
  Sys.remove hdr_file;
  check
    (label ^ ": gzip compression + Vary + weak ETag")
    (c = 0 && out = compressible_payload
    && has_ci_substring ~sub:"content-encoding: gzip" hdrs
    && has_ci_substring ~sub:"vary: accept-encoding" hdrs
    && has_ci_substring ~sub:"etag: w/\"v1\"" hdrs)
    (Printf.sprintf "rc=%d len=%d hdrs=%S err=%S" c (String.length out) hdrs err);

  let hdr_file = Filename.temp_file "interop_hdr" ".txt" in
  let c, out, err =
    curl
      [
        "--compressed";
        "-H";
        "Accept-Encoding: deflate";
        "-D";
        hdr_file;
        url "/compress";
      ]
  in
  let hdrs = In_channel.with_open_bin hdr_file In_channel.input_all in
  Sys.remove hdr_file;
  check
    (label ^ ": deflate compression")
    (c = 0 && out = compressible_payload
    && has_ci_substring ~sub:"content-encoding: deflate" hdrs)
    (Printf.sprintf "rc=%d len=%d hdrs=%S err=%S" c (String.length out) hdrs err);

  let hdr_file = Filename.temp_file "interop_hdr" ".txt" in
  let c, out, err =
    curl [ "--compressed"; "-D"; hdr_file; url "/compress-stream" ]
  in
  let hdrs = In_channel.with_open_bin hdr_file In_channel.input_all in
  Sys.remove hdr_file;
  check
    (label ^ ": streaming gzip compression")
    (c = 0 && out = stream_payload
    && has_ci_substring ~sub:"content-encoding: gzip" hdrs)
    (Printf.sprintf "rc=%d len=%d hdrs=%S err=%S" c (String.length out) hdrs err);

  let hdr_file = Filename.temp_file "interop_hdr" ".txt" in
  let c, out, err =
    curl [ "--compressed"; "-D"; hdr_file; url "/compress-small" ]
  in
  let hdrs = In_channel.with_open_bin hdr_file In_channel.input_all in
  Sys.remove hdr_file;
  check
    (label ^ ": small body skips compression")
    (c = 0 && out = "tiny"
    && not (has_ci_substring ~sub:"content-encoding:" hdrs))
    (Printf.sprintf "rc=%d out=%S hdrs=%S err=%S" c out hdrs err);

  let hdr_file = Filename.temp_file "interop_hdr" ".txt" in
  let c, out, err =
    curl [ "--compressed"; "-D"; hdr_file; url "/no-transform" ]
  in
  let hdrs = In_channel.with_open_bin hdr_file In_channel.input_all in
  Sys.remove hdr_file;
  check
    (label ^ ": Cache-Control: no-transform skips compression")
    (c = 0 && out = compressible_payload
    && not (has_ci_substring ~sub:"content-encoding:" hdrs))
    (Printf.sprintf "rc=%d len=%d hdrs=%S err=%S" c (String.length out) hdrs err);

  (* 9. 1 MiB download *)
  let c, out, err = curl [ url "/big" ] in
  check
    (label ^ ": 1 MiB GET download")
    (c = 0 && String.length out = String.length big_payload && out = big_payload)
    (Printf.sprintf "rc=%d len=%d err=%S" c (String.length out) err);

  (* 10. Multiplexed parallel requests (HTTP/2) *)
  if is_h2 then
    let urls = List.init 8 (fun _ -> url "/hello") in
    let c, out, err = curl ("--parallel" :: urls) in
    let expected = String.concat "" (List.init 8 (fun _ -> "hello interop")) in
    check
      (label ^ ": 8 parallel multiplexed H2 requests")
      (c = 0 && out = expected)
      (Printf.sprintf "rc=%d len=%d err=%S" c (String.length out) err)

let check_tls_resumption ~label ~port =
  let sess = Filename.temp_file "interop_sess" ".pem" in
  let req =
    "GET /hello HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
  in
  let args1 =
    [
      "s_client";
      "-connect";
      Printf.sprintf "127.0.0.1:%d" port;
      "-CAfile";
      Certs.ca_file;
      "-tls1_3";
      "-alpn";
      "http/1.1";
      "-ign_eof";
      "-sess_out";
      sess;
    ]
  in
  let c1, out1, err1 = run_cmd ~stdin_data:req "openssl" args1 in
  let args2 =
    [
      "s_client";
      "-connect";
      Printf.sprintf "127.0.0.1:%d" port;
      "-CAfile";
      Certs.ca_file;
      "-tls1_3";
      "-alpn";
      "http/1.1";
      "-ign_eof";
      "-sess_in";
      sess;
    ]
  in
  let c2, out2, err2 = run_cmd ~stdin_data:req "openssl" args2 in
  (try Sys.remove sess with _ -> ());
  check
    (label ^ ": TLS 1.3 session resumption (openssl s_client)")
    (c1 = 0 && c2 = 0
    && has_substring ~sub:"ALPN protocol: http/1.1" out1
    && has_substring ~sub:"hello interop" out1
    && has_substring ~sub:"Reused, TLSv1.3" out2
    && has_substring ~sub:"hello interop" out2)
    (Printf.sprintf "c1=%d c2=%d err1=%S err2=%S out2_has_reused=%b" c1 c2 err1
       err2
       (has_substring ~sub:"Reused, TLSv1.3" out2))

let listen_ephemeral ~sw net =
  let sock =
    Eio.Net.listen ~sw ~backlog:128 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr sock with
    | `Tcp (_, p) -> p
    | _ -> assert false
  in
  (sock, port)

let () =
  Eio_main.run @@ fun env ->
  if not (command_exists "curl") then (
    prerr_endline "curl is required to run checks/interop";
    exit 2);
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let handler = make_handler () in
  Eio.Switch.run @@ fun sw ->
  (* 1. Cleartext server (HTTP/1.1 + h2c) *)
  let sock_clear, port_clear = listen_ephemeral ~sw net in
  let srv_clear = Httpd_eio_ssl.create ~sw ~clock handler in
  Eio.Fiber.fork ~sw (fun () -> Httpd_eio_ssl.listen srv_clear sock_clear);

  (* 2. TLS server via ocaml-tls *)
  let sock_tls, port_tls = listen_ephemeral ~sw net in
  let srv_tls =
    Httpd_eio_ssl.create ~sw ~clock ~tls:Certs.ocaml_tls_server handler
  in
  Eio.Fiber.fork ~sw (fun () -> Httpd_eio_ssl.listen srv_tls sock_tls);

  (* 3. TLS server via OpenSSL *)
  let sock_ssl, port_ssl = listen_ephemeral ~sw net in
  let ctx =
    Httpd_eio_ssl.context ~protocols:[ `Http2; `Http1 ]
      ~certificate:([ Certs.cert ], Certs.key)
      ()
  in
  let srv_ssl = Httpd_eio_ssl.create ~sw ~clock ~context:ctx handler in
  Eio.Fiber.fork ~sw (fun () -> Httpd_eio_ssl.listen srv_ssl sock_ssl);

  Fun.protect
    ~finally:(fun () ->
      Httpd_eio_ssl.close srv_clear;
      Httpd_eio_ssl.close srv_tls;
      Httpd_eio_ssl.close srv_ssl)
    (fun () ->
      run_curl_suite ~label:"cleartext HTTP/1.1" ~scheme:"http" ~port:port_clear
        ~extra_args:[ "--http1.1" ] ~expect_ver:"1.1" ~is_h2:false;
      run_curl_suite ~label:"cleartext h2c" ~scheme:"http" ~port:port_clear
        ~extra_args:[ "--http2-prior-knowledge" ]
        ~expect_ver:"2" ~is_h2:true;
      run_curl_suite ~label:"TLS (ocaml-tls) HTTP/2" ~scheme:"https"
        ~port:port_tls
        ~extra_args:[ "--cacert"; Certs.ca_file; "--http2" ]
        ~expect_ver:"2" ~is_h2:true;
      run_curl_suite ~label:"TLS (ocaml-tls) HTTP/1.1" ~scheme:"https"
        ~port:port_tls
        ~extra_args:[ "--cacert"; Certs.ca_file; "--http1.1" ]
        ~expect_ver:"1.1" ~is_h2:false;
      if command_exists "openssl" then
        check_tls_resumption ~label:"TLS (ocaml-tls)" ~port:port_tls;
      run_curl_suite ~label:"TLS (OpenSSL) HTTP/2" ~scheme:"https"
        ~port:port_ssl
        ~extra_args:[ "--cacert"; Certs.ca_file; "--http2" ]
        ~expect_ver:"2" ~is_h2:true;
      run_curl_suite ~label:"TLS (OpenSSL) HTTP/1.1" ~scheme:"https"
        ~port:port_ssl
        ~extra_args:[ "--cacert"; Certs.ca_file; "--http1.1" ]
        ~expect_ver:"1.1" ~is_h2:false;
      if command_exists "openssl" then
        check_tls_resumption ~label:"TLS (OpenSSL)" ~port:port_ssl;
      if command_exists "h2spec" then (
        Printf.printf "\n== h2spec (cleartext h2c, port %d) ==\n%!" port_clear;
        let c, out, err =
          run_cmd "h2spec" [ "-h"; "127.0.0.1"; "-p"; string_of_int port_clear ]
        in
        check "h2spec" (c = 0) (Printf.sprintf "rc=%d\n%s\n%s" c out err))
      else Printf.printf "\n(skipped h2spec: not installed)\n%!");

  Printf.printf "\nSummary: %d passed, %d failed\n%!" !passed !failures;
  if !failures > 0 then exit 1
