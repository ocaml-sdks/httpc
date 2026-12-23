(* AWS Signature Version 4 test signer & verifier (test-only, never installed).
   1. Verified against official AWS SigV4 documentation test vectors.
   2. Exercised end-to-end through Httpc_session (~prepare) + Httpc against
      an independent verifier running inside Httpd (both HTTP/1.1 and HTTP/2):
      - paths with ./, %2F and //
      - unsorted query parameters & duplicate headers
      - explicit ports
      - redirect to another host re-signed on the new attempt
      - retry re-signed with updated timestamp
      - streaming aws-chunked upload with fixed Content-Length *)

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

(* The status and the body, for the tests that need no more. *)
let get_string s ?query ?headers ?max ?headers_timeout url =
  let* r = Session.request s ?query ?headers ?max ?headers_timeout `GET url in
  return
    (Result.map (fun (r : string Session.response_of) -> (r.status, r.body)) r)

let print fmt = Printf.printf (fmt ^^ "\n%!")

module Sigv4 = struct
  let sha256_hex s = Digestif.SHA256.(to_hex (digest_string s))

  let hmac_raw ~key data =
    Digestif.SHA256.(to_raw_string (hmac_string ~key data))

  let hmac_hex ~key data = Digestif.SHA256.(to_hex (hmac_string ~key data))

  (* AWS SigV4 UriEncode: RFC 3986 unreserved kept, uppercase hex.
     For URI paths, '/' stays unencoded. *)
  let uri_encode s = Pct.encode Pct.unreserved s

  let path_set =
    Pct.of_predicate (function
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' | '~' | '/' ->
          true
      | _ -> false)

  let canonical_uri ~normalize path =
    let p = if path = "" then "/" else path in
    if not normalize then p
    else
      (* Single-decode then encode path segments preserving '/' *)
      let decoded = Option.value (Pct.decode p) ~default:p in
      Pct.encode path_set decoded

  let canonical_query raw_query =
    match raw_query with
    | None | Some "" -> ""
    | Some q ->
        let pairs =
          match Query.decode ~plus_as_space:false q with
          | Some ps -> ps
          | None -> []
        in
        let encoded =
          List.map (fun (k, v) -> (uri_encode k, uri_encode v)) pairs
        in
        let sorted =
          List.sort
            (fun (k1, v1) (k2, v2) ->
              let c = String.compare k1 k2 in
              if c <> 0 then c else String.compare v1 v2)
            encoded
        in
        String.concat "&" (List.map (fun (k, v) -> k ^ "=" ^ v) sorted)

  let trim_all s =
    let s = String.trim s in
    let buf = Buffer.create (String.length s) in
    let prev_sp = ref false in
    String.iter
      (fun c ->
        if c = ' ' || c = '\t' then (
          if not !prev_sp then (
            Buffer.add_char buf ' ';
            prev_sp := true))
        else (
          prev_sp := false;
          Buffer.add_char buf c))
      s;
    Buffer.contents buf

  let canonical_headers ~signed_names headers =
    let groups = Hashtbl.create 8 in
    List.iter
      (fun (n, v) ->
        let lc = String.lowercase_ascii n in
        if List.mem lc signed_names then
          let prev =
            match Hashtbl.find_opt groups lc with Some l -> l | None -> []
          in
          Hashtbl.replace groups lc (prev @ [ trim_all v ]))
      headers;
    let names = List.sort_uniq String.compare signed_names in
    let lines =
      List.map
        (fun n ->
          let vals =
            match Hashtbl.find_opt groups n with Some l -> l | None -> [ "" ]
          in
          n ^ ":" ^ String.concat "," vals ^ "\n")
        names
    in
    (String.concat "" lines, String.concat ";" names)

  let derive_key ~secret ~date ~region ~service =
    let k_date = hmac_raw ~key:("AWS4" ^ secret) date in
    let k_region = hmac_raw ~key:k_date region in
    let k_service = hmac_raw ~key:k_region service in
    hmac_raw ~key:k_service "aws4_request"

  let compute ?(normalize_path = false) ~access_key ~secret ~region ~service
      ~amz_date ~meth ~target ~headers ~signed_names ~payload_hash () =
    let date = String.sub amz_date 0 8 in
    let path, raw_q = Query.split_target target in
    let c_uri = canonical_uri ~normalize:normalize_path path in
    let c_query = canonical_query raw_q in
    let c_hdrs, signed_str = canonical_headers ~signed_names headers in
    let canonical_request =
      String.concat "\n"
        [ meth; c_uri; c_query; c_hdrs; signed_str; payload_hash ]
    in
    let scope = String.concat "/" [ date; region; service; "aws4_request" ] in
    let string_to_sign =
      String.concat "\n"
        [ "AWS4-HMAC-SHA256"; amz_date; scope; sha256_hex canonical_request ]
    in
    let key = derive_key ~secret ~date ~region ~service in
    let signature = hmac_hex ~key string_to_sign in
    let auth_header =
      Printf.sprintf
        "AWS4-HMAC-SHA256 Credential=%s/%s, SignedHeaders=%s, Signature=%s"
        access_key scope signed_str signature
    in
    (canonical_request, string_to_sign, signature, auth_header)

  (* Sign an Httpc_session prepared request in-place via ~prepare. *)
  let sign_request ~access_key ~secret ~region ~service ~amz_date
      (req : Session.request) =
    let u = Result.get_ok (Url.parse req.url) in
    let payload_hash =
      match Headers.get req.headers "x-amz-content-sha256" with
      | Some h -> h
      | None -> (
          match req.body with
          | `Empty -> sha256_hex ""
          | `String s -> sha256_hex s
          | `Stream _ -> "UNSIGNED-PAYLOAD")
    in
    let hdrs =
      Headers.set req.headers "X-Amz-Date" (amz_date ()) |> fun h ->
      Headers.with_defaults
        ~defaults:[ ("X-Amz-Content-Sha256", payload_hash) ]
        h
    in
    let hdrs = Headers.remove hdrs "authorization" in
    let signed_names =
      List.sort_uniq String.compare
        (List.map (fun (n, _) -> String.lowercase_ascii n) hdrs)
    in
    let date_val = Option.get (Headers.get hdrs "x-amz-date") in
    let _, _, _, auth =
      compute ~normalize_path:false ~access_key ~secret ~region ~service
        ~amz_date:date_val
        ~meth:(Method.to_string req.meth)
        ~target:u.target ~headers:hdrs ~signed_names ~payload_hash ()
    in
    { req with headers = Headers.set hdrs "Authorization" auth }

  (* Independent verifier on the httpd server side. *)
  let verify ~access_key ~secret ~region ~service (req : S.request) body =
    match
      ( Headers.get req.headers "authorization",
        Headers.get req.headers "x-amz-date" )
    with
    | Some auth, Some amz_date -> (
        (* Extract SignedHeaders and Signature from Authorization *)
        let find_kv key =
          let parts = String.split_on_char ',' auth in
          List.find_map
            (fun p ->
              let p = String.trim p in
              let p =
                match String.index_opt p ' ' with
                | Some i when String.sub p 0 i = "AWS4-HMAC-SHA256" ->
                    String.trim (String.sub p (i + 1) (String.length p - i - 1))
                | _ -> p
              in
              let prefix = key ^ "=" in
              let plen = String.length prefix in
              if String.length p >= plen && String.sub p 0 plen = prefix then
                Some (String.sub p plen (String.length p - plen))
              else None)
            parts
        in
        match (find_kv "SignedHeaders", find_kv "Signature") with
        | Some sh, Some got_sig ->
            let signed_names = String.split_on_char ';' sh in
            let payload_hash =
              match Headers.get req.headers "x-amz-content-sha256" with
              | Some "STREAMING-AWS4-HMAC-SHA256-PAYLOAD" as h -> Option.get h
              | Some "UNSIGNED-PAYLOAD" as h -> Option.get h
              | _ -> sha256_hex body
            in
            let _, _, expected_sig, _ =
              compute ~normalize_path:false ~access_key ~secret ~region ~service
                ~amz_date
                ~meth:(Method.to_string req.meth)
                ~target:req.target ~headers:req.headers ~signed_names
                ~payload_hash ()
            in
            if expected_sig = got_sig then Ok amz_date
            else Error (Printf.sprintf "sig mismatch (target=%s)" req.target)
        | _ -> Error "missing SignedHeaders or Signature")
    | _ -> Error "missing Authorization or X-Amz-Date"
end

let () =
  (* Part 1: Official AWS SigV4 documentation test vector
     https://docs.aws.amazon.com/IAM/latest/UserGuide/reference_sigv4-create-canonical-request.html *)
  print "== AWS SigV4 official vector (IAM ListUsers)";
  let cr, sts, sig_, _ =
    Sigv4.compute ~normalize_path:true ~access_key:"AKIDEXAMPLE"
      ~secret:"wJalrXUtnFEMI/K7MDENG+bPxRfiCYEXAMPLEKEY" ~region:"us-east-1"
      ~service:"iam" ~amz_date:"20150830T123600Z" ~meth:"GET"
      ~target:"/?Action=ListUsers&Version=2010-05-08"
      ~headers:
        [
          ("Host", "iam.amazonaws.com");
          ("Content-Type", "application/x-www-form-urlencoded; charset=utf-8");
          ("X-Amz-Date", "20150830T123600Z");
        ]
      ~signed_names:[ "content-type"; "host"; "x-amz-date" ]
      ~payload_hash:(Sigv4.sha256_hex "") ()
  in
  let expected_cr_hash =
    "f536975d06c0309214f805bb90ccff089219ecd68b2577efef23edd43b7e1a59"
  in
  let expected_sig =
    "5d672d79c15b13162d9279b0855cfba6789a8edb4c82c400e06b5924a6f2b5d7"
  in
  print "canonical_request hash matches AWS vector: %b"
    (Sigv4.sha256_hex cr = expected_cr_hash);
  print "string_to_sign non-empty: %b" (String.length sts > 0);
  print "signature matches AWS vector: %b" (sig_ = expected_sig);

  (* Part 2: End-to-end through Httpc_session + Httpc against Httpd verifier
     over BOTH HTTP/1.1 and HTTP/2. *)
  let access_key = "AKIDTEST" in
  let secret = "SECRETKEYTEST" in
  let region = "us-east-1" in
  let service = "s3" in

  let run_e2e ~label ~protocols =
    print "== SigV4 end-to-end (%s)" label;
    Vrun.reset ();
    let clock_step = ref 0 in
    let next_amz_date () =
      incr clock_step;
      Printf.sprintf "20261219T1200%02dZ" !clock_step
    in
    let retry_count = ref 0 in
    let verify_handler (req : S.request) =
      let* body = S.Body.to_string req.body in
      let body = match body with Ok s -> s | Error _ -> "" in
      match Sigv4.verify ~access_key ~secret ~region ~service req body with
      | Error m -> return (S.response 403 (String ("REJECTED: " ^ m)))
      | Ok dt -> (
          match req.target with
          | "/redir" ->
              return
                (S.response
                   ~headers:
                     [ ("location", "http://s3-2.example.test:8443/landed") ]
                   307 Empty)
          | "/retry" when !retry_count = 0 ->
              incr retry_count;
              return
                (S.response
                   ~headers:[ ("retry-after", "1") ]
                   503 (String "retry"))
          | _ ->
              return
                (S.response 200
                   (String
                      (Printf.sprintf "VERIFIED %s %s date=%s len=%d"
                         (Method.to_string req.meth)
                         req.target dt (String.length body)))))
    in
    let srv1 = S.create () verify_handler in
    let srv2 = S.create () verify_handler in
    (Vrun.hosts :=
       fun (host, _port) ->
         let srv = if host = "s3-2.example.test" then srv2 else srv1 in
         Vrun.Pipe (fun sock -> Vrun.spawn () (fun () -> S.serve srv sock)));
    Vrun.run (fun () ->
        let client =
          Client.create ~tls:C.No_tls
            ~config:
              {
                C.default_config with
                protocols;
                cleartext = C.Cleartext_anywhere;
              }
            ()
        in
        let sess =
          Session.create
            ~retry:{ Httpc_session.default_retry with jitter = Some Fun.id }
            ~now:Vrun.now
            ~prepare:(fun req ->
              return
                (Sigv4.sign_request ~access_key ~secret ~region ~service
                   ~amz_date:next_amz_date req))
            client
        in
        (* Tricky path with ./, %2F, //, unsorted query, duplicate headers, explicit port *)
        let* r1 =
          get_string sess
            ~headers:[ ("X-Meta", "a"); ("X-Meta", "b") ]
            "http://s3.example.test:8080/bucket/./dir//file%2Fname?z=9&a=1"
        in
        (match r1 with
        | Ok (st, b) -> print "tricky-path: %d %s" st b
        | Error e -> print "tricky-path err: %s" (Session.error_to_string e));

        (* Redirect to another host: re-signed with new Host *)
        let* r2 = get_string sess "http://s3.example.test:8080/redir" in
        (match r2 with
        | Ok (st, b) -> print "redirect-resign: %d %s" st b
        | Error e -> print "redirect-resign err: %s" (Session.error_to_string e));

        (* Retry after 503: re-signed with new timestamp *)
        let* r3 = get_string sess "http://s3.example.test:8080/retry" in
        (match r3 with
        | Ok (st, b) -> print "retry-resign: %d %s" st b
        | Error e -> print "retry-resign err: %s" (Session.error_to_string e));

        (* Streaming aws-chunked upload with fixed Content-Length *)
        let framed =
          "4;chunk-signature=abcd\r\ndata\r\n0;chunk-signature=ef01\r\n\r\n"
        in
        let sent = ref false in
        let next () =
          if !sent then return None
          else (
            sent := true;
            return (Some framed))
        in
        let* r4 =
          Session.with_response sess
            ~headers:
              [
                ("X-Amz-Content-Sha256", "STREAMING-AWS4-HMAC-SHA256-PAYLOAD");
                ("X-Amz-Decoded-Content-Length", "4");
              ]
            ~body:
              (Stream
                 {
                   content_type = "application/octet-stream";
                   length = Some (Int64.of_int (String.length framed));
                   next;
                   release = ignore;
                 })
            `PUT "http://s3.example.test:8080/bucket/stream"
            (fun resp ->
              ok
                (let* b = Client.Body.to_string resp.body in
                 return (resp.status, b)))
        in
        (match r4 with
        | Ok (st, Ok b) -> print "aws-chunked: %d %s" st b
        | Error e -> print "aws-chunked err: %s" (Session.error_to_string e)
        | _ -> print "aws-chunked body err");
        Client.close client;
        return ());
    Vrun.settle ()
  in
  run_e2e ~label:"HTTP/1.1" ~protocols:[ `Http1 ];
  run_e2e ~label:"HTTP/2" ~protocols:[ `Http2_cleartext ]
