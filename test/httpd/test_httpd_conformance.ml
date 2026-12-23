(* An HTTP/1.1 conformance corpus for Httpd.Server: what the server sends
   back for exact client wire bytes, and whether the connection stays
   usable for a follow-up request.

   Each case sends raw bytes to Httpd.Server over Vrun, optionally followed
   by a clean GET /next request if the server kept the connection open, and
   records the RFC 9112 / RFC 9110 rule and verdict (Conforms, Choice, or
   Deviation).

   Every case runs with the client's bytes sent at once, cut in two pieces
   at each boundary (sampled for long inputs), and one byte at a time: the
   traces must match across all chunkings. *)

module S = Httpd.Server.Make (Vrun)

let ( let* ) = Vrun.bind

type verdict = Conforms | Choice of string | Deviation of string
[@@warning "-37"]

type handler_kind =
  | Echo  (** Reads request body, echoes meth target body (and trailers). *)
  | No_read  (** Responds 200 "fast" without reading request body. *)
  | Head_or_204  (** 204 on /204, 304 on /304, 200 "body" otherwise. *)

type case = {
  name : string;
  rule : string;
  verdict : verdict;
  input : string;
  follow_up : bool;  (** Send GET /next after the first response if open. *)
  eof_after : bool;  (** Half-close client side right after [input]. *)
  handler : handler_kind;
}

let case ?(verdict = Conforms) ?(follow_up = true) ?(eof_after = false)
    ?(handler = Echo) ~rule name input =
  { name; rule; verdict; input; follow_up; eof_after; handler }

type mode = Whole | Cut of int | Bytes

let pieces mode s =
  match mode with
  | Whole -> [ s ]
  | Cut k when k > 0 && k < String.length s ->
      [ String.sub s 0 k; String.sub s k (String.length s - k) ]
  | Cut _ -> [ s ]
  | Bytes -> List.init (String.length s) (fun i -> String.make 1 s.[i])

let dt = 1e-6

let make_handler calls = function
  | Echo ->
      fun (r : S.request) ->
        let* body = S.Body.to_string r.body in
        let bstr =
          match body with
          | Ok s ->
              let tr = S.Body.trailers r.body in
              let tr_s =
                if tr = [] then ""
                else
                  " trailers=["
                  ^ String.concat ", " (List.map (fun (k, v) -> k ^ "=" ^ v) tr)
                  ^ "]"
              in
              Printf.sprintf "ok(%d:%S%s)" (String.length s) s tr_s
          | Error e -> "err(" ^ Httpd.Server.error_to_string e ^ ")"
        in
        let host =
          match
            List.find_opt
              (fun (k, _) -> String.lowercase_ascii k = "host")
              r.headers
          with
          | Some (_, v) -> " host=" ^ v
          | None -> ""
        in
        calls :=
          Printf.sprintf "%s %s%s %s"
            (Navette_kit.Method.to_string r.meth)
            r.target host bstr
          :: !calls;
        Vrun.return (S.response 200 (String ("ok:" ^ r.target)))
  | No_read ->
      fun (r : S.request) ->
        calls :=
          Printf.sprintf "%s %s (unread)"
            (Navette_kit.Method.to_string r.meth)
            r.target
          :: !calls;
        Vrun.return (S.response 200 (String ("fast:" ^ r.target)))
  | Head_or_204 ->
      fun (r : S.request) ->
        calls :=
          Printf.sprintf "%s %s" (Navette_kit.Method.to_string r.meth) r.target
          :: !calls;
        if r.target = "/204" then
          Vrun.return (S.response 204 (String "ignored"))
        else if r.target = "/304" then
          Vrun.return (S.response 304 (String "ignored"))
        else Vrun.return (S.response 200 (String "body"))

(* Summarize HTTP/1.1 responses written by the server into compact lines:
   status line, selected framing/connection headers, and body. *)
let find_sub s sub from =
  let n = String.length sub in
  let rec go i =
    if i + n > String.length s then None
    else if String.sub s i n = sub then Some i
    else go (i + 1)
  in
  go from

let parse_responses ~first_head raw =
  let len = String.length raw in
  let rec go pos idx acc =
    if pos >= len then List.rev acc
    else
      match find_sub raw "\r\n\r\n" pos with
      | None ->
          List.rev
            (Printf.sprintf "incomplete(%S)" (String.sub raw pos (len - pos))
            :: acc)
      | Some hend ->
          let head = String.sub raw pos (hend - pos) in
          let lines =
            String.split_on_char '\n' head
            |> List.map (fun l ->
                if String.ends_with ~suffix:"\r" l then
                  String.sub l 0 (String.length l - 1)
                else l)
          in
          let status_line, hdrs =
            match lines with s :: rest -> (s, rest) | [] -> ("", [])
          in
          let parsed_hdrs =
            List.filter_map
              (fun l ->
                match String.index_opt l ':' with
                | None -> None
                | Some i ->
                    Some
                      ( String.lowercase_ascii (String.sub l 0 i),
                        String.trim
                          (String.sub l (i + 1) (String.length l - i - 1)) ))
              hdrs
          in
          let is_bodiless =
            (first_head && idx = 0)
            ||
            let parts = String.split_on_char ' ' status_line in
            match parts with
            | _ :: code :: _ -> (
                match int_of_string_opt code with
                | Some c -> c / 100 = 1 || c = 204 || c = 304
                | None -> false)
            | _ -> false
          in
          let cl =
            match List.assoc_opt "content-length" parsed_hdrs with
            | Some v -> int_of_string_opt v
            | None -> None
          in
          let conn_hdr = List.assoc_opt "connection" parsed_hdrs in
          let body_start = hend + 4 in
          let body_str, next_pos =
            if is_bodiless then ("", body_start)
            else
              match cl with
              | Some n ->
                  let avail = min n (len - body_start) in
                  (String.sub raw body_start avail, body_start + avail)
              | None -> (String.sub raw body_start (len - body_start), len)
          in
          let flags =
            (match cl with
              | Some n -> [ Printf.sprintf "cl=%d" n ]
              | None -> [])
            @
            match conn_hdr with
            | Some v -> [ "connection=" ^ String.lowercase_ascii v ]
            | None -> []
          in
          let flags_s =
            if flags = [] then "" else " [" ^ String.concat ", " flags ^ "]"
          in
          let entry =
            Printf.sprintf "%s%s body=%S" status_line flags_s body_str
          in
          go next_pos (idx + 1) (entry :: acc)
  in
  go 0 0 []

let next_req =
  "GET /next HTTP/1.1\r\nHost: example.test\r\nConnection: close\r\n\r\n"

let run_once c mode =
  Vrun.reset ();
  let calls = ref [] in
  let errors = ref [] in
  let server =
    S.create
      ~config:{ Httpd.Server.default_config with protocols = [ `Http1 ] }
      ~on_error:(fun _ e _ -> errors := Printexc.to_string e :: !errors)
      ()
      (make_handler calls c.handler)
  in
  let up : Vrun.pipe = { data = Buffer.create 256; eof = false; gone = false }
  and down : Vrun.pipe =
    { data = Buffer.create 256; eof = false; gone = false }
  in
  let placeholder = Httpc_test_support.Server.raw ignore in
  let sock : Vrun.socket =
    { server = placeholder; closed = false; link = Some (up, down) }
  in
  let serve_done = ref false in
  Vrun.spawn () (fun () ->
      let* () = S.serve server sock in
      serve_done := true;
      Vrun.return ());
  let chunks = pieces mode c.input in
  let t = ref 0. in
  List.iter
    (fun p ->
      let at = !t in
      t := at +. dt;
      Vrun.after at (fun () -> if not up.gone then Buffer.add_string up.data p))
    chunks;
  let after_input = !t +. 0.05 in
  if c.eof_after then Vrun.after !t (fun () -> up.eof <- true)
  else if c.follow_up then
    Vrun.after after_input (fun () ->
        if (not sock.closed) && not up.gone then (
          Buffer.add_string up.data next_req;
          up.eof <- true))
  else Vrun.after after_input (fun () -> up.eof <- true);
  Vrun.settle ~d:2. ();
  let closed_before_next = ref false in
  ignore closed_before_next;
  let buf = Buffer.create 256 in
  let pr fmt = Printf.bprintf buf (fmt ^^ "\n") in
  (match List.rev !calls with
  | [] -> pr "  handler: (not called)"
  | l -> List.iter (fun s -> pr "  handler: %s" s) l);
  let resps =
    parse_responses
      ~first_head:(String.starts_with ~prefix:"HEAD " c.input)
      (Buffer.contents down.data)
  in
  if resps = [] then pr "  server: (no response)"
  else List.iter (fun s -> pr "  server: %s" s) resps;
  if not !serve_done then pr "  serve: STILL RUNNING";
  if S.connections server <> 0 then
    pr "  leaked connections: %d" (S.connections server);
  if !errors <> [] then
    List.iter (fun e -> pr "  on_error: %s" e) (List.rev !errors);
  Buffer.contents buf

let cut_points s =
  let n = String.length s in
  if n <= 1 then []
  else if n <= 160 then List.init (n - 1) (fun i -> i + 1)
  else
    (* Boundary cuts around start, end, and 40 evenly spaced interior points. *)
    let pts = ref [] in
    for i = 1 to min 20 (n - 1) do
      pts := i :: !pts
    done;
    for i = max 21 (n - 20) to n - 1 do
      pts := i :: !pts
    done;
    let step = max 1 (n / 40) in
    let i = ref 21 in
    while !i < n - 20 do
      pts := !i :: !pts;
      i := !i + step
    done;
    List.sort_uniq compare !pts

let run_case c =
  let whole = run_once c Whole in
  let verdict_s =
    match c.verdict with
    | Conforms -> "CONFORMS"
    | Choice why -> "CHOICE: " ^ why
    | Deviation why -> "DEVIATION: " ^ why
  in
  Printf.printf "== %s\n  %s\n  %s\n%s" c.name c.rule verdict_s whole;
  List.iter
    (fun k ->
      let got = run_once c (Cut k) in
      if got <> whole then Printf.printf "  MISMATCH at cut %d:\n%s" k got)
    (cut_points c.input);
  if String.length c.input <= 256 then
    let by_byte = run_once c Bytes in
    if by_byte <> whole then
      Printf.printf "  MISMATCH one-byte-at-a-time:\n%s" by_byte

let cases =
  [
    (* --- Request line & version (RFC 9112 §2.3, §3) --- *)
    case ~rule:"RFC 9112 §3.1: valid HTTP/1.1 GET with keep-alive"
      "basic GET and keep-alive" "GET /a HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2: HTTP/1.1 request without Host MUST get 400"
      "HTTP/1.1 missing Host" "GET / HTTP/1.1\r\n\r\n";
    case
      ~rule:"RFC 9112 §3.2: HTTP/1.1 request with duplicate Host MUST get 400"
      "HTTP/1.1 duplicate Host"
      "GET / HTTP/1.1\r\nHost: a.test\r\nHost: b.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2: HTTP/1.0 without Host is valid and closes"
      "HTTP/1.0 without Host closes by default" "GET /v10 HTTP/1.0\r\n\r\n";
    case ~rule:"RFC 9112 §9.3: HTTP/1.0 with Connection: keep-alive stays open"
      "HTTP/1.0 with Connection: keep-alive"
      "GET /v10-ka HTTP/1.0\r\nConnection: keep-alive\r\n\r\n";
    case ~rule:"RFC 9112 §9.6: HTTP/1.1 Connection: close closes connection"
      "HTTP/1.1 Connection: close"
      "GET /bye HTTP/1.1\r\nHost: example.test\r\nConnection: close\r\n\r\n";
    case
      ~rule:
        "RFC 9112 §9.6: Connection option list is case-insensitive \
         comma-separated"
      "HTTP/1.1 Connection: foo, CLOSE, bar"
      "GET /bye2 HTTP/1.1\r\n\
       Host: example.test\r\n\
       Connection: foo, CLOSE, bar\r\n\
       \r\n";
    case ~rule:"RFC 9112 §3: bare LF in request line MUST be rejected"
      "bare LF in request line" "GET / HTTP/1.1\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3: control character in request line MUST be rejected"
      "CTL in request target"
      "GET /a\x07b HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3: NUL in request target MUST be rejected"
      "NUL in request target"
      "GET /a\x00b HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3: extra space in request line MUST be rejected"
      "double space in request line"
      "GET  / HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2.4: OPTIONS * asterisk-form target"
      "OPTIONS * request" "OPTIONS * HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2.2: absolute-form request target"
      "absolute-form target"
      "GET http://example.test/abs HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §2.3: invalid HTTP version syntax MUST get 400"
      "malformed HTTP version" "GET / HTTP/1.11\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §2.3: a major version other than 1: 505"
      "HTTP/2.0 in a request line"
      "GET / HTTP/2.0\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §2.3: a major version other than 1: 505"
      "HTTP/0.9 in a request line"
      "GET / HTTP/0.9\r\nHost: example.test\r\n\r\n";
    (* --- Methods and targets (RFC 9112 §3) --- *)
    case ~rule:"RFC 9110 §9.1: a method is a token"
      "a method that is not a token"
      "g\"et / HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2: a target in none of the four forms"
      "a relative target" "GET foo HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2.3: the authority form is CONNECT's"
      "an authority, for GET" "GET a:80 HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2.4: the asterisk form is OPTIONS's" "*, for GET"
      "GET * HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2.3: CONNECT's target is an authority"
      "CONNECT to a path" "CONNECT /x HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 3986 §2: no byte outside visible ASCII in a target"
      "DEL in a target" "GET /a\x7f HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 3986 §2: no byte outside visible ASCII in a target"
      "a byte over 0x7F in a target"
      "GET /a\xff HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2.1: no fragment in a target"
      "a fragment in a target" "GET /a#b HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2.2: the target's host wins over Host"
      "absolute-form target, another host"
      "GET http://internal.test/admin?x=1 HTTP/1.1\r\nHost: public.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2.2: absolute-form, a query without a path"
      "absolute-form target without a path"
      "GET HTTP://example.test?x=1 HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2.4: a proxy's OPTIONS to an authority"
      "OPTIONS in absolute form, without a path"
      "OPTIONS http://example.test:8001 HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9110 §4.2.4: no user in an http URI"
      "absolute-form target with a user"
      "GET http://user@example.test/ HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2.2: an http or https URI"
      "absolute-form target of another scheme"
      "GET ftp://example.test/ HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2: Host is uri-host [:port]" "a user in Host"
      "GET / HTTP/1.1\r\nHost: user@example.test\r\n\r\n";
    case ~rule:"RFC 9112 §3.2: Host is uri-host [:port]" "a path in Host"
      "GET / HTTP/1.1\r\nHost: example.test/x?y\r\n\r\n";
    case ~rule:"RFC 9110 §4.2.1: the host is not empty" "a port alone in Host"
      "GET / HTTP/1.1\r\nHost: :80\r\n\r\n";
    case ~rule:"RFC 9112 §3.2: Host is uri-host [:port]" "a port too large"
      "GET / HTTP/1.1\r\nHost: a:99999\r\n\r\n";
    case ~rule:"RFC 9112 §3.2: Host is uri-host [:port]" "a port not a number"
      "GET / HTTP/1.1\r\nHost: a:b\r\n\r\n";
    case ~rule:"RFC 3986 §3.2.2: an IPv6 address in brackets"
      "brackets without an address" "GET / HTTP/1.1\r\nHost: [zz]\r\n\r\n";
    case ~rule:"RFC 3986 §3.2.2: an IPv6 address in brackets"
      "an IPv6 address and a port"
      "GET / HTTP/1.1\r\nHost: [::ffff:192.0.2.1]:80\r\n\r\n";
    case ~rule:"RFC 9112 §3.2.2: an http or https URI"
      "absolute-form target with a port too large"
      "GET http://b:99999/p HTTP/1.1\r\nHost: b\r\n\r\n";
    (* --- Header syntax (RFC 9112 §5) --- *)
    case
      ~rule:
        "RFC 9112 §5.1: whitespace between field name and colon MUST get 400"
      "space before colon in header name"
      "GET / HTTP/1.1\r\nHost : example.test\r\n\r\n";
    case ~rule:"RFC 9112 §5.2: obs-fold in request MUST be rejected with 400"
      "obs-fold in request header"
      "GET / HTTP/1.1\r\nHost: example.test\r\nX-A: one\r\n two\r\n\r\n";
    case ~rule:"RFC 9112 §5.5: bare LF in header value MUST be rejected"
      "bare LF in header value"
      "GET / HTTP/1.1\r\nHost: example.test\r\nX-Bad: a\nb\r\n\r\n";
    case ~rule:"RFC 9112 §5.5: bare CR in header value MUST be rejected"
      "bare CR in header value"
      "GET / HTTP/1.1\r\nHost: example.test\r\nX-Bad: a\rb\r\n\r\n";
    case ~rule:"RFC 9112 §5.5: NUL in header value MUST be rejected"
      "NUL in header value"
      "GET / HTTP/1.1\r\nHost: example.test\r\nX-Bad: a\x00b\r\n\r\n";
    case ~rule:"RFC 9110 §5.5: no control character in a value"
      "control character in header value"
      "GET / HTTP/1.1\r\nHost: example.test\r\nX-Bad: a\x01b\r\n\r\n";
    case ~rule:"RFC 9110 §5.5: a tab and bytes from 0x80 are allowed"
      "tab and UTF-8 in header value"
      "GET / HTTP/1.1\r\nHost: example.test\r\nX-Ok: a\t\xc3\xa9\r\n\r\n";
    case ~rule:"RFC 9112 §5: empty header name MUST be rejected"
      "empty header name"
      "GET / HTTP/1.1\r\nHost: example.test\r\n: val\r\n\r\n";
    (* --- Message framing & smuggling (RFC 9112 §6.3, §7.1) --- *)
    case
      ~rule:
        "RFC 9112 §6.1: Transfer-Encoding and Content-Length together MUST be \
         rejected, or TE wins and the connection closes after the response"
      "Transfer-Encoding and Content-Length together"
      "POST /smug HTTP/1.1\r\n\
       Host: example.test\r\n\
       Content-Length: 5\r\n\
       Transfer-Encoding: chunked\r\n\
       \r\n\
       3\r\n\
       abc\r\n\
       0\r\n\
       \r\n";
    case
      ~rule:
        "RFC 9112 §6.3: conflicting Content-Length headers MUST get 400 and \
         close"
      "conflicting Content-Length headers"
      "POST /cl HTTP/1.1\r\n\
       Host: example.test\r\n\
       Content-Length: 3\r\n\
       Content-Length: 5\r\n\
       \r\n\
       12345";
    case
      ~rule:
        "RFC 9112 §6.3: identical Content-Length headers may be accepted or \
         rejected"
      ~verdict:(Choice "httpun accepts identical Content-Length values")
      "identical duplicate Content-Length headers"
      "POST /cl2 HTTP/1.1\r\n\
       Host: example.test\r\n\
       Content-Length: 3\r\n\
       Content-Length: 3\r\n\
       \r\n\
       abc";
    case ~rule:"RFC 9112 §6.3: Content-Length with sign (+3) MUST get 400"
      "signed Content-Length"
      "POST /cl-plus HTTP/1.1\r\n\
       Host: example.test\r\n\
       Content-Length: +3\r\n\
       \r\n\
       abc";
    case ~rule:"RFC 9112 §6.3: negative Content-Length MUST get 400"
      "negative Content-Length"
      "POST /cl-neg HTTP/1.1\r\n\
       Host: example.test\r\n\
       Content-Length: -1\r\n\
       \r\n";
    case ~rule:"RFC 9112 §6.3: non-decimal Content-Length MUST get 400"
      "hex Content-Length"
      "POST /cl-hex HTTP/1.1\r\n\
       Host: example.test\r\n\
       Content-Length: 0x10\r\n\
       \r\n";
    case
      ~rule:
        "RFC 9112 §6.3: request Transfer-Encoding not ending in chunked MUST \
         get 400 and close"
      "Transfer-Encoding gzip without chunked"
      "POST /te HTTP/1.1\r\n\
       Host: example.test\r\n\
       Transfer-Encoding: gzip\r\n\
       \r\n\
       hello";
    case ~rule:"RFC 9112 §6.3: Transfer-Encoding gzip, chunked is valid"
      "Transfer-Encoding gzip, chunked"
      "POST /te2 HTTP/1.1\r\n\
       Host: example.test\r\n\
       Transfer-Encoding: gzip, chunked\r\n\
       \r\n\
       4\r\n\
       data\r\n\
       0\r\n\
       \r\n";
    case
      ~rule:
        "RFC 9112 §7.1: chunked body with extensions, hex size, and trailers"
      "chunked body with extensions and trailers"
      "POST /chunk HTTP/1.1\r\n\
       Host: example.test\r\n\
       Transfer-Encoding: chunked\r\n\
       \r\n\
       5;ext=1\r\n\
       hello\r\n\
       0;last=yes\r\n\
       X-Check: ok\r\n\
       \r\n";
    case ~rule:"RFC 9112 §7.1: malformed chunk size MUST be rejected"
      "malformed chunk size"
      "POST /badchunk HTTP/1.1\r\n\
       Host: example.test\r\n\
       Transfer-Encoding: chunked\r\n\
       \r\n\
       ZZ\r\n\
       abc\r\n\
       0\r\n\
       \r\n";
    case ~rule:"RFC 9112 §7.1: chunk missing trailing CRLF MUST be rejected"
      "chunk missing trailing CRLF"
      "POST /badchunk2 HTTP/1.1\r\n\
       Host: example.test\r\n\
       Transfer-Encoding: chunked\r\n\
       \r\n\
       3\r\n\
       abcXX0\r\n\
       \r\n";
    case
      ~rule:
        "RFC 9112 §6.3: truncated Content-Length body at EOF ends body with \
         error"
      ~follow_up:false ~eof_after:true "truncated Content-Length body at EOF"
      "POST /trunc HTTP/1.1\r\n\
       Host: example.test\r\n\
       Content-Length: 10\r\n\
       \r\n\
       short";
    case
      ~rule:"RFC 9112 §7.1: truncated chunked body at EOF ends body with error"
      ~follow_up:false ~eof_after:true "truncated chunked body at EOF"
      "POST /trunc-ch HTTP/1.1\r\n\
       Host: example.test\r\n\
       Transfer-Encoding: chunked\r\n\
       \r\n\
       5\r\n\
       hi";
    (* --- Pipelining & unread bodies (RFC 9112 §9.3, §9.6) --- *)
    case ~rule:"RFC 9112 §9.3.2: pipelined GET requests answered in order"
      "pipelined GETs"
      ("GET /p1 HTTP/1.1\r\nHost: example.test\r\n\r\n"
     ^ "GET /p2 HTTP/1.1\r\nHost: example.test\r\n\r\n");
    case
      ~rule:
        "RFC 9112 §9.3.2: valid request followed by malformed pipelined request"
      "pipelined valid then malformed"
      ("GET /good HTTP/1.1\r\nHost: example.test\r\n\r\n" ^ "GARBAGE\r\n\r\n");
    case
      ~rule:
        "RFC 9112 §9.6: early response with unread Content-Length body keeps \
         framing intact"
      ~handler:No_read "early response with unread Content-Length body"
      "POST /skip HTTP/1.1\r\n\
       Host: example.test\r\n\
       Content-Length: 10\r\n\
       \r\n\
       0123456789";
    case
      ~rule:
        "RFC 9112 §9.6: early response with unread chunked body keeps framing \
         intact"
      ~handler:No_read "early response with unread chunked body"
      "POST /skip-ch HTTP/1.1\r\n\
       Host: example.test\r\n\
       Transfer-Encoding: chunked\r\n\
       \r\n\
       5\r\n\
       hello\r\n\
       0\r\n\
       \r\n";
    (* --- Semantics (RFC 9110 §9.3.2, §15.3.5, §15.4.5) --- *)
    case
      ~rule:
        "RFC 9110 §9.3.2: HEAD response includes Content-Length and sends no \
         body"
      ~handler:Head_or_204 "HEAD sends Content-Length without body"
      "HEAD /item HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9110 §15.3.5: 204 response omits Content-Length and body"
      ~handler:Head_or_204 "204 omits Content-Length and body"
      "GET /204 HTTP/1.1\r\nHost: example.test\r\n\r\n";
    case ~rule:"RFC 9110 §15.4.5: 304 response omits Content-Length and body"
      ~handler:Head_or_204 "304 omits Content-Length and body"
      "GET /304 HTTP/1.1\r\nHost: example.test\r\n\r\n";
    (* --- Expect: 100-continue (RFC 9110 §10.1.1) --- *)
    case
      ~rule:
        "RFC 9110 §10.1.1: Expect: 100-continue sends 100 Continue on body \
         read and keeps connection alive"
      "Expect: 100-continue accepted"
      "POST /c HTTP/1.1\r\n\
       Host: example.test\r\n\
       Expect: 100-continue\r\n\
       Content-Length: 5\r\n\
       \r\n\
       hello";
    case
      ~rule:
        "RFC 9110 §10.1.1: early rejection of Expect: 100-continue omits 100 \
         and closes"
      ~handler:No_read ~follow_up:false "Expect: 100-continue early rejection"
      "POST /c-rej HTTP/1.1\r\n\
       Host: example.test\r\n\
       Expect: 100-continue\r\n\
       Content-Length: 5\r\n\
       \r\n";
    case
      ~rule:
        "RFC 9110 §10.1.1: unsupported Expect value rejected with 417 \
         Expectation Failed"
      ~follow_up:false "unsupported Expect rejected with 417"
      "POST /c-bad HTTP/1.1\r\n\
       Host: example.test\r\n\
       Expect: unknown-token\r\n\
       Content-Length: 5\r\n\
       \r\n";
    (* --- Truncated head at EOF --- *)
    case
      ~rule:"RFC 9112 §3: incomplete request head at EOF produces 400 or close"
      ~follow_up:false ~eof_after:true "incomplete request head at EOF"
      "GET /partial HTTP/1.1\r\nHost: example.test";
    case ~rule:"RFC 9112 §3: empty connection closed immediately"
      ~follow_up:false ~eof_after:true "immediate EOF with no bytes" "";
  ]

let () = List.iter run_case cases
