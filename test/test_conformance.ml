open Httpc_test_support
(* An HTTP/1.1 conformance corpus for Httpc.Client: what the caller gets
   from a server's exact bytes, and what httpc writes.

   Each case is a request, the bytes that a server sends in answer, and the
   rule of RFC 9112 (the syntax of HTTP/1.1 messages) or RFC 9110 (HTTP's
   semantics) that it checks. A second request, a GET unless the case says
   otherwise, follows the first once the server is done, on the same
   connection if the pool keeps it, to show whether the connection is
   reused and still works. The trace prints
   what the server received, what the caller got (status, headers and body,
   or the error), which connections are left open, and the client's
   counters. Each case says whether httpc conforms, whether the RFC leaves
   the choice open, or whether httpc departs from the RFC (a "DEVIATION",
   recorded with httpc's current behaviour).

   Every case runs with the server's bytes sent at once, in two pieces cut
   at each place (at sampled places for long responses), and one byte at a
   time: the traces must be the same.

   The comments compare with curl 8.20.0, run against a local server that
   sends the same bytes, where curl and httpc differ. *)

module C = Httpc.Client
module Client = C.Make (Vrun)

let ( let* ) = Vrun.bind

(* What the server does when it has received a request. *)
type action =
  | Send of string
  | Close  (** The server closes the connection. *)
  | Pause of float  (** Seconds. *)

type body = No_body | Body of string | Stream of int64 option * string list

type req = {
  meth : string;
  url : string;
  headers : (string * string) list;
  body : body;
  idempotent : bool option;
}

let get =
  {
    meth = "GET";
    url = "http://example.test/";
    headers = [];
    body = No_body;
    idempotent = None;
  }

let get_next = { get with url = "http://example.test/next" }
let post = { get with meth = "POST"; body = Body "hello" }

type verdict =
  | Conforms
  | Choice of string
      (** The RFC allows what httpc does, or leaves it open: why httpc's
          choice. *)
  | Deviation of string  (** httpc breaks the rule: how. *)

type case = {
  name : string;
  rule : string;
  verdict : verdict;
  first : req;
  next : req option;
      (** [gap] seconds after the server is done with the first. *)
  gap : float;
  greet : action list;  (** What the first connection's server does at once. *)
  script : action list list;
      (** What the server does for its n-th request, all connections
          together; then it answers {!ok_next}. *)
  show : bool;  (** Prints the bytes of each request. *)
}

let ok_next = "HTTP/1.1 200 OK\r\nContent-Length: 4\r\n\r\nnext"

let case ?(req = get) ?(next = Some get_next) ?(gap = 1.) ?(greet = [])
    ?(show = false) ?(verdict = Conforms) ~rule name script =
  { name; rule; verdict; first = req; next; gap; greet; script; show }

(* The usual case: a GET answered with [bytes]. *)
let resp ?req ?next ?verdict ?(close = false) ~rule name bytes =
  case ?req ?next ?verdict ~rule name
    [ Send bytes :: (if close then [ Close ] else []) ]

(* How the server's bytes are cut. *)
type mode = Whole | Cut of int | Bytes

let pieces mode s =
  match mode with
  | Whole -> [ s ]
  | Cut k when k > 0 && k < String.length s ->
      [ String.sub s 0 k; String.sub s k (String.length s - k) ]
  | Cut _ -> [ s ]
  | Bytes -> List.init (String.length s) (fun i -> String.make 1 s.[i])

(* The interval between two pieces: short enough that a head of 256 KiB,
   one byte at a time, stays far within the timeouts. *)
let dt = 1e-6

(* The requests that the client wrote, in [input]: each one whole, with
   its length, as httpc frames them (Content-Length or chunked). *)
let find s sub from =
  let n = String.length sub in
  let rec go i =
    if i + n > String.length s then None
    else if String.sub s i n = sub then Some i
    else go (i + 1)
  in
  go from

let request_length input =
  match find input "\r\n\r\n" 0 with
  | None -> None
  | Some i -> (
      let head = String.sub input 0 i in
      let fields =
        List.filter_map
          (fun line ->
            match String.index_opt line ':' with
            | Some j ->
                Some
                  ( String.lowercase_ascii (String.sub line 0 j),
                    String.trim
                      (String.sub line (j + 1) (String.length line - j - 1)) )
            | None -> None)
          (String.split_on_char '\n' head)
      in
      let start = i + 4 in
      match List.assoc_opt "transfer-encoding" fields with
      | Some _ ->
          (* Chunks, then the last chunk and an empty trailer section. *)
          let rec chunks pos =
            match find input "\r\n" pos with
            | None -> None
            | Some j -> (
                let line = String.sub input pos (j - pos) in
                let size =
                  match String.index_opt line ';' with
                  | Some k -> String.sub line 0 k
                  | None -> line
                in
                match int_of_string_opt ("0x" ^ String.trim size) with
                | None -> None
                | Some 0 ->
                    if String.length input >= j + 4 then Some (j + 4) else None
                | Some n ->
                    if String.length input >= j + 2 + n + 2 then
                      chunks (j + 2 + n + 2)
                    else None)
          in
          chunks start
      | None ->
          let n =
            match List.assoc_opt "content-length" fields with
            | Some v -> Option.value (int_of_string_opt v) ~default:0
            | None -> 0
          in
          if String.length input >= start + n then Some (start + n) else None)

type run = {
  log : Buffer.t;
  mutable received : int; (* requests, all connections together *)
  mutable running : int; (* scripts in progress *)
  mutable idle : (unit -> unit) list; (* waiting for no script in progress *)
  mutable conns : int;
  mutable inputs : (int * string ref) list;
      (* each connection's bytes that make no whole request yet *)
}

let add run fmt = Printf.bprintf run.log (fmt ^^ "\n")

let script_ended run =
  run.running <- run.running - 1;
  if run.running = 0 then (
    let ks = run.idle in
    run.idle <- [];
    List.iter (fun k -> k ()) ks)

(* Waits until the server has no script in progress. *)
let server_done run =
  Vrun.wait (fun k ->
      if run.running = 0 then k () else run.idle <- k :: run.idle;
      ignore)

let client_closed server =
  List.exists
    (fun so -> so.Vrun.server == server && so.Vrun.closed)
    !Vrun.sockets

let play run mode server actions =
  run.running <- run.running + 1;
  let rec go = function
    | [] -> script_ended run
    | Close :: rest ->
        Server.close server;
        go rest
    | Pause d :: rest -> Vrun.after d (fun () -> go rest)
    | Send s :: rest ->
        let rec send = function
          | [] -> go rest
          | p :: ps ->
              if client_closed server then go rest
              else (
                Server.send server p;
                if ps = [] then go rest else Vrun.after dt (fun () -> send ps))
        in
        send (pieces mode s)
  in
  go actions

let serve run mode c =
  Vrun.hosts :=
    fun _ ->
      run.conns <- run.conns + 1;
      let conn = run.conns in
      Vrun.Serve
        (fun () ->
          let input = ref "" in
          run.inputs <- (conn, input) :: run.inputs;
          let rec server =
            lazy
              (Server.raw (fun s ->
                   input := !input ^ s;
                   let rec requests () =
                     match request_length !input with
                     | None -> ()
                     | Some n ->
                         let r = String.sub !input 0 n in
                         input := String.sub !input n (String.length !input - n);
                         run.received <- run.received + 1;
                         if c.show then add run "  conn %d <- %S" conn r
                         else
                           add run "  conn %d <- %s" conn
                             (String.sub r 0 (Option.get (find r "\r\n" 0)));
                         let actions =
                           match List.nth_opt c.script (run.received - 1) with
                           | Some a -> a
                           | None -> [ Send ok_next ]
                         in
                         play run mode (Lazy.force server) actions;
                         requests ()
                   in
                   requests ()))
          in
          let server = Lazy.force server in
          if conn = 1 && c.greet <> [] then play run mode server c.greet;
          server)

(* What the caller may get as a header: a token, and a value without
   control characters but tabs. *)
let well_formed (n, v) =
  let tchar c =
    (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || String.contains "!#$%&'*+-.^_`|~" c
  in
  n <> "" && String.for_all tchar n
  && String.for_all
       (fun c -> c = '\t' || (Char.code c >= 0x20 && Char.code c <> 0x7f))
       v

let show_string s =
  if String.length s <= 64 then Printf.sprintf "%S" s
  else Printf.sprintf "%d bytes, %S..." (String.length s) (String.sub s 0 32)

let show_headers hs =
  if List.length hs > 8 then Printf.sprintf "%d headers" (List.length hs)
  else String.concat "; " (List.map (fun (n, v) -> n ^ ": " ^ show_string v) hs)

let target url =
  let base = "http://example.test/" in
  let n = String.length base in
  if String.length url >= n && String.sub url 0 n = base then
    String.sub url (n - 1) (String.length url - n + 1)
  else url

let send run client i (r : req) =
  let body : Client.body =
    match r.body with
    | No_body -> Empty
    | Body s -> String s
    | Stream (length, chunks) ->
        let chunks = ref chunks in
        Stream
          {
            length;
            next =
              (fun () ->
                match !chunks with
                | c :: rest ->
                    chunks := rest;
                    Vrun.return (Some c)
                | [] -> Vrun.return None);
          }
  in
  let label = Printf.sprintf "%d. %s %s" i r.meth (target r.url) in
  let* res =
    Client.send client ~timeout:5. ?idempotent:r.idempotent
      { meth = r.meth; url = r.url; headers = r.headers; body }
  in
  match res with
  | Error e ->
      add run "  %s: error: %s" label (C.error_to_string e);
      Vrun.return ()
  | Ok resp -> (
      List.iter
        (fun h ->
          if not (well_formed h) then
            add run "  FAILED: a header delivered: %S: %S" (fst h) (snd h))
        resp.headers;
      let* b = Client.Body.to_string resp.body in
      let head =
        Printf.sprintf "%s: %d [%s]" label resp.status
          (show_headers resp.headers)
      in
      match b with
      | Ok b ->
          add run "  %s %s" head (show_string b);
          Vrun.return ()
      | Error e ->
          add run "  %s, body: error: %s" head (C.error_to_string e);
          Vrun.return ())

let config =
  {
    C.default_config with
    tls = No_tls;
    response_timeout = 5.;
    read_timeout = 5.;
  }

let trace c mode =
  Vrun.reset ();
  let run =
    {
      log = Buffer.create 256;
      received = 0;
      running = 0;
      idle = [];
      conns = 0;
      inputs = [];
    }
  in
  let client = Client.create ~config () in
  serve run mode c;
  let pause d = Vrun.wait (fun k -> Vrun.timer () d k) in
  let finished = ref false in
  Vrun.spawn () (fun () ->
      let* () = send run client 1 c.first in
      let* () = server_done run in
      let* () = pause c.gap in
      let* () =
        match c.next with
        | Some r -> send run client 2 r
        | None -> Vrun.return ()
      in
      let* () = server_done run in
      let* () = pause 0.5 in
      let state so =
        match (so.Vrun.closed, so.Vrun.server.Server.out_closed) with
        | false, false -> "open"
        | true, false -> "closed by the client"
        | false, true -> "closed by the server"
        | true, true -> "closed"
      in
      List.iter
        (fun (conn, input) ->
          if !input <> "" then
            add run "  conn %d <- %S, no whole request" conn !input)
        (List.rev run.inputs);
      let s = Client.stats client in
      add run "  %sopened %d, reused %d, sent again %d"
        (String.concat ""
           (List.mapi
              (fun i so -> Printf.sprintf "conn %d %s; " (i + 1) (state so))
              (List.rev !Vrun.sockets)))
        s.opened s.reused s.sent_again;
      finished := true;
      Vrun.return ());
  (match Vrun.settle ~d:1000. () with
  | () -> ()
  | exception e -> add run "  FAILED: %s" (Printexc.to_string e));
  if not !finished then add run "  FAILED: the requests did not end";
  if not (List.for_all (fun so -> so.Vrun.closed) !Vrun.sockets) then
    add run "  FAILED: a connection left open";
  if !Vrun.timers <> [] then add run "  FAILED: a timer left";
  Buffer.contents run.log

(* The places to cut the server's bytes: all of them, or a sample for long
   responses. *)
let cuts c =
  let longest =
    List.fold_left
      (fun n actions ->
        List.fold_left
          (fun n -> function Send s -> max n (String.length s) | _ -> n)
          n actions)
      0 (c.greet :: c.script)
  in
  if longest <= 512 then List.init (max 0 (longest - 1)) (fun i -> i + 1)
  else
    List.sort_uniq compare
      (List.init 32 (fun i -> i + 1)
      @ List.init 32 (fun i -> longest - 1 - i)
      @ List.init 64 (fun i -> 1 + (i * (longest - 1) / 64)))

let failures = ref 0
let cases = ref 0
let deviations = ref []

let check c =
  incr cases;
  let whole = trace c Whole in
  Printf.printf "== %s\n  %s\n%s" c.name c.rule whole;
  (match c.verdict with
  | Conforms -> print_string "  conforms\n"
  | Choice why -> Printf.printf "  conforms, a choice: %s\n" why
  | Deviation what ->
      deviations := c.name :: !deviations;
      Printf.printf "  DEVIATION: %s\n" what);
  let differs = ref 0 in
  List.iter
    (fun mode ->
      let t = trace c mode in
      if t <> whole then (
        incr differs;
        if !differs = 1 then
          Printf.printf "  FAILED: %s gives:\n%s"
            (match mode with
            | Bytes -> "one byte at a time"
            | Cut k -> Printf.sprintf "cut at %d" k
            | Whole -> "")
            t))
    (Bytes :: List.map (fun k -> Cut k) (cuts c));
  let failed_check =
    try
      ignore (Str.search_forward (Str.regexp_string "FAILED") whole 0);
      true
    with Not_found -> false
  in
  if !differs > 0 || failed_check then incr failures

(* With an argument, only the cases whose name contains it. *)
let only = if Array.length Sys.argv > 1 then Some Sys.argv.(1) else None

let check c =
  if
    match only with
    | None -> true
    | Some s -> (
        match Str.search_forward (Str.regexp_string s) c.name 0 with
        | _ -> true
        | exception Not_found -> false)
  then check c

let section title l =
  if only = None then Printf.printf "\n# %s\n\n" title;
  List.iter check l

let ok = "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok"

(* A response: its status line, its header lines, and what follows the
   empty line. *)
let response ?(status = "HTTP/1.1 200 OK") hs rest =
  status ^ "\r\n"
  ^ String.concat "" (List.map (fun h -> h ^ "\r\n") hs)
  ^ "\r\n" ^ rest

let r200 hs rest = response hs rest

(* The status line *)

let () =
  section "The status line"
    [
      resp ~rule:"RFC 9112 §4: status-line" "HTTP/1.1 200 OK, for reference" ok;
      resp
        ~rule:
          "RFC 9112 §9.3: an HTTP/1.0 response without keep-alive closes the \
           connection"
        "HTTP/1.0" "HTTP/1.0 200 OK\r\nContent-Length: 2\r\n\r\nok";
      (* curl 8.20.0 fails: "Unsupported HTTP/1 subversion in response".
         httpc follows the RFC. *)
      resp
        ~rule:
          "RFC 9110 §6.2: a higher minor version is processed as the highest \
           one the recipient supports"
        "HTTP/1.2" "HTTP/1.2 200 OK\r\nContent-Length: 2\r\n\r\nok";
      (* curl 8.20.0 takes it too, as an HTTP/1.0 response: it closes the
         connection. *)
      resp
        ~rule:
          "RFC 9112 §2.3, RFC 9110 §6.2: HTTP/2 is not sent as text; a major \
           version that the client does not implement"
        ~verdict:
          (Choice
             "the RFCs say nothing a client must do. httpun reads any \
              HTTP/d.d, and takes HTTP/2.0 for HTTP/1.1: the connection is \
              reused. curl closes it, as after HTTP/1.0, which is safer; \
              failing would be safer still, since the server does not speak \
              the client's protocol")
        "HTTP/2.0 on an HTTP/1.1 connection"
        "HTTP/2.0 200 OK\r\nContent-Length: 2\r\n\r\nok";
      (* curl 8.20.0 takes it. httpc follows the grammar, which is
         better: a server that sends this is not speaking HTTP/1.1 as
         written. *)
      resp ~rule:"RFC 9112 §2.3: HTTP-name is \"HTTP\", case-sensitive"
        "a lowercase http/1.1" "http/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok";
      (* curl 8.20.0 fails too. *)
      resp ~rule:"RFC 9112 §4: status-code = 3DIGIT" "a status code of 1 digit"
        "HTTP/1.1 2 OK\r\nContent-Length: 2\r\n\r\nok";
      (* curl 8.20.0 reads the first three digits and gives 200 "ok".
         httpc follows the grammar: the line is not a status line, and
         guessing its code is not safer. *)
      resp ~rule:"RFC 9112 §4: status-code = 3DIGIT" "a status code of 4 digits"
        "HTTP/1.1 2000 OK\r\nContent-Length: 2\r\n\r\nok";
      (* curl 8.20.0 fails too: "Unsupported response code in HTTP
         response". *)
      resp
        ~rule:
          "RFC 9110 §15: values outside 100..599 are invalid; a client SHOULD \
           process them as 5xx"
        ~verdict:
          (Choice
             "the request fails as malformed, as with curl; a caller handles \
              that as it handles a 5xx")
        "status 000" "HTTP/1.1 000 X\r\nContent-Length: 2\r\n\r\nok";
      resp ~rule:"RFC 9110 §15, as for 000" ~verdict:(Choice "as for 000")
        "status 099" "HTTP/1.1 099 X\r\nContent-Length: 2\r\n\r\nok";
      (* curl 8.20.0 gives 600 too. *)
      resp ~rule:"RFC 9110 §15, as for 000"
        ~verdict:
          (Choice
             "the caller gets the status, as with curl, and can treat it as a \
              5xx")
        "status 600" "HTTP/1.1 600 X\r\nContent-Length: 2\r\n\r\nok";
      resp ~rule:"RFC 9110 §15, as for 000" ~verdict:(Choice "as for 600")
        "status 999" "HTTP/1.1 999 X\r\nContent-Length: 2\r\n\r\nok";
      resp
        ~rule:
          "RFC 9110 §15: an unknown code in range is given, for the caller to \
           treat as x00"
        "status 299" "HTTP/1.1 299 X\r\nContent-Length: 2\r\n\r\nok";
      resp ~rule:"RFC 9112 §4: reason-phrase is optional"
        "an empty reason phrase" "HTTP/1.1 200 \r\nContent-Length: 2\r\n\r\nok";
      (* curl 8.20.0 takes it. *)
      resp
        ~rule:
          "RFC 9112 §4: status-line = HTTP-version SP status-code SP [ \
           reason-phrase ]; a server MUST send the second SP"
        ~verdict:
          (Choice
             "the grammar requires the space, and httpun rejects the line; \
              curl takes it. Rejecting is safe, but fails on servers that omit \
              the space")
        "no space after the status code"
        "HTTP/1.1 200\r\nContent-Length: 2\r\n\r\nok";
      (* curl 8.20.0 fails too. *)
      resp ~rule:"RFC 9112 §4: one SP between version and status code"
        "two spaces before the status code"
        "HTTP/1.1  200 OK\r\nContent-Length: 2\r\n\r\nok";
      resp ~rule:"RFC 9112 §4: the reason phrase may hold spaces"
        "two spaces after the status code"
        "HTTP/1.1 200  OK\r\nContent-Length: 2\r\n\r\nok";
      resp ~rule:"RFC 9112 §4: reason-phrase allows obs-text, which is ignored"
        "a reason phrase in UTF-8"
        "HTTP/1.1 200 \xc3\x87a va\r\nContent-Length: 2\r\n\r\nok";
      (* curl 8.20.0 reads the LFs as line ends: 200 "ok". *)
      resp
        ~rule:
          "RFC 9112 §2.2: a recipient MAY take a bare LF for a line terminator"
        ~verdict:
          (Choice
             "httpc ends a head at CRLF CRLF only, so it waits for more and \
              the request times out; curl takes the LFs as line ends. A prompt \
              error would be better than a timeout")
        "bare LF line endings, the connection kept"
        "HTTP/1.1 200 OK\nContent-Length: 2\n\nok";
      (* curl 8.20.0 gives 200 "ok". *)
      resp ~rule:"RFC 9112 §2.2, as above"
        ~verdict:(Choice "as above, but the close ends the wait") ~close:true
        "bare LF line endings, then the connection closes"
        "HTTP/1.1 200 OK\nContent-Length: 2\n\nok";
      (* curl 8.20.0 reads the LF as a line end: 200 "ok", with the
         Content-Length, and reuses the connection. *)
      resp
        ~rule:
          "RFC 9112 §4: reason-phrase = 1*( HTAB / SP / VCHAR / obs-text ), \
           without LF; RFC 9112 §2.2: a bare LF ends a line or is invalid"
        ~verdict:
          (Deviation
             "httpun reads the reason phrase up to the CR, LF included, so the \
              Content-Length line becomes part of it: the response has no \
              length, and its body lasts until the connection closes. curl \
              sees the Content-Length. Two readers frame the response \
              differently, as in response splitting; httpun should fail on an \
              LF (or a control character) in the reason phrase")
        "a bare LF after the status line, hiding the next line"
        "HTTP/1.1 200 OK\nContent-Length: 2\r\n\r\nok";
      (* curl 8.20.0 takes it, the CR in the reason phrase, which the
         RFC allows if the CR is read as SP. Both conform; rejecting
         is simpler. *)
      resp
        ~rule:
          "RFC 9112 §2.2: a bare CR MUST be taken as invalid, or replaced by SP"
        "a bare CR in the status line"
        "HTTP/1.1 200 OK\rX: y\r\nContent-Length: 2\r\n\r\nok";
      (* curl 8.20.0 fails too: "Received HTTP/0.9 when not allowed". *)
      resp
        ~rule:
          "RFC 9112 §2.2: a server SHOULD ignore empty lines before a request \
           line; nothing allows it before a status line"
        "an empty line before the status line" ("\r\n" ^ ok);
    ]

(* Header fields *)

let () =
  section "Header fields"
    [
      (* curl 8.20.0 unfolds: X-A: "b c". *)
      resp
        ~rule:
          "RFC 9112 §5.2: a user agent MUST replace each obs-fold in a \
           response with SP"
        ~verdict:
          (Deviation
             "httpun's parser fails on the continuation line, and the request \
              fails; curl unfolds. The failure is safe, but obs-fold is \
              allowed in responses to user agents")
        "obs-fold"
        (r200 [ "X-A: b"; " c"; "Content-Length: 2" ] "ok");
      (* curl 8.20.0 takes the response. Both conform. *)
      resp
        ~rule:
          "RFC 9112 §2.2: whitespace before the first field line: reject, or \
           ignore the line"
        "a field line with leading whitespace, first"
        (r200 [ " X-A: b"; "Content-Length: 2" ] "ok");
      (* curl 8.20.0 takes it. httpc rejects it, which is better:
         whitespace before the colon has been used to smuggle fields
         past one reader and not another (RFC 9112 §5.1). *)
      resp ~rule:"RFC 9112 §5.1: no whitespace between the field name and colon"
        "whitespace before the colon"
        (r200 [ "X-A : b"; "Content-Length: 2" ] "ok");
      (* curl 8.20.0 takes the response. httpc rejects it, which is
         better: the line is no field. *)
      resp ~rule:"RFC 9110 §5.1: field-name = token" "an empty field name"
        (r200 [ ": b"; "Content-Length: 2" ] "ok");
      (* curl 8.20.0 gives the field to the caller. *)
      resp ~rule:"RFC 9110 §5.1: field-name = token"
        ~verdict:
          (Choice
             "the whole response fails, rather than give the caller a name \
              that is not a token; curl gives it")
        "a field name with a character that a token does not allow"
        (r200 [ "X{a}: b"; "Content-Length: 2" ] "ok");
      (* curl 8.20.0 gives the field. *)
      resp ~rule:"RFC 9110 §5.1: field-name = token, in ASCII"
        ~verdict:(Choice "as above") "a field name in UTF-8"
        (r200 [ "X-\xc3\xa9: b"; "Content-Length: 2" ] "ok");
      (* curl 8.20.0 fails too: "Nul byte in header". *)
      resp
        ~rule:
          "RFC 9110 §5.5: CR, LF and NUL in a value: MUST reject the message \
           or replace them with SP"
        "a NUL in a value"
        (r200 [ "X-A: b\000c"; "Content-Length: 2" ] "ok");
      (* curl 8.20.0 gives it. *)
      resp
        ~rule:
          "RFC 9110 §5.5: other control characters are invalid, and MAY be kept"
        ~verdict:
          (Choice
             "the response fails, rather than give the caller a control \
              character it may copy on; curl gives it")
        "a control character (0x01) in a value"
        (r200 [ "X-A: b\001c"; "Content-Length: 2" ] "ok");
      (* curl 8.20.0 gives the field. *)
      resp ~rule:"RFC 9110 §5.5, as above" ~verdict:(Choice "as above")
        "DEL in a value"
        (r200 [ "X-A: b\127c"; "Content-Length: 2" ] "ok");
      resp ~rule:"RFC 9110 §5.5: field-vchar, SP and HTAB" "a tab in a value"
        (r200 [ "X-A: b\tc"; "Content-Length: 2" ] "ok");
      resp ~rule:"RFC 9110 §5.5: obs-text (0x80 to 0xff) is allowed"
        "bytes from 0x80 in a value"
        (r200 [ "X-A: caf\xc3\xa9 \xff"; "Content-Length: 2" ] "ok");
      (* curl 8.20.0 takes the response. Both conform; rejecting is
         simpler. *)
      resp
        ~rule:
          "RFC 9112 §2.2: a bare CR MUST be taken as invalid, or replaced by SP"
        "a bare CR in a value"
        (r200 [ "X-A: b\rc"; "Content-Length: 2" ] "ok");
      resp
        ~rule:"RFC 9110 §5.5: whitespace around a value is not part of it (OWS)"
        "spaces and tabs around a value"
        (r200 [ "X-A: \t b c \t "; "Content-Length: 2" ] "ok");
      resp ~rule:"RFC 9112 §5: OWS after the colon is optional"
        "no space after the colon"
        (r200 [ "X-A:b"; "Content-Length:2" ] "ok");
      resp ~rule:"RFC 9110 §5.5: a value may be empty" "an empty value"
        (r200 [ "X-A:"; "X-B: "; "Content-Length: 2" ] "ok");
      resp
        ~rule:
          "RFC 9110 §5.2, §5.3: field lines of the same name, in order; names \
           are case-insensitive"
        "repeated fields, names in any case"
        (r200 [ "X-A: 1"; "x-a: 2"; "X-a: 3"; "Content-Length: 2" ] "ok");
      (* curl 8.20.0 fails: "A value or data field grew larger than
         allowed", as it limits each field line to 100 KiB. httpc
         limits the head as a whole. *)
      resp
        ~rule:
          "RFC 9110 §5.4: a recipient may limit lines; 100 KiB is under \
           httpc's limit"
        "a value of 100 KiB"
        (r200 [ "X-A: " ^ String.make 102400 'a'; "Content-Length: 2" ] "ok");
      resp ~rule:"RFC 9110 §5.4: no limit on the number of fields under the cap"
        "2000 fields"
        (r200
           (List.init 2000 (fun i -> Printf.sprintf "X-%d: %d" i i)
           @ [ "Content-Length: 2" ])
           "ok");
      (* curl 8.20.0 fails on this one too, for its line of more than
         100 KiB. *)
      resp
        ~rule:
          "RFC 9110 §5.4: a client may limit the head; httpc's limit is 256 \
           KiB, empty line included"
        "a head of 256 KiB exactly"
        (let fixed = String.length (r200 [ "X-A: "; "Content-Length: 2" ] "") in
         r200
           [ "X-A: " ^ String.make (262144 - fixed) 'a'; "Content-Length: 2" ]
           "ok");
      resp ~rule:"RFC 9110 §5.4, as above" "a head of 256 KiB and one byte"
        (let fixed = String.length (r200 [ "X-A: "; "Content-Length: 2" ] "") in
         r200
           [ "X-A: " ^ String.make (262145 - fixed) 'a'; "Content-Length: 2" ]
           "ok");
    ]

(* The length of the body: Content-Length *)

let cl v = r200 [ "Content-Length: " ^ v ] "ok"

let () =
  section "Content-Length"
    [
      resp ~rule:"RFC 9112 §6.3 (6): the decimal value is the length"
        "Content-Length: 2" (cl "2");
      resp ~rule:"RFC 9112 §6.3 (6)" "Content-Length: 0"
        (r200 [ "Content-Length: 0" ] "");
      resp ~rule:"RFC 9110 §8.6: Content-Length = 1*DIGIT" "leading zeros (002)"
        (cl "002");
      (* curl 8.20.0 fails on this value, and on the invalid ones below,
         but the one beyond 64 bits: "Invalid Content-Length". *)
      resp
        ~rule:
          "RFC 9112 §6.3 (5): an invalid Content-Length: the user agent MUST \
           close the connection and discard the response"
        "a sign (+2)" (cl "+2");
      resp ~rule:"RFC 9112 §6.3 (5), as above" "negative (-2)" (cl "-2");
      resp ~rule:"RFC 9112 §6.3 (5), as above" "hexadecimal (0x2)" (cl "0x2");
      resp ~rule:"RFC 9112 §6.3 (5), as above" "an underscore (0_2)" (cl "0_2");
      (* curl 8.20.0 ignores this Content-Length, reads until the
         connection closes, and gives "ok" once its timeout ends the
         wait. httpc follows the RFC: the framing is invalid. *)
      resp
        ~rule:
          "RFC 9112 §6.3 (5), RFC 9110 §8.6: a recipient MUST anticipate large \
           numerals and avoid overflows"
        "beyond 64 bits"
        (cl "99999999999999999999");
      resp ~rule:"RFC 9112 §8: a message cut short is incomplete" ~close:true
        "2^63 - 1 bytes announced, then the connection closes"
        (cl "9223372036854775807");
      (* curl 8.20.0 takes 2. *)
      resp
        ~rule:
          "RFC 9110 §8.6: a recipient MAY reject \"2, 2\" or take 2; RFC 9112 \
           §6.3 (5) describes taking 2"
        ~verdict:
          (Choice
             "httpc rejects it, which RFC 9110 allows; curl takes 2. RFC \
              9112's rule reads as taking it")
        "a list of the same value (2, 2)" (cl "2, 2");
      resp ~rule:"RFC 9112 §6.3 (5): invalid" "a list of two values (2, 3)"
        (cl "2, 3");
      resp ~rule:"RFC 9110 §8.6: MAY take duplicates of the same value"
        "two Content-Length lines, the same value"
        (r200 [ "Content-Length: 2"; "Content-Length: 2" ] "ok");
      resp ~rule:"RFC 9112 §6.3 (5): invalid"
        "two Content-Length lines, different values"
        (r200 [ "Content-Length: 2"; "Content-Length: 3" ] "ok");
      resp ~rule:"RFC 9110 §5.5: OWS around the value" "spaces around the value"
        (cl "  2 \t");
      resp ~rule:"RFC 9112 §6.3 (5): invalid" "two numbers (2 2)" (cl "2 2");
      resp ~rule:"RFC 9112 §6.3 (5): invalid" "an empty value" (cl "");
      resp ~rule:"RFC 9112 §8: a message cut short is incomplete" ~close:true
        "a body shorter than announced, then the connection closes"
        (r200 [ "Content-Length: 5" ] "ok");
      resp ~rule:"RFC 9112 §8, and the read timeout"
        "a body shorter than announced, the connection kept"
        (r200 [ "Content-Length: 5" ] "ok");
      (* curl 8.20.0 gives "ok" too, and opens a new connection for the
         next request. *)
      resp
        ~rule:
          "RFC 9112 §6.3 (6): the body ends at the length; the bytes after it \
           are no response to any request"
        "a body longer than announced"
        (r200 [ "Content-Length: 2" ] "okEXTRA");
    ]

(* The length of the body: Transfer-Encoding *)

let chunked_ok = "2\r\nok\r\n0\r\n\r\n"

let () =
  section "Transfer-Encoding"
    [
      resp ~rule:"RFC 9112 §6.3 (4), §7.1: chunked" "chunked"
        (r200 [ "Transfer-Encoding: chunked" ] chunked_ok);
      resp ~rule:"RFC 9112 §7: transfer-coding names are case-insensitive"
        "Chunked, capitalised"
        (r200 [ "Transfer-Encoding: Chunked" ] chunked_ok);
      (* curl 8.20.0 fails: "A Transfer-Encoding (gzip) was listed
         after chunked". httpc follows the RFC, and gives the bytes as
         they came; failing, as curl does, would be safer. *)
      resp
        ~rule:
          "RFC 9112 §6.3 (4): chunked not last, in a response: the body lasts \
           until the connection closes"
        ~close:true "chunked, gzip"
        (r200 [ "Transfer-Encoding: chunked, gzip" ] chunked_ok);
      (* curl 8.20.0 fails: "Unsolicited Transfer-Encoding (gzip)
         found". *)
      resp
        ~rule:
          "RFC 9112 §6.3 (4): chunked last: the body is the chunked data, \
           decoded"
        ~close:true
        ~verdict:
          (Deviation
             "httpun takes chunked only when the last Transfer-Encoding line \
              is exactly \"chunked\", not when chunked ends a list: the body \
              then lasts until the connection closes, and the caller gets the \
              chunks' framing as data. curl fails, since it was not asked to \
              decode gzip; decoding the chunks, then failing or giving the \
              gzip bytes, would follow the RFC")
        "gzip, chunked"
        (r200 [ "Transfer-Encoding: gzip, chunked" ] chunked_ok);
      (* curl 8.20.0 fails: "Unsolicited Transfer-Encoding (gzip)
         found". httpc decodes the chunks and gives the body still in
         gzip, which the caller can tell only from the Transfer-
         Encoding field. curl is safer; httpc follows the framing
         rule. *)
      resp ~rule:"RFC 9110 §5.3: field lines combine into a list, in order"
        "two lines, gzip then chunked"
        (r200
           [ "Transfer-Encoding: gzip"; "Transfer-Encoding: chunked" ]
           chunked_ok);
      (* curl 8.20.0 fails: "Unsolicited Transfer-Encoding (gzip)
         found". httpc reads until the connection closes, as the RFC
         says, and gives the bytes as they came; failing, as curl
         does, would be safer. *)
      resp ~rule:"RFC 9112 §6.3 (4): chunked not last" ~close:true
        "two lines, chunked then gzip"
        (r200
           [ "Transfer-Encoding: chunked"; "Transfer-Encoding: gzip" ]
           chunked_ok);
      (* curl 8.20.0 fails: "Unsolicited Transfer-Encoding (x-unknown)
         found". httpc reads until the connection closes, as the RFC
         says, and gives the bytes as they came, still coded; failing,
         as curl does, would be safer. *)
      resp
        ~rule:
          "RFC 9112 §6.3 (4): an unknown coding, without chunked: until the \
           connection closes"
        ~close:true "an unknown coding"
        (r200 [ "Transfer-Encoding: x-unknown" ] "raw bytes");
      (* curl 8.20.0 ignores the Content-Length, decodes the chunks, and
         reuses the connection too. *)
      resp
        ~rule:
          "RFC 9112 §6.3 (3): Transfer-Encoding overrides Content-Length; such \
           a message ought to be handled as an error"
        ~verdict:
          (Choice
             "httpc decodes the chunks and keeps the connection, as curl does; \
              closing it after the response would be safer against smuggling")
        "chunked and Content-Length"
        (r200
           [ "Content-Length: 100"; "Transfer-Encoding: chunked" ]
           chunked_ok);
      resp ~rule:"RFC 9112 §6.3 (3), the other order"
        ~verdict:(Choice "as above") "Content-Length after chunked"
        (r200 [ "Transfer-Encoding: chunked"; "Content-Length: 1" ] chunked_ok);
      (* curl 8.20.0 ignores the empty Transfer-Encoding, and gives
         the 2 bytes that Content-Length says. *)
      resp
        ~rule:
          "RFC 9112 §6.3 (3), (4): a Transfer-Encoding present, without chunked"
        ~close:true
        ~verdict:
          (Choice
             "an empty Transfer-Encoding counts as one, and the body lasts \
              until the connection closes; curl ignores it and uses \
              Content-Length. Failing would be safer than either")
        "an empty Transfer-Encoding, and Content-Length"
        (r200 [ "Transfer-Encoding:"; "Content-Length: 2" ] "okEXTRA");
      resp
        ~rule:
          "RFC 9112 §6.1: an HTTP/1.0 message with Transfer-Encoding: the \
           framing is faulty, and the connection MUST close after it"
        "chunked on HTTP/1.0"
        (response ~status:"HTTP/1.0 200 OK"
           [ "Transfer-Encoding: chunked" ]
           chunked_ok);
      (* curl 8.20.0 decodes the chunks, and reuses the connection too. *)
      resp ~rule:"RFC 9112 §6.1, as above, with keep-alive"
        ~verdict:
          (Deviation
             "httpun decodes the chunks and keeps the connection, as for \
              HTTP/1.1, as curl does; the RFC says to close it")
        "chunked on HTTP/1.0, with keep-alive"
        (response ~status:"HTTP/1.0 200 OK"
           [ "Connection: keep-alive"; "Transfer-Encoding: chunked" ]
           chunked_ok);
    ]

(* Chunked bodies *)

let chunked body = r200 [ "Transfer-Encoding: chunked" ] body

let () =
  section "The chunked coding"
    [
      resp ~rule:"RFC 9112 §7.1.1: unknown chunk extensions are ignored"
        "chunk extensions"
        (chunked "1;a=b\r\no\r\n1;c\r\nk\r\n0;d=e\r\n\r\n");
      resp ~rule:"RFC 9112 §7.1.1: chunk-ext-val = token / quoted-string"
        "a quoted extension, with ; and spaces"
        (chunked "2;a=\"x;y z\"\r\nok\r\n0\r\n\r\n");
      resp ~rule:"RFC 9112 §7.1.1: BWS around ;" "spaces around ;"
        (chunked "2 ; a=b\r\nok\r\n0\r\n\r\n");
      resp ~rule:"RFC 9112 §7.1: chunk-size = 1*HEXDIG" "uppercase hex"
        (chunked ("A\r\n" ^ String.make 10 'x' ^ "\r\n0\r\n\r\n"));
      resp ~rule:"RFC 9112 §7.1: 1*HEXDIG" "leading zeros"
        (chunked "0002\r\nok\r\n000\r\n\r\n");
      resp
        ~rule:"RFC 9112 §7.1: recipients MUST prevent overflows of chunk sizes"
        "a chunk size beyond 64 bits"
        (chunked "fffffffffffffffffffffff\r\nok\r\n0\r\n\r\n");
      resp ~rule:"RFC 9112 §8: a message cut short is incomplete" ~close:true
        "a chunk size of 2^63 - 1, then the connection closes"
        (chunked "7fffffffffffffff\r\nok");
      resp ~rule:"RFC 9112 §7.1: 1*HEXDIG" "a negative chunk size"
        (chunked "-2\r\nok\r\n0\r\n\r\n");
      resp ~rule:"RFC 9112 §7.1: 1*HEXDIG" "a chunk size in 0x form"
        (chunked "0x2\r\nok\r\n0\r\n\r\n");
      resp ~rule:"RFC 9112 §7.1: an empty chunk size" "an empty chunk size"
        (chunked "\r\nok\r\n0\r\n\r\n");
      resp ~rule:"RFC 9112 §7.1: chunk = chunk-size CRLF chunk-data CRLF"
        "a chunk longer than its size"
        (chunked "2\r\nokX\r\n0\r\n\r\n");
      resp ~rule:"RFC 9112 §7.1: chunk-data CRLF" "no CRLF after a chunk"
        (chunked "2\r\nok0\r\n\r\n");
      resp ~rule:"RFC 9112 §7.1.2: a trailer section, not given to the caller"
        "trailers"
        (chunked "2\r\nok\r\n0\r\nX-T: 1\r\nX-U: 2\r\n\r\n");
      (* curl 8.20.0 takes the bare LFs: "ok". *)
      resp
        ~rule:
          "RFC 9112 §2.2: a recipient MAY take a bare LF for a line terminator"
        ~verdict:
          (Choice "the body fails at the bare LF; curl takes it as a line end")
        "bare LF in the chunked framing" (chunked "2\nok\n0\n\n");
      resp ~rule:"RFC 9112 §8: a message cut short is incomplete" ~close:true
        "no last chunk, then the connection closes" (chunked "2\r\nok\r\n");
      resp ~rule:"RFC 9112 §8: a message cut short is incomplete" ~close:true
        "no empty line after the last chunk, then the connection closes"
        (chunked "2\r\nok\r\n0\r\n");
      resp ~rule:"RFC 9112 §7.1: no chunk, only the last one" "an empty body"
        (chunked "0\r\n\r\n");
      resp
        ~rule:
          "RFC 9112 §6.3 (8): no length: the body lasts until the connection \
           closes"
        ~close:true "no Content-Length, no Transfer-Encoding"
        (r200 [] "until the end");
      resp ~rule:"RFC 9112 §6.3 (8), and the read timeout"
        "no Content-Length, no Transfer-Encoding, the connection kept"
        (r200 [] "until the end");
    ]

(* Responses without a body, whatever their fields say *)

let head = { get with meth = "HEAD" }

let () =
  section "Responses without a body"
    [
      resp ~req:head
        ~rule:"RFC 9112 §6.3 (1): a response to HEAD ends at its empty line"
        "HEAD, with Content-Length"
        (r200 [ "Content-Length: 5" ] "");
      resp ~req:head ~rule:"RFC 9112 §6.3 (1)" "HEAD, with chunked"
        (r200 [ "Transfer-Encoding: chunked" ] "");
      (* curl 8.20.0 reads no body, ignores the bytes, and closes the
         connection. *)
      resp ~req:head
        ~rule:
          "RFC 9112 §6.3 (1): the bytes after the empty line are no response \
           to any request"
        "HEAD, with a body anyway"
        (r200 [ "Content-Length: 5" ] "hello");
      resp ~rule:"RFC 9110 §15.3.5: a 204 ends at its empty line"
        "204, with Content-Length"
        (response ~status:"HTTP/1.1 204 No Content" [ "Content-Length: 5" ] "");
      resp ~rule:"RFC 9110 §15.3.5, as above" "204, with a body anyway"
        (response ~status:"HTTP/1.1 204 No Content" [ "Content-Length: 5" ]
           "hello");
      resp ~rule:"RFC 9110 §15.4.5: a 304 ends at its empty line"
        "304, with Content-Length"
        (response ~status:"HTTP/1.1 304 Not Modified" [ "Content-Length: 5" ] "");
      resp ~rule:"RFC 9110 §15.4.5, as above" "304, with a body anyway"
        (response ~status:"HTTP/1.1 304 Not Modified" [ "Content-Length: 5" ]
           "hello");
      resp
        ~rule:
          "RFC 9112 §6.3 (1): the length of a 304 does not depend on its \
           Content-Length"
        "304, with two Content-Lengths that differ"
        (response ~status:"HTTP/1.1 304 Not Modified"
           [ "Content-Length: 5"; "Content-Length: 6" ]
           "");
      (* What happens when the extra bytes come once the next request is
         written: they are read as the beginning of its response. *)
      case
        ~rule:
          "RFC 9110 §15.4.5: a 304 has no body; bytes that follow, late, are \
           read as the next response"
        "304, with a body that comes after the next request"
        [
          [
            Send
              (response ~status:"HTTP/1.1 304 Not Modified"
                 [ "Content-Length: 5" ] "");
          ];
          [ Send ("hello" ^ ok_next) ];
        ];
    ]

(* Interim responses *)

let () =
  section "Interim responses (1xx)"
    [
      resp ~rule:"RFC 9110 §15.2: a client MUST parse 1xx it does not expect"
        "100 Continue, unasked"
        ("HTTP/1.1 100 Continue\r\n\r\n" ^ ok);
      resp ~rule:"RFC 9110 §15.2: a user agent MAY ignore unexpected 1xx"
        "103 Early Hints, with fields"
        ("HTTP/1.1 103 Early Hints\r\nLink: </a.css>; rel=preload\r\n\r\n" ^ ok);
      resp ~rule:"RFC 9110 §15.2: one or more 1xx" "100, 102 and 103"
        ("HTTP/1.1 100 Continue\r\n\
          \r\n\
          HTTP/1.1 102 Processing\r\n\
          \r\n\
          HTTP/1.1 103 Early Hints\r\n\
          \r\n" ^ ok);
      resp ~rule:"RFC 9110 §15.2: an unknown 1xx is a 1xx" "199"
        ("HTTP/1.1 199 X\r\n\r\n" ^ ok);
      (* curl 8.20.0 takes them all, and gives the 200. httpc caps
         them, so that a server cannot keep a request waiting with
         them. *)
      resp ~rule:"RFC 9110 §15.2: a client may limit them; httpc drops up to 16"
        "17 interim responses"
        (String.concat ""
           (List.init 17 (fun _ -> "HTTP/1.1 100 Continue\r\n\r\n"))
        ^ ok);
      (* curl 8.20.0 fails too: "Invalid status line". *)
      resp ~rule:"RFC 9110 §15.2: a 1xx ends at its empty line, without content"
        "100 with a Content-Length and a body"
        ("HTTP/1.1 100 Continue\r\nContent-Length: 5\r\n\r\nhello" ^ ok);
      (* curl 8.20.0 does the same: it gives the 200. *)
      resp ~rule:"RFC 9112 §4: status-code = 3DIGIT"
        ~verdict:
          (Deviation
             "httpc's check for an interim response (is_interim, in \
              connection.ml) reads three digits after \"HTTP/1.x \" and not \
              what follows, so it drops this line as a 100 and gives the 200 \
              after it, as curl does. The response should fail, as with \
              \"HTTP/1.1 2000\"")
        "a status of 4 digits, starting with 1"
        ("HTTP/1.1 1000 X\r\n\r\n" ^ ok);
      (* curl 8.20.0 drops it too, and gives the 200. *)
      resp
        ~rule:
          "RFC 9112 §4: the SP after the status code is required, as in a \
           final response"
        ~verdict:
          (Choice
             "httpc drops an interim response without the SP, but fails a \
              final one without it: lenient for what it drops")
        "100 without the space after the code"
        ("HTTP/1.1 100\r\n\r\n" ^ ok);
      (* curl 8.20.0 gives the 101, then waits for more until its timeout,
         and opens a new connection for the next request. *)
      resp
        ~rule:
          "RFC 9110 §7.8: a server MUST NOT switch to a protocol the client \
           did not ask for"
        ~verdict:
          (Deviation
             "the caller gets the 101 with an empty body, and the connection \
              stays in the pool, though httpun has handed it over (its request \
              is Upgraded): the next request on it is never written, and fails \
              at its timeout. Until httpc hands connections over, a 101 should \
              fail the request and close the connection")
        "101 Switching Protocols, without an Upgrade request"
        "HTTP/1.1 101 Switching Protocols\r\n\
         Upgrade: x\r\n\
         Connection: upgrade\r\n\
         \r\n";
    ]

(* The connection *)

let () =
  section "Connection management"
    [
      resp
        ~rule:
          "RFC 9112 §9.6: a client that receives close MUST send no further \
           request on the connection, and close it"
        "Connection: close, the server keeps the connection"
        (r200 [ "Connection: close"; "Content-Length: 2" ] "ok");
      resp ~rule:"RFC 9112 §9.6" ~close:true
        "Connection: close, and the server closes"
        (r200 [ "Connection: close"; "Content-Length: 2" ] "ok");
      (* curl 8.20.0 closes the connection. *)
      resp ~rule:"RFC 9110 §7.6.1: connection options are case-insensitive"
        ~verdict:
          (Deviation
             "httpun matches the value \"close\" exactly \
              (Message.persistent_connection), so the connection is reused \
              after \"Close\"; curl closes it")
        "Connection: Close"
        (r200 [ "Connection: Close"; "Content-Length: 2" ] "ok");
      (* curl 8.20.0 closes the connection. *)
      resp ~rule:"RFC 9110 §7.6.1: Connection is a list of options"
        ~verdict:
          (Deviation
             "httpun does not read the value as a list, and reuses the \
              connection; curl closes it")
        "Connection: keep-alive, close"
        (r200 [ "Connection: keep-alive, close"; "Content-Length: 2" ] "ok");
      (* curl 8.20.0 closes the connection. *)
      resp ~rule:"RFC 9110 §5.3: two lines are one list"
        ~verdict:
          (Deviation
             "httpun reads the last Connection line only, and reuses the \
              connection; curl closes it")
        "Connection: close, then Connection: keep-alive"
        (r200
           [
             "Connection: close"; "Connection: keep-alive"; "Content-Length: 2";
           ]
           "ok");
      resp ~rule:"RFC 9112 §9.3 (4): HTTP/1.0 without keep-alive closes"
        "HTTP/1.0, the server keeps the connection"
        (response ~status:"HTTP/1.0 200 OK" [ "Content-Length: 2" ] "ok");
      resp ~rule:"RFC 9112 §9.3 (3): HTTP/1.0 with keep-alive may persist"
        "HTTP/1.0, Connection: keep-alive"
        (response ~status:"HTTP/1.0 200 OK"
           [ "Connection: keep-alive"; "Content-Length: 2" ]
           "ok");
      (* curl 8.20.0 reuses the connection. *)
      resp
        ~rule:
          "RFC 9112 §9.3 (3): the client may honour keep-alive; options are \
           case-insensitive"
        ~verdict:
          (Choice
             "httpun matches \"keep-alive\" exactly, so the connection closes \
              after \"Keep-Alive\", the usual spelling; that is allowed, but \
              loses the reuse. curl reuses it")
        "HTTP/1.0, Connection: Keep-Alive"
        (response ~status:"HTTP/1.0 200 OK"
           [ "Connection: Keep-Alive"; "Content-Length: 2" ]
           "ok");
      resp
        ~rule:
          "RFC 9112 §9.5: a server closes idle connections after a time; \
           DESIGN.md: httpc closes them a second before the server's \
           Keep-Alive timeout"
        "Keep-Alive: timeout=1"
        (r200 [ "Keep-Alive: timeout=1"; "Content-Length: 2" ] "ok");
      resp ~rule:"RFC 9112 §9.5: a server may close an idle connection"
        ~close:true "the server closes once the response is sent" ok;
      case
        ~rule:
          "RFC 9112 §9.3.1, RFC 9110 §9.2.2: an idempotent request may be sent \
           again after the connection closed"
        "the server closes as a GET comes on a reused connection"
        [ [ Send ok ]; [ Close ] ];
      case ~next:(Some post)
        ~rule:
          "RFC 9110 §9.2.2: a client SHOULD NOT retry a non-idempotent request \
           on its own"
        "the server closes as a POST comes on a reused connection"
        [ [ Send ok ]; [ Close ] ];
      case
        ~next:(Some { post with idempotent = Some true })
        ~rule:
          "RFC 9110 §9.2.2: unless the client knows it is idempotent \
           (idempotent:true)"
        "the same, with a POST said to be idempotent" [ [ Send ok ]; [ Close ] ];
      case
        ~next:(Some { get_next with meth = "PUT"; body = Body "hello" })
        ~rule:"RFC 9110 §9.2.2: PUT is idempotent" "the same, with a PUT"
        [ [ Send ok ]; [ Close ] ];
      case
        ~next:
          (Some
             {
               get_next with
               meth = "PUT";
               body = Stream (Some 5L, [ "hel"; "lo" ]);
             })
        ~rule:"DESIGN.md: a streamed body is not sent again"
        "the same, with a PUT whose body is streamed" [ [ Send ok ]; [ Close ] ];
      case ~next:(Some post) ~gap:6.
        ~rule:
          "DESIGN.md: a POST goes on a connection idle for more than 5 s \
           (non_idempotent_reuse) only if it is new"
        "a POST after 6 s idle" [ [ Send ok ] ];
      (* The response starts, and the connection closes: the request was
         processed, at least in part, and its response is incomplete (RFC
         9112 §8). *)
      case
        ~rule:
          "RFC 9112 §8: an incomplete response; RFC 9110 §9.2.2: the GET may \
           be sent again"
        ~verdict:
          (Choice
             "the connection reports a head that httpun did not take whole as \
              closed before any byte of the response, so the GET is sent \
              again, and the error, when there is one, says the connection \
              closed before the response. Sending a GET again is allowed; the \
              error's wording is not right")
        "the server closes in the status line of a response on a reused \
         connection"
        [ [ Send ok ]; [ Send "HTTP/1.1 20"; Close ] ];
      case ~next:(Some post) ~rule:"RFC 9112 §8: an incomplete response"
        ~verdict:
          (Deviation
             "the error says \"the connection closed before the response\" \
              (Closed_before_response), though the server sent part of it: \
              connection.ml decides from the bytes httpun took (codec_read), \
              and httpun takes none of a status line cut short. The caller, \
              told nothing came back, may think the server never saw the \
              request. It should be a malformed response")
        "the same, with a POST"
        [ [ Send ok ]; [ Send "HTTP/1.1 20"; Close ] ];
      case
        ~rule:
          "DESIGN.md: a request is sent again only on a connection that had \
           carried requests"
        "the server closes as the first GET comes" [ [ Close ] ];
      case ~rule:"RFC 9112 §8: a message cut short is incomplete"
        "the server closes after the head"
        [ [ Send (r200 [ "Content-Length: 2" ] ""); Close ] ];
      (* The server sends a response as the connection opens, and its answer
         to the request 10 ms later. The client takes the first for the
         request's: it cannot tell them apart, and in this runner the
         request is written before the first bytes are read. The second is
         then no answer to any request. *)
      case ~greet:[ Send ok ]
        ~rule:
          "RFC 9112 §9.2: responses answer the requests in order; data on a \
           connection without a request in progress is no response"
        "a response sent as the connection opens"
        [ [ Pause 0.01; Send ok_next ] ];
      case
        ~rule:
          "RFC 9112 §9.2: data on a connection without a request in progress \
           MUST NOT be taken for a response, and the client SHOULD close the \
           connection"
        "an unsolicited response on an idle connection"
        [ [ Send ok; Pause 0.5; Send ok ] ];
      resp ~rule:"RFC 9112 §9.2: as above, with the bytes after a response"
        "a second response, unasked, in the same write" (ok ^ ok);
    ]

(* The request: what httpc writes *)

let req ?(meth = "GET") ?(url = "http://example.test/") ?(headers = [])
    ?(body = No_body) () =
  { meth; url; headers; body; idempotent = None }

let no_content = "HTTP/1.1 204 No Content\r\n\r\n"

let sent ?(verdict = Conforms) ~rule name r =
  case ~req:r ~next:None ~show:true ~verdict ~rule name [ [ Send no_content ] ]

let () =
  section "Requests"
    [
      (* curl 8.20.0 sends no Content-Length with a GET, and sends
         User-Agent and Accept. *)
      sent
        ~rule:
          "RFC 9110 §8.6: a user agent SHOULD NOT send Content-Length when \
           there is no content and the method does not anticipate any"
        ~verdict:
          (Deviation
             "httpc sends \"Content-Length: 0\" with every request without a \
              body, GET, HEAD, DELETE, OPTIONS and TRACE included (the body \
              Empty becomes `Fixed 0L in client.ml); curl sends none")
        "GET" (req ());
      sent
        ~rule:
          "RFC 9110 §10.1.5: a user agent SHOULD send User-Agent, unless \
           configured not to"
        ~verdict:
          (Choice
             "httpc sends no User-Agent of its own, as the GET above shows; \
              the program, which is the user agent, may give one. curl sends \
              its own")
        "no User-Agent" (req ());
      sent ~rule:"RFC 9110 §8.6, as above" ~verdict:(Deviation "as for GET")
        "HEAD" (req ~meth:"HEAD" ());
      sent ~rule:"RFC 9110 §8.6, as above" ~verdict:(Deviation "as for GET")
        "DELETE" (req ~meth:"DELETE" ());
      sent ~rule:"RFC 9110 §8.6, as above" ~verdict:(Deviation "as for GET")
        "OPTIONS" (req ~meth:"OPTIONS" ());
      sent ~rule:"RFC 9110 §8.6, as above" ~verdict:(Deviation "as for GET")
        "TRACE" (req ~meth:"TRACE" ());
      sent
        ~rule:
          "RFC 9112 §3.2.3: CONNECT's request target is the authority-form \
           (host:port)"
        ~verdict:
          (Deviation
             "httpc sends the origin-form, \"/\", where a client MUST send the \
              host and port. Proxies, and with them CONNECT, are not supported \
              yet (TODO.md); until they are, httpc could refuse the method")
        "CONNECT"
        (req ~meth:"CONNECT" ~url:"http://example.test:443" ());
      sent
        ~rule:
          "RFC 9110 §8.6: SHOULD send Content-Length when the method defines a \
           meaning for content"
        "POST, with a body"
        (req ~meth:"POST" ~body:(Body "hello") ());
      sent ~rule:"RFC 9110 §8.6, as above" "POST, with an empty body"
        (req ~meth:"POST" ());
      sent ~rule:"RFC 9110 §8.6: a streamed body of known length"
        "PUT, a streamed body with its length"
        (req ~meth:"PUT" ~body:(Stream (Some 5L, [ "hel"; "lo" ])) ());
      (* curl 8.20.0 also sends chunked on a new connection. *)
      sent
        ~rule:
          "RFC 9112 §7.1: chunked; RFC 9112 §6.1: a client MUST NOT send \
           Transfer-Encoding unless it knows the server handles HTTP/1.1"
        ~verdict:
          (Choice
             "httpc sends chunked on a new connection, before it knows the \
              server's version, as curl does")
        "PATCH, a streamed body without length"
        (req ~meth:"PATCH" ~body:(Stream (None, [ "hel"; "lo" ])) ());
      sent ~rule:"RFC 9112 §7.1: a chunk of size 0 is the last one"
        "a streamed body with an empty piece"
        (req ~meth:"POST" ~body:(Stream (None, [ "hel"; ""; "lo" ])) ());
      sent ~rule:"RFC 9112 §6.2: the body has the announced length"
        "a streamed body shorter than its length"
        (req ~meth:"POST" ~body:(Stream (Some 5L, [ "hel" ])) ());
      sent ~rule:"RFC 9112 §6.2, as above"
        "a streamed body longer than its length"
        (req ~meth:"POST" ~body:(Stream (Some 5L, [ "hel"; "lo!!" ])) ());
      sent
        ~rule:
          "client.mli: Content-Length and Transfer-Encoding are httpc's to set"
        "the caller's Content-Length and Transfer-Encoding"
        (req ~meth:"POST"
           ~headers:
             [ ("Content-Length", "99"); ("Transfer-Encoding", "chunked") ]
           ~body:(Body "hello") ());
      sent ~rule:"RFC 9110 §7.2: Host, which the caller may give"
        "the caller's Host"
        (req ~headers:[ ("host", "other.test") ] ());
      sent
        ~rule:
          "RFC 9112 §3.2: a server MUST reject a request with two Host lines"
        ~verdict:
          (Choice
             "httpc sends the caller's headers as they are, two Host lines \
              included")
        "two Host headers from the caller"
        (req ~headers:[ ("Host", "a.test"); ("Host", "b.test") ] ());
      sent ~rule:"RFC 9112 §3.2.1: origin-form, \"/\" for an empty path"
        "a URL without a path"
        (req ~url:"http://example.test" ());
      sent
        ~rule:
          "RFC 9112 §3.2.1: origin-form = absolute-path [ \"?\" query ], \
           without the fragment"
        "a query and a fragment"
        (req ~url:"http://example.test?a=b&c=%20#frag" ());
      sent ~rule:"RFC 9110 §7.2: Host = uri-host [ \":\" port ]"
        "a port in the URL"
        (req ~url:"http://example.test:8080/x" ());
      sent ~rule:"RFC 9110 §7.2" "the default port, written"
        (req ~url:"http://example.test:80/x" ());
      sent ~rule:"RFC 9110 §9.1: methods are case-sensitive tokens"
        ~verdict:
          (Choice
             "a method in lowercase is sent as it is; client.mli asks for \
              uppercase")
        "a method in lowercase" (req ~meth:"get" ());
      case
        ~next:(Some { get_next with meth = "get" })
        ~rule:
          "RFC 9110 §9.2.2: a client SHOULD NOT retry a request of a method \
           not known to be idempotent; \"get\" is not GET (§9.1)"
        ~verdict:
          (Deviation
             "httpc takes \"get\" for an idempotent method (idempotent_method \
              in client.ml uppercases the method first), and sends it again \
              after the reused connection closes")
        "a method in lowercase, as the server closes the reused connection"
        [ [ Send ok ]; [ Close ] ];
      sent ~rule:"RFC 9110 §9.1: method = token" "a method with a space"
        (req ~meth:"GE T" ());
      sent ~rule:"RFC 9110 §5.1: field-name = token"
        "a header name with a space"
        (req ~headers:[ ("X A", "b") ] ());
      sent ~rule:"RFC 9110 §5.5: no CR or LF in a value"
        "a header value with CRLF"
        (req ~headers:[ ("X-A", "b\r\nX-Injected: 1") ] ());
      sent ~rule:"RFC 9110 §5.5: no NUL in a value" "a header value with NUL"
        (req ~headers:[ ("X-A", "b\000c") ] ());
      sent ~rule:"RFC 9110 §5.5: obs-text is allowed"
        "a header value with bytes from 0x80"
        (req ~headers:[ ("X-A", "caf\xc3\xa9") ] ());
      sent ~rule:"RFC 3986: a space in a URL goes percent-encoded"
        "a URL with a space"
        (req ~url:"http://example.test/a b" ());
      case
        ~req:(req ~headers:[ ("Connection", "close") ] ())
        ~show:true
        ~rule:
          "RFC 9112 §9.6: a client that sends close MUST NOT send further \
           requests on the connection"
        "the caller's Connection: close" [ [ Send no_content ] ];
    ]

let () =
  Printf.printf "\n%d cases, %d deviations, %d failed\n" !cases
    (List.length !deviations) !failures
