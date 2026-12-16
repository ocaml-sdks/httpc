(* The bytes of an HTTP/1.1 response, cut in pieces: what the client makes
   of them must not depend on where the cuts fall. Each seed builds the
   bytes of a response, followed at times by those of a second one that no
   request asked for, damaged at times, and gives them to Httpc.Connection
   for a GET request: at once, one byte at a time, and cut at random. The
   three traces (status, headers, body, error, the connection's end) must
   be the same. A second request would not do: whether its response's
   bytes come before it is written depends on the cuts. *)

module C = Httpc.Connection

let print fmt = Printf.printf (fmt ^^ "\n%!")

(* A generator of its own (xorshift), since [Random] draws differently on
   OCaml 4.14 and 5, and the output must not change. *)
let int rng n =
  let x = !rng in
  let x = Int64.logxor x (Int64.shift_left x 13) in
  let x = Int64.logxor x (Int64.shift_right_logical x 7) in
  let x = Int64.logxor x (Int64.shift_left x 17) in
  rng := x;
  Int64.to_int (Int64.unsigned_rem x (Int64.of_int n))

let pick rng l = List.nth l (int rng (List.length l))

(* What the client makes of [pieces], one after the other, then the end of
   the input. *)
let trace pieces =
  let c = C.create () in
  let log = Buffer.create 256 in
  let add fmt = Printf.bprintf log (fmt ^^ "\n") in
  let request i =
    let r = ref None in
    let req =
      C.request c ~meth:"GET" ~target:"/"
        ~headers:[ ("Host", "example.test") ]
        ~length:(`Fixed 0L)
        ~on_response:(fun resp ->
          add "%d: %d [%s]" i resp.status
            (String.concat "; "
               (List.map (fun (n, v) -> n ^ ": " ^ v) resp.headers));
          let b = Buffer.create 16 in
          let rec go () =
            C.read_body (Option.get !r)
              ~on_chunk:(fun s ->
                Buffer.add_string b s;
                go ())
              ~on_eof:(fun () -> add "%d: body %S" i (Buffer.contents b))
          in
          go ())
        ~on_error:(fun e -> add "%d: error %s" i (C.error_to_string e))
    in
    r := Some req;
    C.close_body req
  in
  request 1;
  let rec drive pieces steps =
    if steps > 100_000 then add "too many steps"
    else
      let wrote =
        match C.next_write c with
        | `Write _ ->
            C.write_done c;
            true
        | `Yield | `Close -> false
      in
      match C.next_read c with
      | `Read (buf, off, len) -> (
          match pieces with
          | [] ->
              C.read_done c 0;
              drive [ "" ] (steps + 1)
          | [ "" ] -> add "read after the end of the input"
          | p :: rest ->
              let n = min len (String.length p) in
              Bigstringaf.blit_from_string p ~src_off:0 buf ~dst_off:off ~len:n;
              C.read_done c n;
              let rest =
                if n = String.length p then rest
                else String.sub p n (String.length p - n) :: rest
              in
              drive rest (steps + 1))
      | `Close -> ()
      | `Yield -> if wrote then drive pieces (steps + 1) else add "stuck"
  in
  drive (List.filter (fun p -> p <> "") pieces) 0;
  add "closed: %b, failure: %s" (C.is_closed c)
    (Option.value (C.failure c) ~default:"none");
  Buffer.contents log

(* The bytes of a response, with its body. *)
let response rng =
  let body = String.init (int rng 12) (fun i -> Char.chr (97 + (i mod 26))) in
  let n = String.length body in
  let status =
    pick rng
      [
        "HTTP/1.1 200 OK";
        "HTTP/1.1 200 OK";
        "HTTP/1.0 200 OK";
        "HTTP/1.1 204 No Content";
        "HTTP/1.1 304 Not Modified";
        "HTTP/1.1 404 Not Found";
        "HTTP/1.1 200";
        "HTTP/1.1 999 X";
      ]
  in
  let chunked () =
    let rec chunks s =
      if s = "" then ""
      else
        let k = 1 + int rng (String.length s) in
        Printf.sprintf "%x%s\r\n%s\r\n" k
          (pick rng [ ""; ""; ";a=b"; " ; c" ])
          (String.sub s 0 k)
        ^ chunks (String.sub s k (String.length s - k))
    in
    chunks body ^ "0"
    ^ pick rng [ ""; ";x" ]
    ^ "\r\n"
    ^ pick rng [ ""; ""; "X-T: 1\r\n"; "X-T: 1\r\nX-U: 2\r\n" ]
    ^ "\r\n"
  in
  let framing, payload =
    match int rng 8 with
    | 0 | 1 -> ([ Printf.sprintf "Content-Length: %d" n ], body)
    | 2 -> ([ Printf.sprintf "Content-Length: %d" (n + 2) ], body)
    | 3 -> ([ "Transfer-Encoding: chunked" ], chunked ())
    | 4 -> ([ "Transfer-Encoding: chunked" ], chunked ())
    | 5 ->
        ( [ Printf.sprintf "Content-Length: %d" n; "Transfer-Encoding: chunked" ],
          chunked () )
    | 6 ->
        ( [
            Printf.sprintf "Content-Length: %d" n;
            Printf.sprintf "Content-Length: %d" n;
          ],
          body )
    | _ -> ([], body)
  in
  let extra =
    pick rng
      [ []; [ "X-A: 1" ]; [ "X-A: 1"; "x-a: 2" ]; [ "Connection: close" ] ]
  in
  let eol = if int rng 10 = 0 then "\n" else "\r\n" in
  let interim = if int rng 6 = 0 then "HTTP/1.1 100 Continue\r\n\r\n" else "" in
  interim ^ status ^ eol
  ^ String.concat "" (List.map (fun h -> h ^ eol) (framing @ extra))
  ^ eol ^ payload

(* A damage: a byte changed, a byte inserted, a byte removed, or the end
   cut. *)
let damage rng s =
  let n = String.length s in
  if n = 0 then s
  else
    let i = int rng n in
    let byte () =
      pick rng [ '\r'; '\n'; ' '; ':'; '0'; 'f'; ';'; '\000'; '\255'; 'a' ]
    in
    match int rng 4 with
    | 0 -> String.mapi (fun j c -> if j = i then byte () else c) s
    | 1 -> String.sub s 0 i ^ String.make 1 (byte ()) ^ String.sub s i (n - i)
    | 2 -> String.sub s 0 i ^ String.sub s (i + 1) (n - i - 1)
    | _ -> String.sub s 0 i

let bytes s = List.init (String.length s) (fun i -> String.make 1 s.[i])

let random_cuts rng s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let k = min (1 + int rng 20) (String.length s - i) in
      go (i + k) (String.sub s i k :: acc)
  in
  go 0 []

let () =
  let seeds = 3000 and shown = ref 0 and differ = ref 0 in
  for seed = 1 to seeds do
    let rng = ref (Int64.of_int ((seed * 2654435761) + 1)) in
    let wire = response rng ^ if int rng 2 = 0 then response rng else "" in
    let wire = if int rng 3 = 0 then damage rng wire else wire in
    let whole = trace [ wire ] in
    let check how pieces =
      let t = trace pieces in
      if t <> whole then (
        incr differ;
        if !shown < 5 then (
          incr shown;
          print "seed %d, %s: %S\n-- at once:\n%s-- %s:\n%s" seed how wire whole
            how t))
    in
    check "a byte at a time" (bytes wire);
    check "cut at random" (random_cuts rng wire)
  done;
  print "%d seeds: %d traces that depend on the cuts" seeds !differ
