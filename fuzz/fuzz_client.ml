(* The file being replayed, if any. *)
let current = ref ""

(* AFL counts a crash when the process dies of a signal. *)
let abort () =
  if !current <> "" then prerr_endline ("in " ^ !current);
  flush stderr;
  Unix.kill (Unix.getpid ()) Sys.sigabrt;
  exit 3

(* Httpc.Client, over the virtual runner of the tests, against servers that
   send what the input says. The input's first byte sets the scene; the
   rest, cut at each "\xfe\xfd", gives what the servers send, one piece for
   each request they see, all connections together, in turn. A piece that
   ends with "\xfc" closes the connection after it; a request beyond the
   last piece gets no answer. Over HTTP/2, "\x7f\xff\xff\xff" in a piece
   stands for the request's stream.

   Whatever the bytes: no exception escapes and the run does not hang;
   every request ends; once idle, no connection or timer is left; every
   header the caller gets is well formed; and over HTTP/1.1, no POST is
   written twice. *)

open Httpc_test_support
module C = Httpc.Client
module Client = C.Make (Vrun)

let ( let* ) = Vrun.bind

(* With SHOW set, what came of each request. *)
let show = Sys.getenv_opt "SHOW" <> None
let say fmt = Printf.ksprintf (fun m -> if show then prerr_endline m) fmt

let failure fmt =
  Printf.ksprintf
    (fun m ->
      prerr_endline m;
      abort ())
    fmt

let split s sep =
  let n = String.length sep in
  let rec go i acc start =
    if i + n > String.length s then
      List.rev (String.sub s start (String.length s - start) :: acc)
    else if String.sub s i n = sep then
      go (i + n) (String.sub s start (i - start) :: acc) (i + n)
    else go (i + 1) acc start
  in
  go 0 [] 0

let replace s ~sub ~by = String.concat by (split s sub)

(* What the caller may get as a header (RFC 9110 §5): a token's characters
   in the name (or HTTP/2's [:status]), no control characters but tabs in
   the value. *)
let well_formed (n, v) =
  let tchar c =
    (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || String.contains "!#$%&'*+-.^_`|~" c
  in
  (n = ":status" || (n <> "" && String.for_all tchar n))
  && String.for_all
       (fun c -> c = '\t' || (Char.code c >= 0x20 && Char.code c <> 0x7f))
       v

let u32 n =
  let b = Bytes.create 4 in
  Bytes.set_int32_be b 0 (Int32.of_int n);
  Bytes.to_string b

(* The requests in what the client sent: HTTP/1.1 heads, or HTTP/2 HEADERS
   frames with their stream; the payloads of the PINGs; and how many bytes
   were looked at. *)
let requests_in ~h2 input =
  if not h2 then
    let rec heads i acc =
      match String.index_from_opt input i '\r' with
      | Some j
        when j + 3 < String.length input && String.sub input j 4 = "\r\n\r\n" ->
          heads (j + 4) (0 :: acc)
      | Some j when j + 3 < String.length input -> heads (j + 1) acc
      | _ -> (List.rev acc, [], i)
    in
    heads 0 []
  else
    let rec frames off acc pings =
      if off + 9 > String.length input then (List.rev acc, List.rev pings, off)
      else
        let len =
          (Char.code input.[off] lsl 16)
          lor (Char.code input.[off + 1] lsl 8)
          lor Char.code input.[off + 2]
        in
        if off + 9 + len > String.length input then
          (List.rev acc, List.rev pings, off)
        else
          let typ = Char.code input.[off + 3] in
          let ack = Char.code input.[off + 4] land 1 = 1 in
          let pings =
            if typ = 6 && not ack then String.sub input (off + 9) len :: pings
            else pings
          in
          let stream =
            Int32.to_int (String.get_int32_be input (off + 5)) land 0x7FFFFFFF
          in
          let acc = if typ = 1 then stream :: acc else acc in
          frames (off + 9 + len) acc pings
    in
    frames 0 [] []

let settings = Server.frame ~typ:4 ~flags:0 ~stream:0 ""
let settings_ack = Server.frame ~typ:4 ~flags:1 ~stream:0 ""

(* Every host serves this way. [all] gets everything the client sends, all
   connections together. *)
let host ~h2 ~pong ~pieces ~all =
  let seen = ref 0 in
  Vrun.hosts :=
    fun _ ->
      Vrun.Serve
        (fun () ->
          let input = ref "" and skip = ref (if h2 then 24 else 0) in
          let greeted = ref false in
          let rec server =
            lazy
              (Server.raw ~h2 (fun s ->
                   Buffer.add_string all s;
                   let s =
                     let k = min !skip (String.length s) in
                     skip := !skip - k;
                     String.sub s k (String.length s - k)
                   in
                   input := !input ^ s;
                   let server = Lazy.force server in
                   if h2 && not !greeted then (
                     greeted := true;
                     Server.send server (settings ^ settings_ack));
                   let reqs, pings, used = requests_in ~h2 !input in
                   if pong then
                     List.iter
                       (fun p ->
                         Server.send server
                           (Server.frame ~typ:6 ~flags:1 ~stream:0 p))
                       pings;
                   input := String.sub !input used (String.length !input - used);
                   List.iter
                     (fun stream ->
                       let k = !seen in
                       incr seen;
                       match List.nth_opt pieces k with
                       | None -> ()
                       | Some piece ->
                           let close =
                             piece <> ""
                             && piece.[String.length piece - 1] = '\xfc'
                           in
                           let piece =
                             if close then
                               String.sub piece 0 (String.length piece - 1)
                             else piece
                           in
                           let piece =
                             if h2 then
                               replace piece ~sub:"\x7f\xff\xff\xff"
                                 ~by:(u32 stream)
                             else piece
                           in
                           Server.send server piece;
                           if close then Server.close server)
                     reqs))
          in
          Lazy.force server)

let count_sub s sub = List.length (split s sub) - 1

exception Stop_iter

let check input =
  if input <> "" then begin
    let flags = Char.code input.[0] in
    let h2 = flags land 1 <> 0 in
    let n = 1 + ((flags lsr 1) land 3) in
    let together = flags land 8 <> 0 in
    let posts = flags land 16 <> 0 in
    let cancel_first = flags land 32 <> 0 in
    let short = flags land 64 <> 0 in
    let pong = flags land 128 <> 0 in
    let pieces =
      split (String.sub input 1 (String.length input - 1)) "\xfe\xfd"
    in
    Vrun.reset ();
    let all = Buffer.create 256 in
    host ~h2 ~pong ~pieces ~all;
    let config =
      let c = { C.default_config with proxy = No_proxy } in
      if short then
        {
          c with
          response_timeout = 0.5;
          read_timeout = 0.5;
          ping_timeout = 0.5;
          queue_timeout = 1.;
          connect_timeout = 1.;
        }
      else c
    in
    let client =
      Client.create ~tls:(if h2 then Runner_tls else No_tls) ~config ()
    in
    let scheme = if h2 then "https" else "http" in
    let post i = posts && i mod 2 = 1 in
    let do_upgrade i = (not h2) && (not posts) && short && i = n in
    let check_headers_list hs =
      List.iter
        (fun h ->
          if not (well_formed h) then
            failure "a header delivered: %S: %S" (fst h) (snd h))
        hs
    in
    let read_body i (resp : Client.response) =
      match i mod 3 with
      | 0 ->
          let* b = Client.Body.to_string resp.body in
          (match b with
          | Ok b -> say "%d: %d, %S" i resp.status b
          | Error e ->
              say "%d: %d, body: %s" i resp.status (C.error_to_string e));
          Vrun.return ()
      | 1 ->
          let buf = Buffer.create 32 in
          let* () =
            Vrun.catch
              (fun () ->
                let* r =
                  Client.Body.iter_slices resp.body
                    (fun { buf = b; off; len } ->
                      Buffer.add_string buf (Bigstringaf.substring b ~off ~len);
                      if cancel_first && i = 2 && Buffer.length buf > 0 then
                        raise Stop_iter)
                in
                (match r with
                | Ok () ->
                    say "%d: %d, iter %S" i resp.status (Buffer.contents buf)
                | Error e ->
                    say "%d: %d, iter: %s" i resp.status (C.error_to_string e));
                Vrun.return ())
              (function
                | Stop_iter ->
                    say "%d: %d, iter stopped" i resp.status;
                    Vrun.return ()
                | e -> Vrun.fail e)
          in
          Vrun.return ()
      | _ ->
          let* b = Client.Body.to_string ~max:16 resp.body in
          (match b with
          | Ok b -> say "%d: %d, max %S" i resp.status b
          | Error e -> say "%d: %d, max: %s" i resp.status (C.error_to_string e));
          Vrun.return ()
    in
    let one i =
      let meth, headers, body =
        if post i then
          let hs =
            if (not h2) && short && i = 1 then [ ("expect", "100-continue") ]
            else []
          in
          (`POST, hs, Client.String "abc")
        else (`GET, [], Client.Empty)
      in
      let url = Printf.sprintf "%s://example.test/r%d" scheme i in
      let p =
        if do_upgrade i then (
          let* r =
            Client.upgrade client ~protocol:"websocket"
              { meth = `GET; url; headers = []; body = Client.Empty }
          in
          match r with
          | Error e ->
              say "%d: upgrade %s" i (C.error_to_string e);
              Vrun.return ()
          | Ok (`Response resp) ->
              check_headers_list resp.headers;
              read_body i resp
          | Ok (`Upgraded u) ->
              say "%d: upgraded" i;
              check_headers_list (Client.Upgraded.headers u);
              Vrun.catch
                (fun () ->
                  let* _ = Client.Upgraded.write u "ping" in
                  let* _ = Client.Upgraded.read u in
                  let* _ = Client.Upgraded.read_slice u in
                  Client.Upgraded.close u;
                  Vrun.return ())
                (fun e ->
                  Client.Upgraded.close u;
                  Vrun.fail e))
        else
          let* r = Client.send client { meth; url; headers; body } in
          match r with
          | Error e ->
              say "%d: %s" i (C.error_to_string e);
              Vrun.return ()
          | Ok resp ->
              check_headers_list resp.headers;
              read_body i resp
      in
      (* The caller's deadline: a body may last until the connection
         closes, which these servers may never do. *)
      let stop = Vrun.timer () 3. (fun () -> Vrun.cancel p) in
      let cancel =
        if cancel_first && i = 1 then
          Vrun.timer () 0.05 (fun () -> Vrun.cancel p)
        else ignore
      in
      let* () =
        Vrun.catch
          (fun () -> p)
          (function
            | Vrun.Cancelled ->
                say "%d: cancelled" i;
                Vrun.return ()
            | e -> Vrun.fail e)
      in
      stop ();
      cancel ();
      Vrun.return ()
    in
    let main () =
      if together then
        let ps = List.init n (fun i -> one (i + 1)) in
        List.fold_left
          (fun acc p ->
            let* () = acc in
            p)
          (Vrun.return ()) ps
      else
        let rec seq i =
          if i > n then Vrun.return ()
          else
            let* () = one i in
            seq (i + 1)
        in
        seq 1
    in
    (match Vrun.run ~max_time:3600. main with
    | () -> ()
    | exception e -> failure "the run failed: %s" (Printexc.to_string e));
    (match Vrun.settle ~d:100. () with
    | () -> ()
    | exception e -> failure "settling failed: %s" (Printexc.to_string e));
    if List.exists (fun s -> not s.Vrun.closed) !Vrun.sockets then
      failure "a connection left open once idle";
    if !Vrun.timers <> [] then failure "a timer left once idle";
    if not h2 then
      for i = 1 to n do
        if post i then
          let k =
            count_sub (Buffer.contents all) (Printf.sprintf "POST /r%d " i)
          in
          if k > 1 then failure "POST /r%d written %d times" i k
      done
  end

(* Without arguments, as AFL runs it: the input on stdin. With
   arguments, files or directories of files, each checked in turn, which
   replays a corpus. *)
let () =
  match List.tl (Array.to_list Sys.argv) with
  | [] -> check (In_channel.input_all stdin)
  | paths ->
      let files p =
        if Sys.is_directory p then
          List.map (Filename.concat p)
            (List.sort compare (Array.to_list (Sys.readdir p)))
        else [ p ]
      in
      List.iter
        (fun f ->
          current := f;
          check (In_channel.with_open_bin f In_channel.input_all))
        (List.concat_map files paths)
