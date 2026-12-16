(* The file being replayed, if any. *)
let current = ref ""

(* AFL counts a crash when the process dies of a signal. *)
let abort () =
  if !current <> "" then prerr_endline ("in " ^ !current);
  flush stderr;
  Unix.kill (Unix.getpid ()) Sys.sigabrt;
  exit 3

(* What is decoded past this is not looked at: a small input can stand for
   a large output. *)
let max_output = 1 lsl 20

(* Decodes [data] given in [pieces], with a small output buffer so that
   the output too comes in pieces: the output, and how the input ended. *)
let decode ~buffer_size data pieces =
  let d = Gunzip.create ~buffer_size () in
  let out = Buffer.create 256 in
  let bs = Bigstringaf.of_string data ~off:0 ~len:(String.length data) in
  let rec go pieces =
    if Buffer.length out > max_output then `Too_large
    else
      match Gunzip.next d with
      | `Output (buf, off, len) ->
          if len < 1 || len > buffer_size then (
            Printf.eprintf "an output of %d bytes\n" len;
            abort ());
          Buffer.add_string out (Bigstringaf.substring buf ~off ~len);
          go pieces
      | `Await -> (
          match pieces with
          | [] ->
              Gunzip.finish d;
              go []
          | (off, len) :: rest ->
              Gunzip.input d bs ~off ~len;
              go rest)
      | `End -> `End
      | `Error m -> `Error m
  in
  let ending =
    try go pieces
    with e ->
      Printf.eprintf "exception: %s\n" (Printexc.to_string e);
      abort ()
  in
  (* [`End] and [`Error] are given again. *)
  (match (ending, Gunzip.next d) with
  | `End, `End -> ()
  | `Error m, `Error m' when m = m' -> ()
  | `Too_large, _ -> ()
  | _ ->
      prerr_endline "the end was not given again";
      abort ());
  (Buffer.contents out, ending)

let show = function
  | `End -> "end"
  | `Error m -> "error: " ^ m
  | `Too_large -> "too large"

(* The first byte chooses where the data is cut in two; the rest is the
   data, given at once, in two pieces, and one byte at a time. All must
   give the same output, which is cut at [max_output], and the same end. *)
let check input =
  if input <> "" then (
    let data = String.sub input 1 (String.length input - 1) in
    let n = String.length data in
    let cut = if n = 0 then 0 else Char.code input.[0] * 257 mod (n + 1) in
    let at_once = [ (0, n) ] in
    let in_two = [ (0, cut); (cut, n - cut) ] in
    let bytes = List.init n (fun i -> (i, 1)) in
    let reference = decode ~buffer_size:7 data at_once in
    if Sys.getenv_opt "SHOW" <> None then
      Printf.printf "%s, %d bytes\n"
        (show (snd reference))
        (String.length (fst reference));
    let cap (out, ending) =
      ( (if String.length out > max_output then String.sub out 0 max_output
         else out),
        ending )
    in
    List.iter
      (fun (name, buffer_size, pieces) ->
        let result = decode ~buffer_size data pieces in
        let same =
          match (cap reference, cap result) with
          | (o1, `Too_large), (o2, _)
          | (o1, _), (o2, `Too_large)
          | (o1, `Error _), (o2, `Error _) ->
              (* One stopped at the cap: the output so far agrees. After an
                 error, the output decoded last may be lost with the
                 decoder's buffer, whose size differs: one output is the
                 start of the other. *)
              let l = min (String.length o1) (String.length o2) in
              String.sub o1 0 l = String.sub o2 0 l
          | r1, r2 -> r1 = r2
        in
        if not same then (
          Printf.eprintf "%s: %s, %d bytes; at once: %s, %d bytes\n" name
            (show (snd result))
            (String.length (fst result))
            (show (snd reference))
            (String.length (fst reference));
          abort ()))
      [
        ("at once, a large buffer", 16384, at_once);
        ("in two", 7, in_two);
        ("byte by byte", 1, bytes);
      ])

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
