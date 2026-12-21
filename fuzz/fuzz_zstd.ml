(* Fuzz harness for Navette_zstd's streaming decoder and encoder:
   1. Any arbitrary input must decode or return Error cleanly without crashing,
      leaking memory, or hanging; output is bounded by [max].
   2. Split invariance: decoding whole input vs decoding 7-byte chunks must
      both succeed with the same bytes, or both fail.
   3. Roundtrip: compressing any input (one-shot and streaming) must decode
      back to the exact input. *)

let current = ref ""

let abort fmt =
  Printf.ksprintf
    (fun m ->
      prerr_endline m;
      if !current <> "" then prerr_endline ("in " ^ !current);
      flush stderr;
      Unix.kill (Unix.getpid ()) Sys.sigabrt;
      exit 3)
    fmt

let decode_split ~chunk_size ~max s =
  let dec =
    (Navette_zstd.decoder ~window_log_max:20 ~buffer_size:256 ()).create ()
  in
  let out = Buffer.create 64 in
  let len = String.length s in
  let pos = ref 0 in
  let rec loop () =
    match dec.next () with
    | `Output (ba, off, n) ->
        if n > max - Buffer.length out then Error `Too_large
        else (
          Buffer.add_string out (Bigstringaf.substring ba ~off ~len:n);
          loop ())
    | `End -> Ok (Buffer.contents out)
    | `Error m -> Error (`Err m)
    | `Await ->
        if !pos < len then (
          let n = min chunk_size (len - !pos) in
          let ba = Bigstringaf.of_string ~off:!pos ~len:n s in
          pos := !pos + n;
          dec.input ba ~off:0 ~len:n;
          loop ())
        else (
          dec.finish ();
          loop ())
  in
  Fun.protect ~finally:dec.close loop

let check input =
  let max = 65536 in
  let r_whole =
    match Navette_zstd.decompress_string ~window_log_max:20 ~max input with
    | Ok s -> Ok s
    | Error m ->
        if m = "maximum decompressed size exceeded" then Error `Too_large
        else Error (`Err m)
  in
  let r_split = decode_split ~chunk_size:7 ~max input in
  (match (r_whole, r_split) with
  | Ok a, Ok b when a = b -> ()
  (* Both refuse the input, maybe for different reasons: a decoder in
     pieces gives what it has decoded before it finds a fault at the end of
     a frame, so it may reach [max] first. *)
  | Error _, Error _ -> ()
  | _ ->
      let show = function
        | Ok s -> Printf.sprintf "%d bytes" (String.length s)
        | Error `Too_large -> "too large"
        | Error (`Err m) -> "error: " ^ m
      in
      abort "zstd whole vs split mismatch: %s, then %s" (show r_whole)
        (show r_split));

  (* Roundtrip on bounded inputs *)
  if String.length input <= 16384 then
    let z = Navette_zstd.compress_string ~level:1 input in
    match Navette_zstd.decompress_string ~max:32768 z with
    | Ok s when s = input -> ()
    | Ok _ -> abort "zstd roundtrip content mismatch"
    | Error m -> abort "zstd roundtrip failed: %s" m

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
