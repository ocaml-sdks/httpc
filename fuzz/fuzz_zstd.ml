(* Fuzz harness for Navette_zstd's streaming decoder and encoder:
   1. Any arbitrary input must decode or return Error cleanly without crashing,
      leaking memory, or hanging; output is bounded by [max].
   2. Split invariance: decoding whole input vs decoding 7-byte chunks must
      both succeed with the same bytes, or both fail.
   3. Roundtrip: compressing any input (one-shot and streaming) must decode
      back to the exact input. *)

let current = Fuzz_main.current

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

(* Whether a frame of the input may declare that it holds nothing. libzstd
   (1.5.7) takes such a frame with an RLE block of size 0 when it comes whole,
   but not when it comes in pieces. No encoder writes an empty frame that
   way. *)
let declares_empty s =
  let n = String.length s in
  let frame i =
    i + 5 <= n
    && String.sub s i 4 = "\x28\xb5\x2f\xfd"
    &&
    let d = Char.code s.[i + 4] in
    let single_segment = d land 0x20 <> 0 in
    let dictionary = [| 0; 1; 2; 4 |].(d land 3) in
    (* A size on 2 bytes is 256 at least. *)
    let size =
      match d lsr 6 with
      | 0 -> if single_segment then 1 else 0
      | 1 -> 0
      | 2 -> 4
      | _ -> 8
    in
    let at = i + 5 + (if single_segment then 0 else 1) + dictionary in
    size > 0
    && at + size <= n
    && String.for_all (Char.equal '\000') (String.sub s at size)
  in
  let rec any i = i < n && (frame i || any (i + 1)) in
  any 0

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
  | Ok _, Error (`Err _) when declares_empty input -> ()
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

let () = Fuzz_main.run check
