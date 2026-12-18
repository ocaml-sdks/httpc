(* The file being replayed, if any. *)
let current = ref ""

(* AFL counts a crash when the process dies of a signal. *)
let abort fmt =
  Printf.ksprintf
    (fun m ->
      prerr_endline m;
      if !current <> "" then prerr_endline ("in " ^ !current);
      flush stderr;
      Unix.kill (Unix.getpid ()) Sys.sigabrt;
      exit 3)
    fmt

(* Navette_wire.H2_tap: no exception, and the exact same sequence of
   events whether fed whole (via [feed] or [feed_bigstring]), in two pieces,
   or one byte at a time. *)
open Navette_wire

let show_event = function
  | H2_tap.Rst_stream { stream; code } ->
      Printf.sprintf "rst(%d,%ld)" stream code
  | Goaway { last; code; debug } ->
      Printf.sprintf "goaway(%d,%ld,%S)" last code debug
  | Max_concurrent_streams n -> Printf.sprintf "mcs(%d)" n
  | End_stream s -> Printf.sprintf "end(%d)" s
  | Settings -> "settings"
  | Ping -> "ping"
  | Control_frame -> "ctrl"
  | Header_block_too_large -> "hbtl"

let show_events es = String.concat ";" (List.map show_event es)

let run_str ~preface ~max_block pieces =
  let tap = H2_tap.create ~preface ~max_block () in
  List.concat_map (H2_tap.feed tap) pieces

let run_bs ~preface ~max_block pieces =
  let tap = H2_tap.create ~preface ~max_block () in
  List.concat_map
    (fun s ->
      let len = String.length s in
      let bs = Bigstringaf.of_string s ~off:0 ~len in
      H2_tap.feed_bigstring tap bs ~len)
    pieces

let check input =
  let n = String.length input in
  if n >= 2 then
    let flags = Char.code input.[0] in
    let cut_byte = Char.code input.[1] in
    let wire = String.sub input 2 (n - 2) in
    let m = String.length wire in
    let preface = flags land 1 <> 0 in
    let max_block =
      match (flags lsr 1) land 3 with 0 -> 0 | 1 -> 8 | 2 -> 64 | _ -> 1024
    in
    let k = if m = 0 then 0 else cut_byte * m / 256 in
    let whole = run_str ~preface ~max_block [ wire ] in
    let whole_bs = run_bs ~preface ~max_block [ wire ] in
    let two =
      run_str ~preface ~max_block
        [ String.sub wire 0 k; String.sub wire k (m - k) ]
    in
    let bytes =
      run_str ~preface ~max_block
        (List.init m (fun i -> String.make 1 wire.[i]))
    in
    if whole <> whole_bs || whole <> two || whole <> bytes then
      abort "mismatch:\nwhole=%s\nbs=%s\ntwo=%s\nbytes=%s" (show_events whole)
        (show_events whole_bs) (show_events two) (show_events bytes)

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
