(* The file being replayed, if any. *)
let current = ref ""

(* AFL counts a crash when the process dies of a signal. *)
let abort () =
  if !current <> "" then prerr_endline ("in " ^ !current);
  flush stderr;
  Unix.kill (Unix.getpid ()) Sys.sigabrt;
  exit 3

(* HPACK's decoder, given header blocks (the input cut at 0xfe bytes), one
   decoder for all: no exception; and the headers of each block that
   decodes, encoded again by one encoder, decode to the same headers. *)
let decode d block =
  match
    Angstrom.parse_string ~consume:All (Hpack.Decoder.decode_headers d) block
  with
  | Ok (Ok hs) -> Some hs
  | Ok (Error _) | Error _ -> None

let check input =
  let blocks = String.split_on_char '\xfe' input in
  let d = Hpack.Decoder.create 4096
  and e = Hpack.Encoder.create 4096
  and d2 = Hpack.Decoder.create 4096 in
  let rec go = function
    | [] -> ()
    | block :: rest -> (
        match decode d block with
        | None -> ()
        | Some hs ->
            let f = Faraday.create 256 in
            Hpack.Encoder.start_block e f;
            (* The decoder gives the headers last first. *)
            List.iter (Hpack.Encoder.encode_header e f) (List.rev hs);
            let again = Faraday.serialize_to_string f in
            let pairs l =
              List.map (fun { Hpack.name; value; _ } -> (name, value)) l
            in
            (match decode d2 again with
            | Some hs' when pairs hs' = pairs hs -> ()
            | _ ->
                prerr_endline "the headers did not come back";
                abort ());
            go rest)
  in
  go blocks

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
