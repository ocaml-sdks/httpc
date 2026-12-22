let current = ref ""

(* In persistent mode, AFL writes each input over the last one, in the file that
   is stdin, and rewinds it. An [in_channel] would remember where it was in the
   last one, and start from there. *)
let read_stdin () =
  let chunk = Bytes.create 65536 and b = Buffer.create 65536 in
  let rec go () =
    match Unix.read Unix.stdin chunk 0 (Bytes.length chunk) with
    | 0 -> Buffer.contents b
    | n ->
        Buffer.add_subbytes b chunk 0 n;
        go ()
  in
  go ()

let run check =
  match List.tl (Array.to_list Sys.argv) with
  | [] -> Persistent.run (fun () -> check (read_stdin ()))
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
