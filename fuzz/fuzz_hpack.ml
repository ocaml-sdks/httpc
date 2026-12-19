(* The file being replayed, if any. *)
let current = ref ""

(* AFL counts a crash when the process dies of a signal. *)
let abort () =
  if !current <> "" then prerr_endline ("in " ^ !current);
  flush stderr;
  Unix.kill (Unix.getpid ()) Sys.sigabrt;
  exit 3

(* HPACK's decoder, given header blocks (the input cut at 0xfe bytes), one
   decoder for all: no exception; Angstrom [decode_headers] and direct
   [decode_headers_bigstring] agree on every block and dynamic-table state;
   and the headers of each block that decodes, encoded again by one encoder
   (both at fixed capacity and across capacity updates), decode to the same
   headers. *)
let decode_angstrom d block =
  match
    Angstrom.parse_string ~consume:All (Hpack.Decoder.decode_headers d) block
  with
  | Ok (Ok hs) -> Some hs
  | Ok (Error _) | Error _ -> None

let decode_bigstring d block =
  (* Pad with guard bytes before and after to check [~off] and [~len] bounds. *)
  let len = String.length block in
  let bs = Bigstringaf.create (len + 6) in
  Bigarray.Array1.fill bs '\xff';
  Bigstringaf.blit_from_string block ~src_off:0 bs ~dst_off:3 ~len;
  match Hpack.Decoder.decode_headers_bigstring d ~off:3 ~len bs with
  | Ok hs -> Some hs
  | Error _ -> None

let pairs l = List.map (fun { Hpack.name; value; _ } -> (name, value)) l

let full_headers l =
  List.map (fun { Hpack.name; value; sensitive } -> (name, value, sensitive)) l

let capacities = [| 4096; 0; 64; 256; 1024; 4096 |]

let check input =
  let blocks = String.split_on_char '\xfe' input in
  let d_ang = Hpack.Decoder.create 4096
  and d_bs = Hpack.Decoder.create 4096
  and e = Hpack.Encoder.create 4096
  and d2_ang = Hpack.Decoder.create 4096
  and d2_bs = Hpack.Decoder.create 4096
  and e3 = Hpack.Encoder.create 4096
  and d3_ang = Hpack.Decoder.create 4096
  and d3_bs = Hpack.Decoder.create 4096 in
  let rec go idx = function
    | [] -> ()
    | block :: rest -> (
        let r_ang = decode_angstrom d_ang block in
        let r_bs = decode_bigstring d_bs block in
        (match (r_ang, r_bs) with
        | None, None -> ()
        | Some a, Some b when full_headers a = full_headers b -> ()
        | _ ->
            prerr_endline
              "decode_headers and decode_headers_bigstring disagreed";
            abort ());
        match r_ang with
        | None -> ()
        | Some hs ->
            let f = Faraday.create 256 in
            Hpack.Encoder.start_block e f;
            (* The decoder gives the headers last first. *)
            List.iter (Hpack.Encoder.encode_header e f) (List.rev hs);
            let again = Faraday.serialize_to_string f in
            let expected = pairs hs in
            (match
               (decode_angstrom d2_ang again, decode_bigstring d2_bs again)
             with
            | Some hs1, Some hs2
              when pairs hs1 = expected && pairs hs2 = expected ->
                ()
            | _ ->
                prerr_endline "the headers did not come back";
                abort ());
            (* Also roundtrip across dynamic table capacity changes. *)
            let cap = capacities.(idx mod Array.length capacities) in
            Hpack.Encoder.set_capacity e3 cap;
            ignore (Hpack.Decoder.set_capacity d3_ang cap);
            ignore (Hpack.Decoder.set_capacity d3_bs cap);
            let f3 = Faraday.create 256 in
            Hpack.Encoder.start_block e3 f3;
            List.iter (Hpack.Encoder.encode_header e3 f3) (List.rev hs);
            let again3 = Faraday.serialize_to_string f3 in
            (match
               (decode_angstrom d3_ang again3, decode_bigstring d3_bs again3)
             with
            | Some hs1, Some hs2
              when pairs hs1 = expected && pairs hs2 = expected ->
                ()
            | _ ->
                prerr_endline
                  "the headers did not come back after capacity change";
                abort ());
            go (idx + 1) rest)
  in
  go 0 blocks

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
