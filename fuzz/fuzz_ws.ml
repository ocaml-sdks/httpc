(* Fuzz harness for Navette_ws:
   1. Frame.Parser in both `Client and `Server modes: any arbitrary input
      parses cleanly or returns a protocol_error without crashing/OOMing;
      whole-buffer vs 3-byte Bigstringaf chunks must agree identically.
   2. Every parsed frame re-encodes and roundtrips identically.
   3. Close payload decoder + Handshake key/protocol parsers handle arbitrary
      bytes cleanly and roundtrip valid decoded values. *)

module Frame = Navette_ws.Frame
module Handshake = Navette_ws.Handshake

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

let parse_whole ~mode ~max_data_len s =
  let p = Frame.Parser.create ~mode in
  let len = String.length s in
  let rec loop off acc =
    if off >= len then Ok (List.rev acc)
    else
      let consumed, ev =
        Frame.Parser.step_string ~max_data_len p s ~off ~len:(len - off)
      in
      match ev with
      | `Need_input ->
          if consumed < len - off then
            abort "Need_input did not consume whole slice"
          else Ok (List.rev acc)
      | `Frame f -> loop (off + consumed) (f :: acc)
      | `Error e -> Error e
  in
  loop 0 []

let parse_chunked ~mode ~max_data_len ~chunk_size s =
  let p = Frame.Parser.create ~mode in
  let len = String.length s in
  let bs = Bigstringaf.of_string ~off:0 ~len s in
  let acc = ref [] in
  let rec feed off =
    if off >= len then Ok (List.rev !acc)
    else
      let take = min chunk_size (len - off) in
      let rec drain sub_off sub_len =
        let consumed, ev =
          Frame.Parser.step_bigstring ~max_data_len p bs ~off:sub_off
            ~len:sub_len
        in
        match ev with
        | `Need_input -> feed (off + take)
        | `Frame f ->
            acc := f :: !acc;
            let rem = sub_len - consumed in
            if rem > 0 then drain (sub_off + consumed) rem else feed (off + take)
        | `Error e -> Error e
      in
      drain off take
  in
  feed 0

let check_mode ~mode input =
  let max_data_len = 8192 in
  let r1 = parse_whole ~mode ~max_data_len input in
  let r2 = parse_chunked ~mode ~max_data_len ~chunk_size:3 input in
  if r1 <> r2 then abort "ws whole vs chunked parser mismatch";
  let mask =
    match mode with `Server -> Some "\x12\x34\x56\x78" | `Client -> None
  in
  match r1 with
  | Error _ -> ()
  | Ok frames ->
      List.iter
        (fun (f : Frame.t) ->
          let encoded = Frame.encode ~mask f in
          (match parse_whole ~mode ~max_data_len encoded with
          | Ok [ f' ] when f' = f -> ()
          | _ -> abort "ws frame re-encode roundtrip mismatch");
          if f.opcode = Close then
            match Frame.decode_close_payload f.payload with
            | Error _ -> ()
            | Ok None -> ()
            | Ok (Some (code, reason)) -> (
                let cw = Frame.encode_close ~code ~reason ~mask () in
                match parse_whole ~mode ~max_data_len cw with
                | Ok [ cf ] -> (
                    match Frame.decode_close_payload cf.payload with
                    | Ok (Some (c2, r2)) when c2 = code && r2 = reason -> ()
                    | _ -> abort "ws close roundtrip mismatch")
                | _ -> abort "ws close frame parse mismatch"))
        frames

let check input =
  check_mode ~mode:`Client input;
  check_mode ~mode:`Server input;
  ignore (Handshake.is_valid_key input);
  (if String.length input <= 256 then
     let acc = Handshake.accept_key input in
     if String.length acc <> 28 then abort "accept_key length <> 28");
  ignore (Handshake.parse_protocols (String.split_on_char '\n' input));
  match Frame.decode_close_payload input with
  | Error _ | Ok None -> ()
  | Ok (Some (code, reason)) ->
      ignore (Frame.encode_close ~code ~reason ~mask:None ())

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
