let s = In_channel.with_open_bin Sys.argv.(1) In_channel.input_all

let () =
  List.iter
    (fun n ->
      let d = (Navette_zstd.decoder ~window_log_max:20 ()).create () in
      let pos = ref 0 and len = String.length s in
      let rec loop () =
        match d.next () with
        | `Output (_, _, n) ->
            Printf.printf "out %d; " n;
            loop ()
        | `End -> print_endline "end"
        | `Error m -> print_endline ("error " ^ m)
        | `Await ->
            if !pos < len then (
              let k = min n (len - !pos) in
              d.input (Bigstringaf.of_string ~off:!pos ~len:k s) ~off:0 ~len:k;
              pos := !pos + k;
              Printf.printf "fed %d; " !pos;
              loop ())
            else (
              d.finish ();
              loop ())
      in
      Printf.printf "pieces of %d: " n;
      loop ())
    [ 1; 6; 7; 9; 10 ]
