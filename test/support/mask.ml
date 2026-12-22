(* The port that the system chose, out of a message to compare. *)
let port port message =
  let port = ":" ^ string_of_int port in
  let n = String.length message and k = String.length port in
  let b = Buffer.create n in
  let rec go i =
    if i < n then
      if i + k <= n && String.sub message i k = port then (
        Buffer.add_string b ":PORT";
        go (i + k))
      else (
        Buffer.add_char b message.[i];
        go (i + 1))
  in
  go 0;
  Buffer.contents b
