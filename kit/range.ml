type t = { first : int64; last : int64 }

let length { first; last } = Int64.add (Int64.sub last first) 1L

(* A number too large for an [int64] is past the end of any file. *)
let number s =
  if s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s then
    Some
      (String.fold_left
         (fun n c ->
           let d = Int64.of_int (Char.code c - Char.code '0') in
           if n > Int64.div (Int64.sub Int64.max_int d) 10L then Int64.max_int
           else Int64.add (Int64.mul n 10L) d)
         0L s)
  else None

let parse ~length s =
  if length < 0L then invalid_arg "Navette_kit.Range: negative length";
  match String.index_opt s '=' with
  | Some i
    when String.lowercase_ascii (String.trim (String.sub s 0 i)) = "bytes" -> (
      let spec = String.trim (String.sub s (i + 1) (String.length s - i - 1)) in
      let end_ = Int64.sub length 1L in
      match String.index_opt spec '-' with
      | None -> `Full
      | Some j -> (
          let a = String.sub spec 0 j
          and b = String.sub spec (j + 1) (String.length spec - j - 1) in
          match (number a, number b) with
          | None, Some n when a = "" ->
              if n = 0L then
                `Unsatisfiable
                  (* The last bytes of an empty file are all of it, not an error
                   (RFC 9110 §14.1.2), and [Content-Range] cannot say none. *)
              else if length = 0L then `Full
              else `Partial { first = max 0L (Int64.sub length n); last = end_ }
          | Some first, None when b = "" ->
              if first >= length then `Unsatisfiable
              else `Partial { first; last = end_ }
          | Some first, Some last when first <= last ->
              if first >= length then `Unsatisfiable
              else `Partial { first; last = min last end_ }
          | _ -> `Full))
  | _ -> `Full

let of_request ?etag ?last_modified ~length (meth : Method.t) headers =
  match (Method.to_string meth, Headers.get_all headers "range") with
  | "GET", [ value ] when Conditional.if_range ?etag ?last_modified headers ->
      parse ~length value
  | _ ->
      if length < 0L then invalid_arg "Navette_kit.Range: negative length";
      `Full

let content_range ~length { first; last } =
  Printf.sprintf "bytes %Ld-%Ld/%Ld" first last length

let unsatisfiable ~length = Printf.sprintf "bytes */%Ld" length
