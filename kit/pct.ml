type set = string (* 256-byte lookup table: '\001' = keep, '\000' = encode *)

let of_predicate f =
  String.init 256 (fun code -> if f (Char.chr code) then '\001' else '\000')

let is_alpha = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false
let is_digit = function '0' .. '9' -> true | _ -> false

let is_unreserved c =
  is_alpha c || is_digit c
  || match c with '-' | '.' | '_' | '~' -> true | _ -> false

let unreserved = of_predicate is_unreserved

let path_segment =
  of_predicate (fun c ->
      is_unreserved c
      ||
      match c with
      | '!' | '$' | '&' | '\'' | '(' | ')' | '*' | '+' | ',' | ';' | '=' | ':'
      | '@' ->
          true
      | _ -> false)

let query_value =
  of_predicate (fun c ->
      is_unreserved c
      ||
      match c with
      | ':' | '@' | '/' | '?' | '!' | '$' | '\'' | '(' | ')' | '*' | ',' | ';'
        ->
          true
      | _ -> false)

let form =
  of_predicate (fun c ->
      is_alpha c || is_digit c
      || match c with '*' | '-' | '.' | '_' -> true | _ -> false)

let hex_digit n = String.unsafe_get "0123456789ABCDEF" (n land 0xf)

let encode ?(space_as_plus = false) set s =
  let len = String.length s in
  let needs_encode =
    let rec check i =
      if i >= len then false
      else
        let c = String.unsafe_get s i in
        if String.unsafe_get set (Char.code c) = '\000' then true
        else check (i + 1)
    in
    check 0
  in
  if not needs_encode then s
  else
    let buf = Buffer.create (len + (len / 4)) in
    for i = 0 to len - 1 do
      let c = String.unsafe_get s i in
      if String.unsafe_get set (Char.code c) <> '\000' then
        Buffer.add_char buf c
      else if space_as_plus && c = ' ' then Buffer.add_char buf '+'
      else
        let code = Char.code c in
        Buffer.add_char buf '%';
        Buffer.add_char buf (hex_digit (code lsr 4));
        Buffer.add_char buf (hex_digit code)
    done;
    Buffer.contents buf

let hex_val = function
  | '0' .. '9' as c -> Char.code c - Char.code '0'
  | 'a' .. 'f' as c -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' as c -> Char.code c - Char.code 'A' + 10
  | _ -> -1

let decode ?(plus_as_space = false) s =
  let len = String.length s in
  let has_special =
    let rec check i =
      if i >= len then false
      else
        let c = String.unsafe_get s i in
        if c = '%' || (plus_as_space && c = '+') then true else check (i + 1)
    in
    check 0
  in
  if not has_special then Some s
  else
    let buf = Buffer.create len in
    let rec loop i =
      if i >= len then Some (Buffer.contents buf)
      else
        match String.unsafe_get s i with
        | '+' when plus_as_space ->
            Buffer.add_char buf ' ';
            loop (i + 1)
        | '%' ->
            if i + 2 >= len then None
            else
              let hi = hex_val (String.unsafe_get s (i + 1))
              and lo = hex_val (String.unsafe_get s (i + 2)) in
              if hi < 0 || lo < 0 then None
              else (
                Buffer.add_char buf (Char.unsafe_chr ((hi lsl 4) lor lo));
                loop (i + 3))
        | c ->
            Buffer.add_char buf c;
            loop (i + 1)
    in
    loop 0
