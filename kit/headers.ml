type t = (string * string) list

(* [n] and [m] are the same name, in any case. *)
let same n m =
  let len = String.length n in
  len = String.length m
  &&
  let rec go i =
    if i = len then true
    else
      let a = String.unsafe_get n i and b = String.unsafe_get m i in
      (a = b
      ||
      let a =
        if a >= 'A' && a <= 'Z' then Char.unsafe_chr (Char.code a + 32) else a
      and b =
        if b >= 'A' && b <= 'Z' then Char.unsafe_chr (Char.code b + 32) else b
      in
      a = b)
      && go (i + 1)
  in
  go 0

let get h name =
  List.find_map (fun (n, v) -> if same n name then Some v else None) h

let get_all h name =
  List.filter_map (fun (n, v) -> if same n name then Some v else None) h

let mem h name = List.exists (fun (n, _) -> same n name) h
let remove h name = List.filter (fun (n, _) -> not (same n name)) h
let add h name value = h @ [ (name, value) ]

let set h name value =
  let rec go acc seen = function
    | [] -> List.rev (if seen then acc else (name, value) :: acc)
    | (n, _) :: rest when same n name ->
        if seen then go acc seen rest else go ((name, value) :: acc) true rest
    | header :: rest -> go (header :: acc) seen rest
  in
  go [] false h

let with_defaults ~defaults h =
  let missing = List.filter (fun (n, _) -> not (mem h n)) defaults in
  match missing with [] -> h | _ -> h @ missing

let without_hop_by_hop h =
  let named =
    List.concat_map
      (fun v -> List.map String.trim (String.split_on_char ',' v))
      (get_all h "connection")
    |> List.filter (fun n -> not (same n "content-length" || same n "host"))
  in
  let dropped =
    "connection" :: "keep-alive" :: "proxy-connection" :: "te"
    :: "transfer-encoding" :: "upgrade" :: named
  in
  List.filter (fun (n, _) -> not (List.exists (same n) dropped)) h

let tchar_table =
  String.init 256 (fun code ->
      match Char.chr code with
      | 'a' .. 'z'
      | 'A' .. 'Z'
      | '0' .. '9'
      | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_'
      | '`' | '|' | '~' ->
          '\001'
      | _ -> '\000')

let is_name s =
  let len = String.length s in
  len > 0
  &&
  let rec go i =
    if i = len then true
    else
      String.unsafe_get tchar_table (Char.code (String.unsafe_get s i))
      <> '\000'
      && go (i + 1)
  in
  go 0

let is_value s =
  let len = String.length s in
  let rec go i =
    if i = len then true
    else
      let c = String.unsafe_get s i in
      ((c >= ' ' && c <> '\127') || c = '\t') && go (i + 1)
  in
  go 0
