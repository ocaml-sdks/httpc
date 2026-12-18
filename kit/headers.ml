type t = (string * string) list

(* [n] and [m] are the same name, in any case. *)
let same n m = String.lowercase_ascii n = String.lowercase_ascii m

let get h name =
  List.find_map (fun (n, v) -> if same n name then Some v else None) h

let get_all h name =
  List.filter_map (fun (n, v) -> if same n name then Some v else None) h

let mem h name = List.exists (fun (n, _) -> same n name) h
let remove h name = List.filter (fun (n, _) -> not (same n name)) h
let add h name value = h @ [ (name, value) ]

let set h name value =
  let rec go seen = function
    | [] -> if seen then [] else [ (name, value) ]
    | (n, _) :: rest when same n name ->
        if seen then go seen rest else (name, value) :: go true rest
    | header :: rest -> header :: go seen rest
  in
  go false h

let is_tchar = function
  | 'a' .. 'z'
  | 'A' .. 'Z'
  | '0' .. '9'
  | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_' | '`'
  | '|' | '~' ->
      true
  | _ -> false

let is_name s = s <> "" && String.for_all is_tchar s

let is_value s =
  String.for_all (fun c -> c = '\t' || (c >= ' ' && c <> '\127')) s
