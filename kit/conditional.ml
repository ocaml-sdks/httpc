let revalidates headers =
  Headers.mem headers "if-none-match" || Headers.mem headers "if-modified-since"

let validators stored =
  match (Headers.get stored "etag", Headers.get stored "last-modified") with
  | Some etag, _ -> [ ("If-None-Match", etag) ]
  | None, Some date -> [ ("If-Modified-Since", date) ]
  | None, None -> []

let refresh ~stored headers =
  let own = [ "content-length"; "transfer-encoding" ] in
  let headers =
    List.filter
      (fun (n, _) -> not (List.mem (String.lowercase_ascii n) own))
      headers
  in
  List.filter (fun (n, _) -> not (Headers.mem headers n)) stored @ headers

let no_store headers =
  List.exists
    (fun cc ->
      List.exists
        (fun d -> String.lowercase_ascii (String.trim d) = "no-store")
        (String.split_on_char ',' cc))
    (Headers.get_all headers "cache-control")

let storable ~status headers =
  status >= 200 && status < 300
  && (not (no_store headers))
  && (Headers.mem headers "etag" || Headers.mem headers "last-modified")

(* The entity tags of a list, "*" for itself. A comma may be in a tag. *)
let split_tags s =
  let len = String.length s in
  let item start i = String.trim (String.sub s start (i - start)) in
  let add acc = function "" -> acc | t -> t :: acc in
  let rec go acc start in_tag i =
    if i >= len then List.rev (add acc (item start len))
    else
      match s.[i] with
      | '"' -> go acc start (not in_tag) (i + 1)
      | ',' when not in_tag -> go (add acc (item start i)) (i + 1) false (i + 1)
      | _ -> go acc start in_tag (i + 1)
  in
  go [] 0 false 0

let is_weak tag = String.length tag >= 2 && tag.[0] = 'W' && tag.[1] = '/'

let opaque tag =
  if is_weak tag then String.sub tag 2 (String.length tag - 2) else tag

(* RFC 9110 §8.8.3.2. *)
let same_weakly a b = opaque a = opaque b
let same_strongly a b = (not (is_weak a)) && a = b

(* Whether one of the tags of the fields [name], if there are any, is that of
   the current version. *)
let tags_match same ~exists ~etag headers name =
  match Headers.get_all headers name with
  | [] -> None
  | values ->
      Some
        (match List.concat_map split_tags values with
        | [ "*" ] -> exists
        | tags -> (
            match Option.map String.trim etag with
            | None | Some "" -> false
            | Some etag -> exists && List.exists (same etag) tags))

(* The date of a field, if it is there once and valid, and that of the current
   version, in whole seconds as the field gives it. *)
let dates ~last_modified headers name =
  match (last_modified, Headers.get_all headers name) with
  | Some current, [ value ] ->
      Option.map (fun d -> (Float.floor current, d)) (Date.parse value)
  | _ -> None

let not_modified_ ~exists ~etag ~last_modified headers =
  match tags_match same_weakly ~exists ~etag headers "if-none-match" with
  | Some b -> b
  | None -> (
      match dates ~last_modified headers "if-modified-since" with
      | Some (current, since) -> current <= since
      | None -> false)

let not_modified ?etag ?last_modified headers =
  not_modified_ ~exists:true ~etag ~last_modified headers

(* RFC 9110 §13.2.2. *)
let check ?(exists = true) ?etag ?last_modified (meth : Method.t) headers =
  let last_modified = if exists then last_modified else None in
  match Method.to_string meth with
  | "OPTIONS" | "TRACE" | "CONNECT" -> `Proceed
  | m -> (
      let current =
        match tags_match same_strongly ~exists ~etag headers "if-match" with
        | Some b -> b
        | None -> (
            match dates ~last_modified headers "if-unmodified-since" with
            | Some (current, since) -> current <= since
            | None -> true)
      in
      if not current then `Precondition_failed
      else
        match m with
        | "GET" | "HEAD" ->
            if not_modified_ ~exists ~etag ~last_modified headers then
              `Not_modified
            else `Proceed
        | _ -> (
            match
              tags_match same_weakly ~exists ~etag headers "if-none-match"
            with
            | Some true -> `Precondition_failed
            | Some false | None -> `Proceed))

(* RFC 9110 §13.1.5. *)
let if_range ?etag ?last_modified headers =
  match Headers.get_all headers "if-range" with
  | [] -> true
  | [ value ] -> (
      let value = String.trim value in
      if String.contains value '"' then
        match etag with
        | Some etag -> same_strongly (String.trim etag) value
        | None -> false
      else
        match dates ~last_modified headers "if-range" with
        | Some (current, date) -> current = date
        | None -> false)
  | _ -> false
