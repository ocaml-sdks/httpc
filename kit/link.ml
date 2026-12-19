type t = { target : string; rel : string list; params : (string * string) list }

let skip_ows s i len =
  let rec go i =
    if i < len && (s.[i] = ' ' || s.[i] = '\t') then go (i + 1) else i
  in
  go i

let is_tchar c =
  match c with
  | 'a' .. 'z'
  | 'A' .. 'Z'
  | '0' .. '9'
  | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_' | '`'
  | '|' | '~' ->
      true
  | _ -> false

let scan_token s i len =
  let rec go j = if j < len && is_tchar s.[j] then go (j + 1) else j in
  let j = go i in
  if j = i then None else Some (String.sub s i (j - i), j)

let is_qdchar c = (c >= ' ' && c <> '\127') || c = '\t'

let scan_quoted s i len =
  let buf = Buffer.create 16 in
  let rec go j =
    if j >= len then None
    else
      match s.[j] with
      | '"' -> Some (Buffer.contents buf, j + 1)
      | '\\' ->
          if j + 1 >= len then None
          else
            let c = s.[j + 1] in
            if not (is_qdchar c) then None
            else (
              Buffer.add_char buf c;
              go (j + 2))
      | c ->
          if not (is_qdchar c) then None
          else (
            Buffer.add_char buf c;
            go (j + 1))
  in
  go (i + 1)

let split_rel s =
  let len = String.length s in
  let rec go acc i =
    let i = skip_ows s i len in
    if i >= len then List.rev acc
    else
      let rec end_tok j =
        if j < len && s.[j] <> ' ' && s.[j] <> '\t' then end_tok (j + 1) else j
      in
      let j = end_tok i in
      go (String.lowercase_ascii (String.sub s i (j - i)) :: acc) j
  in
  go [] 0

(* Advance to next comma outside quotes/angle brackets for error recovery. *)
let skip_to_next_entry s i len =
  let rec go in_q in_a j =
    if j >= len then len
    else if in_q then
      match s.[j] with
      | '\\' -> go true in_a (min len (j + 2))
      | '"' -> go false in_a (j + 1)
      | _ -> go true in_a (j + 1)
    else if in_a then
      if s.[j] = '>' then go false false (j + 1) else go false true (j + 1)
    else
      match s.[j] with
      | ',' -> j + 1
      | '"' -> go true false (j + 1)
      | '<' -> go false true (j + 1)
      | _ -> go false false (j + 1)
  in
  go false false i

let parse s =
  let len = String.length s in
  let rec parse_entries acc i =
    let i = skip_ows s i len in
    if i >= len then List.rev acc
    else if s.[i] = ',' then parse_entries acc (i + 1)
    else if s.[i] <> '<' then parse_entries acc (skip_to_next_entry s i len)
    else
      match String.index_from_opt s (i + 1) '>' with
      | None -> List.rev acc
      | Some gt -> (
          let target = String.trim (String.sub s (i + 1) (gt - i - 1)) in
          let rec parse_params pacc i =
            let i = skip_ows s i len in
            if i >= len then Ok (List.rev pacc, i)
            else if s.[i] = ',' then Ok (List.rev pacc, i + 1)
            else if s.[i] <> ';' then Error (skip_to_next_entry s i len)
            else
              let i = skip_ows s (i + 1) len in
              if i >= len || s.[i] = ',' then
                Ok (List.rev pacc, if i < len then i + 1 else i)
              else if s.[i] = ';' then parse_params pacc i
              else
                match scan_token s i len with
                | None -> Error (skip_to_next_entry s i len)
                | Some (name, i) ->
                    let name = String.lowercase_ascii name in
                    let i = skip_ows s i len in
                    if i >= len || s.[i] = ',' || s.[i] = ';' then
                      parse_params ((name, "") :: pacc) i
                    else if s.[i] <> '=' then Error (skip_to_next_entry s i len)
                    else
                      let i = skip_ows s (i + 1) len in
                      if i >= len then Error i
                      else if s.[i] = '"' then
                        match scan_quoted s i len with
                        | Some (v, i) -> parse_params ((name, v) :: pacc) i
                        | None -> Error len
                      else
                        let rec scan_unquoted j =
                          if j < len && s.[j] <> ';' && s.[j] <> ',' then
                            scan_unquoted (j + 1)
                          else j
                        in
                        let j = scan_unquoted i in
                        let v = String.trim (String.sub s i (j - i)) in
                        if not (Headers.is_value v) then
                          Error (skip_to_next_entry s j len)
                        else parse_params ((name, v) :: pacc) j
          in
          if not (Url.is_target target) then
            parse_entries acc (skip_to_next_entry s (gt + 1) len)
          else
            match parse_params [] (gt + 1) with
            | Error next_i -> parse_entries acc next_i
            | Ok (params, next_i) ->
                (* RFC 8288 §3.3: only the first rel parameter is significant. *)
                let rel =
                  match List.assoc_opt "rel" params with
                  | Some r -> split_rel r
                  | None -> []
                in
                parse_entries ({ target; rel; params } :: acc) next_i)
  in
  parse_entries [] 0

let find ~rel links =
  let wanted = String.lowercase_ascii rel in
  List.find_map
    (fun l -> if List.mem wanted l.rel then Some l.target else None)
    links

let quote_value v =
  let buf = Buffer.create (String.length v + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      if c = '"' || c = '\\' then Buffer.add_char buf '\\';
      Buffer.add_char buf c)
    v;
  Buffer.add_char buf '"';
  Buffer.contents buf

let format_one l =
  if (not (Url.is_target l.target)) || String.contains l.target '>' then
    invalid_arg "Navette_kit.Link.to_string: invalid link target";
  let params =
    let has_rel =
      List.exists (fun (k, _) -> String.lowercase_ascii k = "rel") l.params
    in
    if (not has_rel) && l.rel <> [] then
      ("rel", String.concat " " l.rel) :: l.params
    else l.params
  in
  let pstr =
    List.rev
      (List.rev_map
         (fun (k, v) ->
           if not (Headers.is_name k) then
             invalid_arg "Navette_kit.Link.to_string: invalid parameter name";
           if not (Headers.is_value v) then
             invalid_arg "Navette_kit.Link.to_string: invalid parameter value";
           if v = "" then "; " ^ k
           else if String.lowercase_ascii k = "rel" || not (Headers.is_name v)
           then "; " ^ k ^ "=" ^ quote_value v
           else "; " ^ k ^ "=" ^ v)
         params)
  in
  "<" ^ l.target ^ ">" ^ String.concat "" pstr

let to_string links =
  String.concat ", " (List.rev (List.rev_map format_one links))
