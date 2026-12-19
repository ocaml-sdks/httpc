type t = { typ : string; subtype : string; params : (string * string) list }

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
  (* assumes s.[i] = '"' *)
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

let parse s =
  let len = String.length s in
  let i = skip_ows s 0 len in
  match scan_token s i len with
  | None -> None
  | Some (typ, i) -> (
      if i >= len || s.[i] <> '/' then None
      else
        match scan_token s (i + 1) len with
        | None -> None
        | Some (subtype, i) -> (
            let rec parse_params acc i =
              let i = skip_ows s i len in
              if i >= len then Some (List.rev acc)
              else if s.[i] <> ';' then None
              else
                let i = skip_ows s (i + 1) len in
                if i >= len then Some (List.rev acc)
                else if s.[i] = ';' then parse_params acc i
                else
                  match scan_token s i len with
                  | None -> None
                  | Some (name, i) -> (
                      let i = skip_ows s i len in
                      if i >= len || s.[i] <> '=' then None
                      else
                        let i = skip_ows s (i + 1) len in
                        if i >= len then None
                        else
                          let v =
                            if s.[i] = '"' then scan_quoted s i len
                            else scan_token s i len
                          in
                          match v with
                          | None -> None
                          | Some (value, i) ->
                              parse_params
                                ((String.lowercase_ascii name, value) :: acc)
                                i)
            in
            match parse_params [] i with
            | None -> None
            | Some params ->
                Some
                  {
                    typ = String.lowercase_ascii typ;
                    subtype = String.lowercase_ascii subtype;
                    params;
                  }))

let essence t = t.typ ^ "/" ^ t.subtype
let charset t = List.assoc_opt "charset" t.params

let is_json t =
  (t.typ = "application" && t.subtype = "json")
  ||
  let n = String.length t.subtype in
  n > 5 && String.sub t.subtype (n - 5) 5 = "+json"

let is_event_stream t = t.typ = "text" && t.subtype = "event-stream"

let quote_if_needed v =
  if Headers.is_name v then v
  else
    let buf = Buffer.create (String.length v + 4) in
    Buffer.add_char buf '"';
    String.iter
      (fun c ->
        if c = '"' || c = '\\' then Buffer.add_char buf '\\';
        Buffer.add_char buf c)
      v;
    Buffer.add_char buf '"';
    Buffer.contents buf

let to_string t =
  if not (Headers.is_name t.typ && Headers.is_name t.subtype) then
    invalid_arg "Navette_kit.Media_type.to_string: invalid type or subtype";
  let base = t.typ ^ "/" ^ t.subtype in
  match t.params with
  | [] -> base
  | ps ->
      let parts =
        List.rev
          (List.rev_map
             (fun (k, v) ->
               if not (Headers.is_name k) then
                 invalid_arg
                   "Navette_kit.Media_type.to_string: invalid parameter name";
               if not (Headers.is_value v) then
                 invalid_arg
                   "Navette_kit.Media_type.to_string: invalid parameter value";
               k ^ "=" ^ quote_if_needed v)
             ps)
      in
      base ^ "; " ^ String.concat "; " parts
