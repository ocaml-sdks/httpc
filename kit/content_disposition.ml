let skip_ows s i len =
  let rec go i =
    if i < len && (s.[i] = ' ' || s.[i] = '\t') then go (i + 1) else i
  in
  go i

let is_tchar = function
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

let scan_quoted s i len =
  let buf = Buffer.create 16 in
  let rec go j =
    if j >= len then None
    else
      match s.[j] with
      | '"' -> Some (Buffer.contents buf, j + 1)
      | '\\' ->
          if j + 1 >= len then None
          else (
            Buffer.add_char buf s.[j + 1];
            go (j + 2))
      | c ->
          Buffer.add_char buf c;
          go (j + 1)
  in
  go (i + 1)

(* RFC 8187 ext-value: charset "'" [ language ] "'" value-chars *)
let decode_ext_value v =
  match String.index_opt v '\'' with
  | None -> None
  | Some i -> (
      match String.index_from_opt v (i + 1) '\'' with
      | None -> None
      | Some j ->
          let charset = String.lowercase_ascii (String.sub v 0 i) in
          let encoded = String.sub v (j + 1) (String.length v - j - 1) in
          if
            charset = "utf-8" || charset = "utf8" || charset = "iso-8859-1"
            || charset = "us-ascii"
          then Pct.decode ~plus_as_space:false encoded
          else None)

let parse_params s =
  let len = String.length s in
  let i = skip_ows s 0 len in
  (* Skip disposition-type token *)
  match scan_token s i len with
  | None -> []
  | Some (_, i) ->
      let rec go acc i =
        let i = skip_ows s i len in
        if i >= len || s.[i] <> ';' then List.rev acc
        else
          let i = skip_ows s (i + 1) len in
          if i >= len then List.rev acc
          else if s.[i] = ';' then go acc i
          else
            match scan_token s i len with
            | None -> List.rev acc
            | Some (name, i) -> (
                let name = String.lowercase_ascii name in
                let i = skip_ows s i len in
                if i >= len || s.[i] <> '=' then List.rev acc
                else
                  let i = skip_ows s (i + 1) len in
                  if i >= len then List.rev acc
                  else
                    let v =
                      if s.[i] = '"' then scan_quoted s i len
                      else
                        let rec scan_val j =
                          if j < len && s.[j] <> ';' then scan_val (j + 1)
                          else j
                        in
                        let j = scan_val i in
                        Some (String.trim (String.sub s i (j - i)), j)
                    in
                    match v with
                    | None -> List.rev acc
                    | Some (value, i) -> go ((name, value) :: acc) i)
      in
      go [] i

let filename s =
  let params = parse_params s in
  let ext =
    List.find_map
      (fun (k, v) -> if k = "filename*" then decode_ext_value v else None)
      params
  in
  match ext with Some f -> Some f | None -> List.assoc_opt "filename" params

let is_ascii_printable s = String.for_all (fun c -> c >= ' ' && c <= '~') s

let quote_filename f =
  let buf = Buffer.create (String.length f + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      if c = '"' || c = '\\' then Buffer.add_char buf '\\';
      if c >= ' ' && c <= '~' then Buffer.add_char buf c
      else Buffer.add_char buf '_')
    f;
  Buffer.add_char buf '"';
  Buffer.contents buf

let build kind ?filename () =
  match filename with
  | None -> kind
  | Some f ->
      if is_ascii_printable f then kind ^ "; filename=" ^ quote_filename f
      else
        let ascii_fallback = quote_filename f in
        let encoded = Pct.encode Pct.unreserved f in
        kind ^ "; filename=" ^ ascii_fallback ^ "; filename*=UTF-8''" ^ encoded

let attachment ?filename () = build "attachment" ?filename ()
let inline ?filename () = build "inline" ?filename ()
