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

let latin1_to_utf8 s =
  let len = String.length s in
  let buf = Buffer.create len in
  for i = 0 to len - 1 do
    let c = Char.code (String.unsafe_get s i) in
    if c < 0x80 then Buffer.add_char buf (Char.unsafe_chr c)
    else (
      Buffer.add_char buf (Char.unsafe_chr (0xc0 lor (c lsr 6)));
      Buffer.add_char buf (Char.unsafe_chr (0x80 lor (c land 0x3f))))
  done;
  Buffer.contents buf

(* RFC 8187 ext-value: charset "'" [ language ] "'" value-chars *)
let decode_ext_value v =
  match String.index_opt v '\'' with
  | None -> None
  | Some i -> (
      match String.index_from_opt v (i + 1) '\'' with
      | None -> None
      | Some j -> (
          let charset = String.lowercase_ascii (String.sub v 0 i) in
          let encoded = String.sub v (j + 1) (String.length v - j - 1) in
          match charset with
          | "utf-8" | "utf8" -> Pct.decode ~plus_as_space:false encoded
          | "iso-8859-1" ->
              Option.map latin1_to_utf8
                (Pct.decode ~plus_as_space:false encoded)
          | "us-ascii" -> (
              match Pct.decode ~plus_as_space:false encoded with
              | Some s when String.for_all (fun c -> Char.code c < 0x80) s ->
                  Some s
              | _ -> None)
          | _ -> None))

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

let basename name =
  let cut =
    match (String.rindex_opt name '/', String.rindex_opt name '\\') with
    | None, None -> 0
    | Some i, None | None, Some i -> i + 1
    | Some i, Some j -> max i j + 1
  in
  let base = String.sub name cut (String.length name - cut) in
  if
    base = "" || base = "." || base = ".."
    || String.exists (fun c -> c < ' ' || c = '\x7f') base
    || not (String.is_valid_utf_8 base)
  then None
  else Some base
