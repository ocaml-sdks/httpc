let b64_alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let b64_encode s =
  let len = String.length s in
  if len = 0 then ""
  else
    let out_len = (len + 2) / 3 * 4 in
    let out = Bytes.create out_len in
    let rec loop i j =
      if i >= len then ()
      else
        let b0 = Char.code (String.unsafe_get s i) in
        let b1 =
          if i + 1 < len then Char.code (String.unsafe_get s (i + 1)) else 0
        in
        let b2 =
          if i + 2 < len then Char.code (String.unsafe_get s (i + 2)) else 0
        in
        let n = (b0 lsl 16) lor (b1 lsl 8) lor b2 in
        Bytes.unsafe_set out j
          (String.unsafe_get b64_alphabet ((n lsr 18) land 0x3f));
        Bytes.unsafe_set out (j + 1)
          (String.unsafe_get b64_alphabet ((n lsr 12) land 0x3f));
        Bytes.unsafe_set out (j + 2)
          (if i + 1 < len then
             String.unsafe_get b64_alphabet ((n lsr 6) land 0x3f)
           else '=');
        Bytes.unsafe_set out (j + 3)
          (if i + 2 < len then String.unsafe_get b64_alphabet (n land 0x3f)
           else '=');
        loop (i + 3) (j + 4)
    in
    loop 0 0;
    Bytes.unsafe_to_string out

let b64_dec_table =
  Array.init 256 (fun code ->
      match Char.chr code with
      | 'A' .. 'Z' -> code - Char.code 'A'
      | 'a' .. 'z' -> code - Char.code 'a' + 26
      | '0' .. '9' -> code - Char.code '0' + 52
      | '+' -> 62
      | '/' -> 63
      | _ -> -1)

let b64_decode s =
  let len = String.length s in
  if len = 0 then Some ""
  else if len mod 4 <> 0 then None
  else
    let pad =
      if s.[len - 1] = '=' then if s.[len - 2] = '=' then 2 else 1 else 0
    in
    let out_len = (len / 4 * 3) - pad in
    let out = Bytes.create out_len in
    let rec loop i j =
      if i >= len then Some (Bytes.unsafe_to_string out)
      else
        let c0 = b64_dec_table.(Char.code s.[i])
        and c1 = b64_dec_table.(Char.code s.[i + 1]) in
        let is_last = i + 4 = len in
        let c2 =
          if is_last && pad = 2 then 0 else b64_dec_table.(Char.code s.[i + 2])
        and c3 =
          if is_last && pad >= 1 then 0 else b64_dec_table.(Char.code s.[i + 3])
        in
        if c0 < 0 || c1 < 0 || c2 < 0 || c3 < 0 then None
        else
          let n = (c0 lsl 18) lor (c1 lsl 12) lor (c2 lsl 6) lor c3 in
          Bytes.unsafe_set out j (Char.unsafe_chr ((n lsr 16) land 0xff));
          if j + 1 < out_len then
            Bytes.unsafe_set out (j + 1) (Char.unsafe_chr ((n lsr 8) land 0xff));
          if j + 2 < out_len then
            Bytes.unsafe_set out (j + 2) (Char.unsafe_chr (n land 0xff));
          loop (i + 4) (j + 3)
    in
    loop 0 0

let basic ~user ~password =
  if String.contains user ':' then
    invalid_arg "Navette_kit.Auth.basic: user cannot contain ':'";
  "Basic " ^ b64_encode (user ^ ":" ^ password)

let bearer token = "Bearer " ^ token

let split_scheme value =
  let s = String.trim value in
  let len = String.length s in
  let rec find_sp i =
    if i >= len then None
    else if s.[i] = ' ' || s.[i] = '\t' then Some i
    else find_sp (i + 1)
  in
  match find_sp 0 with
  | None -> None
  | Some sp ->
      let scheme = String.lowercase_ascii (String.sub s 0 sp) in
      let rest = String.trim (String.sub s (sp + 1) (len - sp - 1)) in
      Some (scheme, rest)

let parse_basic value =
  match split_scheme value with
  | Some ("basic", b64) when b64 <> "" -> (
      match b64_decode b64 with
      | None -> None
      | Some decoded -> (
          match String.index_opt decoded ':' with
          | None -> None
          | Some i ->
              Some
                ( String.sub decoded 0 i,
                  String.sub decoded (i + 1) (String.length decoded - i - 1) )))
  | _ -> None

let parse_bearer value =
  match split_scheme value with
  | Some ("bearer", token) when token <> "" -> Some token
  | _ -> None

type challenge = { scheme : string; params : (string * string) list }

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

let is_token68_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' | '~' | '+' | '/' ->
      true
  | _ -> false

let scan_token s i len =
  let rec go j = if j < len && is_tchar s.[j] then go (j + 1) else j in
  let j = go i in
  if j = i then None else Some (String.sub s i (j - i), j)

let scan_token68 s i len =
  let rec go j = if j < len && is_token68_char s.[j] then go (j + 1) else j in
  let j = go i in
  if j = i then None
  else
    let rec eqs k = if k < len && s.[k] = '=' then eqs (k + 1) else k in
    let k = eqs j in
    Some (String.sub s i (k - i), k)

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

(* After a scheme or comma, distinguish an auth-param (token BWS '=' BWS
   (token / quoted-string)) from a token68 with trailing '=' padding (such as
   "abc123=="). *)
let looks_like_param s i len =
  match scan_token s i len with
  | None -> false
  | Some (_, j) ->
      let j = skip_ows s j len in
      if j >= len || s.[j] <> '=' then false
      else
        let k = skip_ows s (j + 1) len in
        k < len && (s.[k] = '"' || (is_tchar s.[k] && s.[k] <> '='))

let challenges s =
  let len = String.length s in
  let rec skip_commas i =
    let i = skip_ows s i len in
    if i < len && s.[i] = ',' then skip_commas (i + 1) else i
  in
  let rec parse_challenges acc i =
    let i = skip_commas i in
    if i >= len then List.rev acc
    else
      match scan_token s i len with
      | None -> List.rev acc
      | Some (scheme, i) -> (
          let scheme = String.lowercase_ascii scheme in
          let j = skip_ows s i len in
          if j >= len then List.rev ({ scheme; params = [] } :: acc)
          else if s.[j] = ',' then
            parse_challenges ({ scheme; params = [] } :: acc) (j + 1)
          else if j = i then
            (* No whitespace after scheme *)
            List.rev acc
          else if looks_like_param s j len then
            let rec parse_params pacc k =
              let k = skip_ows s k len in
              if k >= len then (List.rev pacc, k)
              else if s.[k] = ',' then
                let k' = skip_commas (k + 1) in
                if k' < len && looks_like_param s k' len then
                  parse_params pacc k'
                else (List.rev pacc, k')
              else
                match scan_token s k len with
                | None -> (List.rev pacc, len)
                | Some (name, k) -> (
                    let k = skip_ows s k len in
                    if k >= len || s.[k] <> '=' then (List.rev pacc, len)
                    else
                      let k = skip_ows s (k + 1) len in
                      if k >= len then (List.rev pacc, len)
                      else
                        let v =
                          if s.[k] = '"' then scan_quoted s k len
                          else scan_token s k len
                        in
                        match v with
                        | None -> (List.rev pacc, len)
                        | Some (value, k) ->
                            parse_params
                              ((String.lowercase_ascii name, value) :: pacc)
                              k)
            in
            let params, next_i = parse_params [] j in
            parse_challenges ({ scheme; params } :: acc) next_i
          else
            (* token68 (possibly followed by comma) or next scheme *)
            match scan_token68 s j len with
            | Some (tok, k) ->
                let k' = skip_ows s k len in
                if k' >= len || s.[k'] = ',' then
                  parse_challenges
                    ({ scheme; params = [ ("", tok) ] } :: acc)
                    k'
                else
                  (* Next token isn't comma/EOF, e.g. new scheme *)
                  parse_challenges ({ scheme; params = [] } :: acc) j
            | None -> parse_challenges ({ scheme; params = [] } :: acc) j)
  in
  parse_challenges [] 0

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

let challenge_to_string c =
  let scheme =
    if c.scheme = "" then ""
    else
      String.make 1 (Char.uppercase_ascii c.scheme.[0])
      ^ String.sub c.scheme 1 (String.length c.scheme - 1)
  in
  match c.params with
  | [] -> scheme
  | [ ("", tok) ] -> scheme ^ " " ^ tok
  | ps ->
      scheme ^ " "
      ^ String.concat ", " (List.map (fun (k, v) -> k ^ "=" ^ quote_value v) ps)
