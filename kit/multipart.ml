type part = {
  name : string;
  filename : string option;
  content_type : string option;
  data : string;
}

let valid_boundary b =
  let n = String.length b in
  n > 0 && n <= 70
  && String.for_all
       (function
         | 'a' .. 'z'
         | 'A' .. 'Z'
         | '0' .. '9'
         | '\'' | '(' | ')' | '+' | '_' | ',' | '-' | '.' | '/' | ':' | '='
         | '?' ->
             true
         | _ -> false)
       b

(* Names and filenames, as browsers write them (HTML's
   multipart/form-data encoding): '"', CR and LF percent-encoded, and every
   other byte as it is, backslashes included. *)
let escape_param s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (function
      | '"' -> Buffer.add_string buf "%22"
      | '\r' -> Buffer.add_string buf "%0D"
      | '\n' -> Buffer.add_string buf "%0A"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

(* What fetch's multipart/form-data parser decodes of a name or a filename:
   the three escapes above, and no others. *)
let unescape_param s =
  if not (String.contains s '%') then s
  else
    let len = String.length s in
    let buf = Buffer.create len in
    let rec go i =
      if i >= len then Buffer.contents buf
      else if s.[i] = '%' && i + 2 < len then (
        match String.sub s (i + 1) 2 with
        | "22" ->
            Buffer.add_char buf '"';
            go (i + 3)
        | "0D" ->
            Buffer.add_char buf '\r';
            go (i + 3)
        | "0A" ->
            Buffer.add_char buf '\n';
            go (i + 3)
        | _ ->
            Buffer.add_char buf '%';
            go (i + 1))
      else (
        Buffer.add_char buf s.[i];
        go (i + 1))
    in
    go 0

(* Find needle in haystack starting at pos. *)
let find_sub ~needle haystack pos =
  let hlen = String.length haystack and nlen = String.length needle in
  if nlen = 0 then Some pos
  else
    let last = hlen - nlen in
    let rec go i =
      if i > last then None
      else
        let rec eq j =
          if j = nlen then true
          else if
            String.unsafe_get haystack (i + j) = String.unsafe_get needle j
          then eq (j + 1)
          else false
        in
        if eq 0 then Some i else go (i + 1)
    in
    go pos

let check_boundary what boundary =
  if not (valid_boundary boundary) then
    invalid_arg ("Navette_kit.Multipart." ^ what ^ ": invalid boundary")

let add_part_header what buf ~boundary ?filename ?content_type name =
  Buffer.add_string buf "--";
  Buffer.add_string buf boundary;
  Buffer.add_string buf "\r\nContent-Disposition: form-data; name=\"";
  Buffer.add_string buf (escape_param name);
  Buffer.add_char buf '"';
  (match filename with
  | Some fn ->
      Buffer.add_string buf "; filename=\"";
      Buffer.add_string buf (escape_param fn);
      Buffer.add_char buf '"'
  | None -> ());
  Buffer.add_string buf "\r\n";
  (match content_type with
  | Some ct ->
      if not (Headers.is_value ct) then
        invalid_arg ("Navette_kit.Multipart." ^ what ^ ": invalid content-type");
      Buffer.add_string buf "Content-Type: ";
      Buffer.add_string buf ct;
      Buffer.add_string buf "\r\n"
  | None -> ());
  Buffer.add_string buf "\r\n"

let part_header ~boundary ?filename ?content_type name =
  check_boundary "part_header" boundary;
  let buf = Buffer.create 256 in
  add_part_header "part_header" buf ~boundary ?filename ?content_type name;
  Buffer.contents buf

let part_end = "\r\n"

let closing ~boundary =
  check_boundary "closing" boundary;
  "--" ^ boundary ^ "--\r\n"

let content_type ~boundary =
  check_boundary "content_type" boundary;
  Media_type.to_string
    {
      Media_type.typ = "multipart";
      subtype = "form-data";
      params = [ ("boundary", boundary) ];
    }

let encode ~boundary parts =
  check_boundary "encode" boundary;
  let delim = "--" ^ boundary in
  let buf = Buffer.create 256 in
  List.iter
    (fun p ->
      if find_sub ~needle:delim p.data 0 <> None then
        invalid_arg
          "Navette_kit.Multipart.encode: part data contains multipart boundary";
      add_part_header "encode" buf ~boundary ?filename:p.filename
        ?content_type:p.content_type p.name;
      Buffer.add_string buf p.data;
      Buffer.add_string buf part_end)
    parts;
  Buffer.add_string buf (closing ~boundary);
  (content_type ~boundary, Buffer.contents buf)

let boundary_of_content_type ct =
  match Media_type.parse ct with
  | Some mt when mt.typ = "multipart" -> (
      match List.assoc_opt "boundary" mt.params with
      | Some b when valid_boundary b -> Some b
      | _ -> None)
  | _ -> None

let parse_disp_params v =
  let len = String.length v in
  let skip_ows i =
    let rec go i =
      if i < len && (v.[i] = ' ' || v.[i] = '\t') then go (i + 1) else i
    in
    go i
  in
  let rec skip_to_semi i =
    if i >= len then len
    else
      match v.[i] with
      | ';' -> i
      | '"' ->
          (* Browsers write no backslash escapes: a backslash is a
             character. *)
          let rec in_q j =
            if j >= len then len
            else
              match v.[j] with '"' -> skip_to_semi (j + 1) | _ -> in_q (j + 1)
          in
          in_q (i + 1)
      | _ -> skip_to_semi (i + 1)
  in
  let rec go acc i =
    let i = skip_to_semi i in
    if i >= len then acc
    else
      let i = skip_ows (i + 1) in
      if i >= len then acc
      else if v.[i] = ';' then go acc i
      else
        let rec end_key j =
          if j < len && v.[j] <> '=' && v.[j] <> ';' then end_key (j + 1) else j
        in
        let k_end = end_key i in
        if k_end >= len || v.[k_end] <> '=' then
          (* Valueless parameter: skip and continue at next ';'. *)
          go acc k_end
        else
          let k =
            String.lowercase_ascii (String.trim (String.sub v i (k_end - i)))
          in
          let j = skip_ows (k_end + 1) in
          if j >= len then acc
          else if v.[j] = '"' then
            let buf = Buffer.create 16 in
            let rec q k_i =
              if k_i >= len then (Buffer.contents buf, len)
              else
                match v.[k_i] with
                | '"' -> (Buffer.contents buf, k_i + 1)
                | c ->
                    Buffer.add_char buf c;
                    q (k_i + 1)
            in
            let val_, next_i = q (j + 1) in
            let acc = if k = "" then acc else (k, val_) :: acc in
            go acc next_i
          else
            let next_i =
              match String.index_from_opt v j ';' with
              | Some s -> s
              | None -> len
            in
            let val_ = String.trim (String.sub v j (next_i - j)) in
            let acc = if k = "" then acc else (k, val_) :: acc in
            go acc next_i
  in
  List.rev (go [] 0)

let parse_part_headers raw =
  let lines =
    let rec split acc i =
      match find_sub ~needle:"\r\n" raw i with
      | Some j -> split (String.sub raw i (j - i) :: acc) (j + 2)
      | None ->
          if i < String.length raw then
            List.rev (String.sub raw i (String.length raw - i) :: acc)
          else List.rev acc
    in
    split [] 0
  in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | "" :: rest -> go acc rest
    | line :: rest -> (
        match String.index_opt line ':' with
        | None -> Error "malformed multipart header line"
        | Some colon ->
            let name = String.trim (String.sub line 0 colon) in
            let value =
              String.trim
                (String.sub line (colon + 1) (String.length line - colon - 1))
            in
            if not (Headers.is_name name) then
              Error "invalid multipart header name"
            else go ((name, value) :: acc) rest)
  in
  go [] lines

(* Check what follows ["--boundary"] at [after] per RFC 2046 §5.1.1:
   either ["--"] (closing delimiter) or optional LWSP then CRLF. *)
let classify_after_delim body blen after =
  if after + 2 <= blen && body.[after] = '-' && body.[after + 1] = '-' then
    Some `End
  else
    let rec skip_lwsp j =
      if j < blen && (body.[j] = ' ' || body.[j] = '\t') then skip_lwsp (j + 1)
      else j
    in
    let j = skip_lwsp after in
    if j + 2 <= blen && body.[j] = '\r' && body.[j + 1] = '\n' then
      Some (`Part (j + 2))
    else None

let find_next_delim body blen ~crlf_delim start =
  let dlen = String.length crlf_delim in
  let rec go pos =
    match find_sub ~needle:crlf_delim body pos with
    | None -> None
    | Some i -> (
        match classify_after_delim body blen (i + dlen) with
        | Some kind -> Some (i, kind)
        | None -> go (i + 1))
  in
  go start

let parse ~boundary body =
  if not (valid_boundary boundary) then Error "invalid multipart boundary"
  else
    let delim = "--" ^ boundary in
    let delim_len = String.length delim in
    let crlf_delim = "\r\n--" ^ boundary in
    let blen = String.length body in
    (* Locate opening delimiter (at start of body or after preamble CRLF). *)
    let first =
      if blen >= delim_len && String.sub body 0 delim_len = delim then
        match classify_after_delim body blen delim_len with
        | Some kind -> Some kind
        | None -> Option.map snd (find_next_delim body blen ~crlf_delim 0)
      else Option.map snd (find_next_delim body blen ~crlf_delim 0)
    in
    match first with
    | None -> Error "opening multipart boundary not found"
    | Some first_kind ->
        let rec loop acc = function
          | `End -> Ok (List.rev acc)
          | `Part part_start -> (
              match find_next_delim body blen ~crlf_delim part_start with
              | None -> Error "closing multipart boundary not found"
              | Some (next_crlf, next_kind) -> (
                  let raw_part =
                    String.sub body part_start (next_crlf - part_start)
                  in
                  match find_sub ~needle:"\r\n\r\n" raw_part 0 with
                  | None -> Error "missing blank line in multipart part"
                  | Some hdr_end -> (
                      let hdr_raw = String.sub raw_part 0 hdr_end in
                      let data =
                        String.sub raw_part (hdr_end + 4)
                          (String.length raw_part - hdr_end - 4)
                      in
                      match parse_part_headers hdr_raw with
                      | Error _ as e -> e
                      | Ok hdrs -> (
                          match Headers.get hdrs "content-disposition" with
                          | None -> Error "missing Content-Disposition in part"
                          | Some cd -> (
                              let params = parse_disp_params cd in
                              match List.assoc_opt "name" params with
                              | None ->
                                  Error "missing name in Content-Disposition"
                              | Some name ->
                                  let name = unescape_param name in
                                  (* RFC 7578 forbids filename*, and
                                     browsers ignore it. *)
                                  let filename =
                                    Option.map unescape_param
                                      (List.assoc_opt "filename" params)
                                  in
                                  let content_type =
                                    Headers.get hdrs "content-type"
                                  in
                                  loop
                                    ({ name; filename; content_type; data }
                                    :: acc)
                                    next_kind)))))
        in
        loop [] first_kind
