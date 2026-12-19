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

let encode ~boundary parts =
  if not (valid_boundary boundary) then
    invalid_arg "Navette_kit.Multipart.encode: invalid boundary";
  let buf = Buffer.create 256 in
  List.iter
    (fun p ->
      Buffer.add_string buf "--";
      Buffer.add_string buf boundary;
      Buffer.add_string buf "\r\nContent-Disposition: form-data; name=\"";
      Buffer.add_string buf (escape_param p.name);
      Buffer.add_char buf '"';
      (match p.filename with
      | Some fn ->
          Buffer.add_string buf "; filename=\"";
          Buffer.add_string buf (escape_param fn);
          Buffer.add_char buf '"'
      | None -> ());
      Buffer.add_string buf "\r\n";
      (match p.content_type with
      | Some ct ->
          if not (Headers.is_value ct) then
            invalid_arg "Navette_kit.Multipart.encode: invalid content-type";
          Buffer.add_string buf "Content-Type: ";
          Buffer.add_string buf ct;
          Buffer.add_string buf "\r\n"
      | None -> ());
      Buffer.add_string buf "\r\n";
      Buffer.add_string buf p.data;
      Buffer.add_string buf "\r\n")
    parts;
  Buffer.add_string buf "--";
  Buffer.add_string buf boundary;
  Buffer.add_string buf "--\r\n";
  ("multipart/form-data; boundary=" ^ boundary, Buffer.contents buf)

let boundary_of_content_type ct =
  match Media_type.parse ct with
  | Some mt when mt.typ = "multipart" -> (
      match List.assoc_opt "boundary" mt.params with
      | Some b when b <> "" && String.length b <= 70 -> Some b
      | _ -> None)
  | _ -> None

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

let parse_disp_params v =
  let len = String.length v in
  let skip_ows i =
    let rec go i =
      if i < len && (v.[i] = ' ' || v.[i] = '\t') then go (i + 1) else i
    in
    go i
  in
  let rec go acc i =
    let i = skip_ows i in
    if i >= len then acc
    else
      match String.index_from_opt v i ';' with
      | None -> acc
      | Some semi -> (
          let i = skip_ows (semi + 1) in
          if i >= len then acc
          else
            match String.index_from_opt v i '=' with
            | None -> acc
            | Some eq ->
                let k =
                  String.lowercase_ascii (String.trim (String.sub v i (eq - i)))
                in
                let j = skip_ows (eq + 1) in
                if j >= len then acc
                else if v.[j] = '"' then
                  let buf = Buffer.create 16 in
                  let rec q k_i =
                    if k_i >= len then (Buffer.contents buf, len)
                    else
                      match v.[k_i] with
                      | '"' -> (Buffer.contents buf, k_i + 1)
                      | '\\' when k_i + 1 < len ->
                          Buffer.add_char buf v.[k_i + 1];
                          q (k_i + 2)
                      | c ->
                          Buffer.add_char buf c;
                          q (k_i + 1)
                  in
                  let val_, next_i = q (j + 1) in
                  go ((k, val_) :: acc) next_i
                else
                  let next_i =
                    match String.index_from_opt v j ';' with
                    | Some s -> s
                    | None -> len
                  in
                  let val_ = String.trim (String.sub v j (next_i - j)) in
                  go ((k, val_) :: acc) next_i)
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

let parse ~boundary body =
  if boundary = "" || String.length boundary > 70 then
    Error "invalid multipart boundary"
  else
    let delim = "--" ^ boundary in
    let delim_len = String.length delim in
    let crlf_delim = "\r\n--" ^ boundary in
    let blen = String.length body in
    (* Locate opening delimiter (at start of body or after preamble CRLF) *)
    let first_pos =
      if blen >= delim_len && String.sub body 0 delim_len = delim then Some 0
      else
        match find_sub ~needle:crlf_delim body 0 with
        | Some i -> Some (i + 2)
        | None -> None
    in
    match first_pos with
    | None -> Error "opening multipart boundary not found"
    | Some start ->
        let rec loop acc pos =
          let after = pos + delim_len in
          if after + 2 <= blen && String.sub body after 2 = "--" then
            Ok (List.rev acc)
          else if after + 2 > blen || String.sub body after 2 <> "\r\n" then
            Error "expected CRLF after multipart boundary"
          else
            let part_start = after + 2 in
            match find_sub ~needle:crlf_delim body part_start with
            | None -> Error "closing multipart boundary not found"
            | Some next_crlf -> (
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
                                let filename =
                                  match Content_disposition.filename cd with
                                  | Some _ as f -> f
                                  | None -> List.assoc_opt "filename" params
                                in
                                let content_type =
                                  Headers.get hdrs "content-type"
                                in
                                loop
                                  ({ name; filename; content_type; data } :: acc)
                                  (next_crlf + 2)))))
        in
        loop [] start
