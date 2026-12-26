type part = {
  name : string;
  filename : string option;
  content_type : string option;
  data : string;
}

(* RFC 2046 §5.1.1: a space may be anywhere but at the end. *)
let valid_boundary b =
  let n = String.length b in
  n > 0 && n <= 70
  && b.[n - 1] <> ' '
  && String.for_all
       (function
         | 'a' .. 'z'
         | 'A' .. 'Z'
         | '0' .. '9'
         | '\'' | '(' | ')' | '+' | '_' | ',' | '-' | '.' | '/' | ':' | '='
         | '?' | ' ' ->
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

let skip_ows s i =
  let len = String.length s in
  let rec go i =
    if i < len && (s.[i] = ' ' || s.[i] = '\t') then go (i + 1) else i
  in
  go i

(* Where the token at [i] ends. *)
let token_end s i =
  let len = String.length s in
  let rec go i =
    if i < len && Headers.is_name (String.make 1 s.[i]) then go (i + 1) else i
  in
  go i

(* RFC 2045 §5.1 wants quotes around a boundary with a "=", and some clients
   leave them out: [ct] with them, if the first boundary is so. *)
let quote_boundary ct =
  let len = String.length ct in
  let rec value_end i =
    let j = token_end ct i in
    if j < len && ct.[j] = '=' then value_end (j + 1) else j
  in
  let rec go i in_quotes =
    if i >= len then ct
    else
      match ct.[i] with
      | '\\' when in_quotes -> go (i + 2) true
      | '"' -> go (i + 1) (not in_quotes)
      | ';' when not in_quotes ->
          let i = skip_ows ct (i + 1) in
          let j = i + String.length "boundary=" in
          if
            j < len
            && String.lowercase_ascii (String.sub ct i (j - i)) = "boundary="
          then
            let k = value_end j in
            if k = j then ct
            else
              String.sub ct 0 j ^ "\""
              ^ String.sub ct j (k - j)
              ^ "\""
              ^ String.sub ct k (len - k)
          else go i false
      | _ -> go (i + 1) in_quotes
  in
  go 0 false

let boundary_of_content_type ct =
  match Media_type.parse (quote_boundary ct) with
  | Some mt when mt.typ = "multipart" -> (
      match List.assoc_opt "boundary" mt.params with
      | Some b when valid_boundary b -> Some b
      | _ -> None)
  | _ -> None

let parse_disp_params v =
  let len = String.length v in
  let skip_ows i = skip_ows v i in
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

(* The same for the clients that write a quote in a value as ["\\\""], and then
   a backslash as two, such as Go's: [None] if no quote is written so, or if the
   header is not whole when read so. A browser's backslash is only itself, and
   it may be the last character of a value: read so, its quote would not end
   the value, and what follows would not be a parameter. *)
let parse_escaped_disp_params v =
  let len = String.length v in
  let skip i = skip_ows v i in
  let escaped_quote = ref false in
  let quoted i =
    let buf = Buffer.create 16 in
    let rec go i =
      if i >= len then None
      else
        match v.[i] with
        | '"' -> Some (Buffer.contents buf, i + 1)
        | '\\' when i + 1 < len && (v.[i + 1] = '"' || v.[i + 1] = '\\') ->
            if v.[i + 1] = '"' then escaped_quote := true;
            Buffer.add_char buf v.[i + 1];
            go (i + 2)
        | c ->
            Buffer.add_char buf c;
            go (i + 1)
    in
    go i
  in
  (* At the end of a value, or of the type. *)
  let rec params acc i =
    let i = skip i in
    if i >= len then Some (List.rev acc)
    else if v.[i] <> ';' then None
    else
      let i = skip (i + 1) in
      if i >= len || v.[i] = ';' then params acc i
      else
        let e = token_end v i in
        let name = String.sub v i (e - i) in
        if name = "" then None
        else
          let i = skip e in
          if i >= len || v.[i] <> '=' then None
          else
            let i = skip (i + 1) in
            let value =
              if i < len && v.[i] = '"' then quoted (i + 1)
              else
                let stop =
                  Option.value (String.index_from_opt v i ';') ~default:len
                in
                let value = String.trim (String.sub v i (stop - i)) in
                if String.contains value '"' then None else Some (value, stop)
            in
            match value with
            | None -> None
            | Some (value, i) ->
                params ((String.lowercase_ascii name, value) :: acc) i
  in
  match params [] (token_end v (skip 0)) with
  | Some l when !escaped_quote -> Some l
  | Some _ | None -> None

(* Browsers write the control characters of a name or of a filename as they
   are, but for CR and LF. *)
let is_part_value name value =
  if String.lowercase_ascii name = "content-disposition" then
    not (String.exists (fun c -> c = '\r' || c = '\n') value)
  else Headers.is_value value

let trim_ows s =
  let len = String.length s in
  let rec left i =
    if i < len && (s.[i] = ' ' || s.[i] = '\t') then left (i + 1) else i
  in
  let rec right j =
    if j > 0 && (s.[j - 1] = ' ' || s.[j - 1] = '\t') then right (j - 1)
    else j
  in
  let i = left 0 in
  let j = right len in
  if i >= j then "" else String.sub s i (j - i)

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
            let name = String.sub line 0 colon in
            let value =
              trim_ows
                (String.sub line (colon + 1) (String.length line - colon - 1))
            in
            if not (Headers.is_name name) then
              Error "invalid multipart header name"
            else if not (is_part_value name value) then
              Error "invalid multipart header value"
            else go ((name, value) :: acc) rest)
  in
  go [] lines

let missing_disposition = "missing Content-Disposition in part"

(* The name, the filename and the type that a part's headers give. *)
let part_info raw =
  match parse_part_headers raw with
  | Error _ as e -> e
  | Ok hdrs -> (
      match Headers.get hdrs "content-disposition" with
      | None -> Error missing_disposition
      | Some cd -> (
          let params =
            match
              if String.contains cd '\\' then parse_escaped_disp_params cd
              else None
            with
            | Some params -> params
            | None -> parse_disp_params cd
          in
          match List.assoc_opt "name" params with
          | None -> Error "missing name in Content-Disposition"
          | Some name ->
              (* RFC 7578 forbids filename*, and browsers ignore it. *)
              Ok
                ( unescape_param name,
                  Option.map unescape_param (List.assoc_opt "filename" params),
                  Headers.get hdrs "content-type" )))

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

(* Text after the first boundary, on its line. In a part, such a line is data,
   but here the part that it was to open would be lost without an error. *)
let bad_opening = "malformed opening multipart boundary"

(* A part that starts with an empty line has no headers: what follows is its
   data, even if it looks like headers. *)
let no_headers s i =
  String.length s >= i + 2 && s.[i] = '\r' && s.[i + 1] = '\n'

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
        Some delim_len
      else
        Option.map
          (fun i -> i + String.length crlf_delim)
          (find_sub ~needle:crlf_delim body 0)
    in
    match Option.map (classify_after_delim body blen) first with
    | None -> Error "opening multipart boundary not found"
    | Some None -> Error bad_opening
    | Some (Some first_kind) ->
        let rec loop acc = function
          | `End -> Ok (List.rev acc)
          | `Part part_start when no_headers body part_start ->
              Error missing_disposition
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
                      match part_info hdr_raw with
                      | Error _ as e -> e
                      | Ok (name, filename, content_type) ->
                          loop
                            ({ name; filename; content_type; data } :: acc)
                            next_kind)))
        in
        loop [] first_kind

module Parser = struct
  type header = {
    name : string;
    filename : string option;
    content_type : string option;
  }

  type event = Part of header | Data of string | Part_end

  type state =
    | Preamble
    | Head (* a part's headers *)
    | Body of { skip : int }
      (* [skip]: the bytes at the start of [pending] that are the end of the
           headers, a line break which may be the delimiter's too *)
    | Epilogue
    | Failed of string

  type t = {
    delim : string; (* with the line break before it *)
    max_header_size : int;
    mutable pending : string;
    mutable scanned : int;
        (* In [Head]: the end of the headers does not start before. *)
    mutable state : state;
  }

  let create ?(max_header_size = 16 * 1024) ~boundary () =
    check_boundary "Parser.create" boundary;
    if max_header_size < 0 then
      invalid_arg "Navette_kit.Multipart.Parser.create: negative size";
    {
      delim = "\r\n--" ^ boundary;
      max_header_size;
      (* So that a delimiter at the very start is like the others. *)
      pending = "\r\n";
      scanned = 0;
      state = Preamble;
    }

  (* The first delimiter of [s]: where it starts, and what it opens. [`More i]
     if none is whole: one may start at [i]. *)
  let next_delim t s =
    let len = String.length s and dlen = String.length t.delim in
    let rec go pos =
      match find_sub ~needle:t.delim s pos with
      | None ->
          (* The end of [s] may be the start of one. *)
          let rec partial i =
            if i >= len then len
            else if String.sub s i (len - i) = String.sub t.delim 0 (len - i)
            then i
            else partial (i + 1)
          in
          `More (partial (max pos (len - dlen + 1)))
      | Some i -> (
          let after = i + dlen in
          match classify_after_delim s len after with
          | Some kind -> `Delim (i, kind)
          | None ->
              let rec blank j =
                if j < len && (s.[j] = ' ' || s.[j] = '\t') then blank (j + 1)
                else j
              in
              let j = blank after in
              let undecided =
                j = len
                || (j = len - 1 && s.[j] = '\r')
                || (after = len - 1 && s.[after] = '-')
              in
              if undecided then `More i else go (i + 1))
    in
    go 0

  (* The spaces that may follow a delimiter on its line. *)
  let max_padding = 1024
  let from s i = String.sub s i (String.length s - i)

  let rec run t acc =
    let s = t.pending in
    let fail m =
      t.state <- Failed m;
      t.pending <- "";
      acc
    in
    (* What is kept of a delimiter that is not whole. *)
    let keep i acc =
      if String.length s - i > String.length t.delim + max_padding then
        fail "multipart delimiter line too long"
      else (
        t.pending <- from s i;
        acc)
    in
    let opened = function
      | `End ->
          t.pending <- "";
          t.state <- Epilogue
      | `Part j ->
          t.pending <- from s j;
          t.scanned <- 0;
          t.state <- Head
    in
    match t.state with
    | Failed _ -> acc
    | Epilogue ->
        t.pending <- "";
        acc
    | Preamble -> (
        (* Whether a line before [i] starts as a delimiter. *)
        let bad i =
          match find_sub ~needle:t.delim s 0 with
          | Some j -> j < i
          | None -> false
        in
        match next_delim t s with
        | (`More i | `Delim (i, _)) when bad i -> fail bad_opening
        | `More i -> keep i acc
        | `Delim (_, kind) ->
            opened kind;
            run t acc)
    | Head when no_headers s 0 -> fail missing_disposition
    | Head -> (
        match find_sub ~needle:"\r\n\r\n" s t.scanned with
        | Some i when i <= t.max_header_size -> (
            (* A delimiter among the headers ends the part, though its line may
               read as a header: ["--boundary--x: y"]. *)
            match
              ( next_delim t (String.sub s 0 (i + 2)),
                part_info (String.sub s 0 i) )
            with
            | `Delim _, _ -> fail "missing blank line in multipart part"
            | `More _, Error m -> fail m
            | `More _, Ok (name, filename, content_type) ->
                t.pending <- from s (i + 2);
                t.state <- Body { skip = 2 };
                run t (Part { name; filename; content_type } :: acc))
        | None when String.length s - 3 <= t.max_header_size ->
            t.scanned <- max 0 (String.length s - 3);
            acc
        | _ -> fail "multipart part headers too long")
    | Body { skip } -> (
        let data until acc =
          if until > skip then Data (String.sub s skip (until - skip)) :: acc
          else acc
        in
        match next_delim t s with
        | `Delim (i, _) when i < skip ->
            fail "missing blank line in multipart part"
        | `Delim (i, kind) ->
            opened kind;
            run t (Part_end :: data i acc)
        | `More i when i < skip -> keep i acc
        | `More i ->
            t.state <- Body { skip = 0 };
            keep i (data i acc))

  let feed t chunk =
    match t.state with
    | Failed m -> Error m
    | _ -> (
        if chunk <> "" then
          t.pending <- (if t.pending = "" then chunk else t.pending ^ chunk);
        match (run t [], t.state) with
        | [], Failed m -> Error m
        | events, _ -> Ok (List.rev events))

  let finish t =
    match t.state with
    | Epilogue -> Ok ()
    | Failed m -> Error m
    | Preamble -> Error "opening multipart boundary not found"
    | Head | Body _ -> Error "closing multipart boundary not found"
end
