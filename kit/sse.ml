type event = {
  event_type : string option;
  data : string;
  id : string option;
  retry : int option;
}

let default_max_event_size = 16 * 1024 * 1024

let has_crlf s =
  let len = String.length s in
  let rec go i =
    if i >= len then false
    else match String.unsafe_get s i with '\r' | '\n' -> true | _ -> go (i + 1)
  in
  go 0

let has_crlf_or_nul s =
  let len = String.length s in
  let rec go i =
    if i >= len then false
    else
      match String.unsafe_get s i with
      | '\r' | '\n' | '\x00' -> true
      | _ -> go (i + 1)
  in
  go 0

let encode ?event_type ?id ?retry data =
  (match event_type with
  | Some t when has_crlf t ->
      invalid_arg "Navette_kit.Sse.encode: event_type contains CR or LF"
  | _ -> ());
  (match id with
  | Some v when has_crlf_or_nul v ->
      invalid_arg "Navette_kit.Sse.encode: id contains CR, LF, or NUL"
  | _ -> ());
  (match retry with
  | Some r when r < 0 ->
      invalid_arg "Navette_kit.Sse.encode: retry must be non-negative"
  | _ -> ());
  let b = Buffer.create (String.length data + 32) in
  (match event_type with
  | Some t ->
      Buffer.add_string b "event: ";
      Buffer.add_string b t;
      Buffer.add_char b '\n'
  | None -> ());
  (match id with
  | Some v ->
      Buffer.add_string b "id: ";
      Buffer.add_string b v;
      Buffer.add_char b '\n'
  | None -> ());
  (match retry with
  | Some r ->
      Buffer.add_string b "retry: ";
      Buffer.add_string b (string_of_int r);
      Buffer.add_char b '\n'
  | None -> ());
  let len = String.length data in
  let rec add_lines i =
    let rec find_eol j =
      if j >= len then (j, j)
      else
        match String.unsafe_get data j with
        | '\n' -> (j, j + 1)
        | '\r' ->
            if j + 1 < len && String.unsafe_get data (j + 1) = '\n' then
              (j, j + 2)
            else (j, j + 1)
        | _ -> find_eol (j + 1)
    in
    let eol, next = find_eol i in
    Buffer.add_string b "data: ";
    Buffer.add_substring b data i (eol - i);
    Buffer.add_char b '\n';
    if next < len then add_lines next
    else if eol < len then
      (* Trailing newline in data -> an empty trailing data line *)
      Buffer.add_string b "data: \n"
  in
  add_lines 0;
  Buffer.add_char b '\n';
  Buffer.contents b

module Parser = struct
  type t = {
    max_event_size : int;
    line : Buffer.t;
    data : Buffer.t;
    mutable has_data : bool;
    mutable event_type : string option;
    mutable retry : int option;
    mutable last_retry : int option;
    mutable last_id : string option;
    mutable bom_state : int;
        (* 0 = start, 1 = saw EF, 2 = saw EF BB, 3 = done *)
    mutable prev_cr : bool;
    mutable failed : bool;
  }

  let create ?(max_event_size = default_max_event_size) () =
    if max_event_size < 0 then
      invalid_arg "Navette_kit.Sse.Parser.create: max_event_size < 0";
    {
      max_event_size;
      line = Buffer.create 128;
      data = Buffer.create 256;
      has_data = false;
      event_type = None;
      retry = None;
      last_retry = None;
      last_id = None;
      bom_state = 0;
      prev_cr = false;
      failed = false;
    }

  let last_event_id p = p.last_id
  let retry p = p.last_retry
  let pending p = Buffer.length p.line + Buffer.length p.data

  let parse_nonneg_int s =
    let len = String.length s in
    if len = 0 then None
    else
      let rec check i =
        if i >= len then true
        else
          match String.unsafe_get s i with
          | '0' .. '9' -> check (i + 1)
          | _ -> false
      in
      if not (check 0) then None
      else
        match int_of_string_opt s with
        | Some n when n >= 0 -> Some n
        | _ -> None

  let reset_event p =
    Buffer.clear p.data;
    p.has_data <- false;
    p.event_type <- None;
    p.retry <- None

  let dispatch p =
    if not p.has_data then (
      p.event_type <- None;
      p.retry <- None;
      None)
    else
      let ev =
        {
          event_type = p.event_type;
          data = Buffer.contents p.data;
          id = p.last_id;
          retry = p.retry;
        }
      in
      reset_event p;
      Some ev

  let process_line p line =
    if line = "" then Ok (dispatch p)
    else if String.unsafe_get line 0 = ':' then Ok None
    else
      let field, value =
        match String.index_opt line ':' with
        | None -> (line, "")
        | Some colon ->
            let f = String.sub line 0 colon in
            let v_start =
              if
                colon + 1 < String.length line
                && String.unsafe_get line (colon + 1) = ' '
              then colon + 2
              else colon + 1
            in
            (f, String.sub line v_start (String.length line - v_start))
      in
      match field with
      | "data" ->
          let extra = (if p.has_data then 1 else 0) + String.length value in
          if extra > p.max_event_size - Buffer.length p.data then (
            p.failed <- true;
            Error (`Too_large p.max_event_size))
          else (
            if p.has_data then Buffer.add_char p.data '\n';
            Buffer.add_string p.data value;
            p.has_data <- true;
            Ok None)
      | "event" ->
          p.event_type <- (if value = "" then None else Some value);
          Ok None
      | "id" ->
          if not (String.contains value '\x00') then p.last_id <- Some value;
          Ok None
      | "retry" ->
          (match parse_nonneg_int value with
          | Some r ->
              p.retry <- Some r;
              p.last_retry <- Some r
          | None -> ());
          Ok None
      | _ -> Ok None

  let add_line_char p c =
    if 1 > p.max_event_size - Buffer.length p.line - Buffer.length p.data then (
      p.failed <- true;
      Error (`Too_large p.max_event_size))
    else (
      Buffer.add_char p.line c;
      Ok ())

  let add_line_sub p s off n =
    if n > p.max_event_size - Buffer.length p.line - Buffer.length p.data then (
      p.failed <- true;
      Error (`Too_large p.max_event_size))
    else (
      Buffer.add_substring p.line s off n;
      Ok ())

  let flush_bom_prefix p =
    match p.bom_state with
    | 1 ->
        p.bom_state <- 3;
        add_line_char p '\xEF'
    | 2 -> (
        p.bom_state <- 3;
        match add_line_char p '\xEF' with
        | Error _ as e -> e
        | Ok () -> add_line_char p '\xBB')
    | _ -> Ok ()

  let feed p chunk =
    if p.failed then Error (`Too_large p.max_event_size)
    else
      let len = String.length chunk in
      let events = ref [] in
      (* The events that came whole before the one too large: [p] has failed,
         so the next call gives the error. *)
      let too_large e =
        match !events with [] -> Error e | l -> Ok (List.rev l)
      in
      let rec go i =
        if i >= len then Ok (List.rev !events)
        else
          let c = String.unsafe_get chunk i in
          (* Handle optional UTF-8 BOM (EF BB BF) at the very start of stream. *)
          if p.bom_state < 3 then
            match (p.bom_state, c) with
            | 0, '\xEF' ->
                p.bom_state <- 1;
                go (i + 1)
            | 1, '\xBB' ->
                p.bom_state <- 2;
                go (i + 1)
            | 2, '\xBF' ->
                p.bom_state <- 3;
                go (i + 1)
            | _ -> (
                match flush_bom_prefix p with
                | Error e -> too_large e
                | Ok () ->
                    p.bom_state <- 3;
                    go i)
          else if p.prev_cr then (
            p.prev_cr <- false;
            if c = '\n' then go (i + 1) else go i)
          else
            match c with
            | '\r' | '\n' -> (
                if c = '\r' then p.prev_cr <- true;
                let line = Buffer.contents p.line in
                Buffer.clear p.line;
                match process_line p line with
                | Error e -> too_large e
                | Ok None -> go (i + 1)
                | Ok (Some ev) ->
                    events := ev :: !events;
                    go (i + 1))
            | _ -> (
                (* The bytes up to the next end of line, in one piece. *)
                let rec eol j =
                  if j >= len then j
                  else
                    match String.unsafe_get chunk j with
                    | '\r' | '\n' -> j
                    | _ -> eol (j + 1)
                in
                let j = eol (i + 1) in
                match add_line_sub p chunk i (j - i) with
                | Error e -> too_large e
                | Ok () -> go j)
      in
      go 0

  let finish p =
    if p.failed then Error (`Too_large p.max_event_size)
    else
      match flush_bom_prefix p with
      | Error _ as e -> e
      | Ok () -> (
          p.bom_state <- 3;
          p.prev_cr <- false;
          let line_res =
            if Buffer.length p.line > 0 then (
              let line = Buffer.contents p.line in
              Buffer.clear p.line;
              process_line p line)
            else Ok None
          in
          match line_res with
          | Error _ as e -> e
          | Ok (Some ev) -> Ok (Some ev)
          | Ok None -> Ok (dispatch p))
end
