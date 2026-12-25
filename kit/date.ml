(* Pure UTC calendar math (Howard Hinnant's civil/days algorithms). *)

let days_from_civil ~year ~month ~day =
  let open Int64 in
  let year = of_int year and month = of_int month and day = of_int day in
  let y = if month <= 2L then sub year 1L else year in
  let era = div (if y >= 0L then y else sub y 399L) 400L in
  let yoe = sub y (mul era 400L) in
  let m_adj = if month > 2L then sub month 3L else add month 9L in
  let doy = sub (add (div (add (mul 153L m_adj) 2L) 5L) day) 1L in
  let doe = add (sub (add (mul yoe 365L) (div yoe 4L)) (div yoe 100L)) doy in
  sub (add (mul era 146097L) doe) 719468L

let civil_from_days z =
  let open Int64 in
  let z = add z 719468L in
  let era = div (if z >= 0L then z else sub z 146096L) 146097L in
  let doe = sub z (mul era 146097L) in
  let yoe =
    div
      (sub (add (sub doe (div doe 1460L)) (div doe 36524L)) (div doe 146096L))
      365L
  in
  let y = add yoe (mul era 400L) in
  let doy = sub doe (sub (add (mul 365L yoe) (div yoe 4L)) (div yoe 100L)) in
  let mp = div (add (mul 5L doy) 2L) 153L in
  let d = add (sub doy (div (add (mul 153L mp) 2L) 5L)) 1L in
  let m = add mp (if mp < 10L then 3L else -9L) in
  let y = if m <= 2L then add y 1L else y in
  (to_int y, to_int m, to_int d)

let is_leap year = (year mod 4 = 0 && year mod 100 <> 0) || year mod 400 = 0

let days_in_month ~year ~month =
  match month with
  | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
  | 4 | 6 | 9 | 11 -> 30
  | 2 -> if is_leap year then 29 else 28
  | _ -> 0

let month_of_string = function
  | "Jan" -> Some 1
  | "Feb" -> Some 2
  | "Mar" -> Some 3
  | "Apr" -> Some 4
  | "May" -> Some 5
  | "Jun" -> Some 6
  | "Jul" -> Some 7
  | "Aug" -> Some 8
  | "Sep" -> Some 9
  | "Oct" -> Some 10
  | "Nov" -> Some 11
  | "Dec" -> Some 12
  | _ -> None

let month_names =
  [|
    "";
    "Jan";
    "Feb";
    "Mar";
    "Apr";
    "May";
    "Jun";
    "Jul";
    "Aug";
    "Sep";
    "Oct";
    "Nov";
    "Dec";
  |]

let dow_names = [| "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" |]

let valid_dow_short = function
  | "Sun" | "Mon" | "Tue" | "Wed" | "Thu" | "Fri" | "Sat" -> true
  | _ -> false

let valid_dow_long = function
  | "Sunday" | "Monday" | "Tuesday" | "Wednesday" | "Thursday" | "Friday"
  | "Saturday" ->
      true
  | _ -> false

let trim_ows s =
  let len = String.length s in
  let rec left i =
    if i < len && (s.[i] = ' ' || s.[i] = '\t') then left (i + 1) else i
  in
  let rec right j =
    if j > 0 && (s.[j - 1] = ' ' || s.[j - 1] = '\t') then right (j - 1) else j
  in
  let l = left 0 in
  let r = right len in
  if l >= r then "" else String.sub s l (r - l)

let parse_uint64 s =
  let n = String.length s in
  if n = 0 then None
  else
    let rec go acc i =
      if i >= n then Some acc
      else
        let c = s.[i] in
        if c >= '0' && c <= '9' then
          let d = Int64.of_int (Char.code c - Char.code '0') in
          if acc > Int64.div (Int64.sub Int64.max_int d) 10L then None
          else go (Int64.add (Int64.mul acc 10L) d) (i + 1)
        else None
    in
    go 0L 0

let parse_uint s =
  let n = String.length s in
  if n = 0 then None
  else
    let rec go acc i =
      if i >= n then Some acc
      else
        let c = s.[i] in
        if c >= '0' && c <= '9' then
          let d = Char.code c - Char.code '0' in
          if acc > (max_int - d) / 10 then None else go ((acc * 10) + d) (i + 1)
        else None
    in
    go 0 0

let parse_hms s =
  if String.length s <> 8 || s.[2] <> ':' || s.[5] <> ':' then None
  else
    match
      ( parse_uint (String.sub s 0 2),
        parse_uint (String.sub s 3 2),
        parse_uint (String.sub s 6 2) )
    with
    | Some h, Some m, Some sec when h <= 23 && m <= 59 && sec <= 60 ->
        Some (h, m, min sec 59)
    | _ -> None

let make_epoch ~year ~month ~day ~hour ~min ~sec =
  if year < 0 || year > 9999 then None
  else if day < 1 || day > days_in_month ~year ~month then None
  else
    let days = days_from_civil ~year ~month ~day in
    let secs =
      (Int64.to_float days *. 86400.)
      +. float_of_int ((hour * 3600) + (min * 60) + sec)
    in
    Some secs

(* Format 1: IMF-fixdate: Sun, 06 Nov 1994 08:49:37 GMT *)
let parse_imf s =
  if String.length s <> 29 then None
  else if
    s.[3] <> ','
    || s.[4] <> ' '
    || s.[7] <> ' '
    || s.[11] <> ' '
    || s.[16] <> ' '
    || s.[25] <> ' '
    || String.sub s 26 3 <> "GMT"
  then None
  else if not (valid_dow_short (String.sub s 0 3)) then None
  else
    match
      ( parse_uint (String.sub s 5 2),
        month_of_string (String.sub s 8 3),
        parse_uint (String.sub s 12 4),
        parse_hms (String.sub s 17 8) )
    with
    | Some day, Some month, Some year, Some (hour, min, sec) ->
        make_epoch ~year ~month ~day ~hour ~min ~sec
    | _ -> None

(* Format 2: RFC 850: Sunday, 06-Nov-94 08:49:37 GMT *)
let parse_rfc850 s =
  match String.index_opt s ',' with
  | None -> None
  | Some comma -> (
      let dow = String.sub s 0 comma in
      if not (valid_dow_long dow) then None
      else
        let rest = String.sub s (comma + 1) (String.length s - comma - 1) in
        if String.length rest <> 23 then None
        else if
          rest.[0] <> ' '
          || rest.[3] <> '-'
          || rest.[7] <> '-'
          || rest.[10] <> ' '
          || rest.[19] <> ' '
          || String.sub rest 20 3 <> "GMT"
        then None
        else
          match
            ( parse_uint (String.sub rest 1 2),
              month_of_string (String.sub rest 4 3),
              parse_uint (String.sub rest 8 2),
              parse_hms (String.sub rest 11 8) )
          with
          | Some day, Some month, Some yy, Some (hour, min, sec) ->
              (* Fixed 70/69 pivot (POSIX / RFC 6265 §5.1.1) so parsing is pure
                 and independent of wall-clock time. *)
              let year = if yy >= 70 then 1900 + yy else 2000 + yy in
              make_epoch ~year ~month ~day ~hour ~min ~sec
          | _ -> None)

(* Format 3: ANSI C asctime(): Sun Nov  6 08:49:37 1994 *)
let parse_asctime s =
  if String.length s <> 24 then None
  else if s.[3] <> ' ' || s.[7] <> ' ' || s.[10] <> ' ' || s.[19] <> ' ' then
    None
  else if not (valid_dow_short (String.sub s 0 3)) then None
  else
    let day_str = if s.[8] = ' ' then String.sub s 9 1 else String.sub s 8 2 in
    match
      ( month_of_string (String.sub s 4 3),
        parse_uint day_str,
        parse_hms (String.sub s 11 8),
        parse_uint (String.sub s 20 4) )
    with
    | Some month, Some day, Some (hour, min, sec), Some year ->
        make_epoch ~year ~month ~day ~hour ~min ~sec
    | _ -> None

let parse s =
  let s = trim_ows s in
  match parse_imf s with
  | Some _ as r -> r
  | None -> (
      match parse_rfc850 s with Some _ as r -> r | None -> parse_asctime s)

(* Year 0000-01-01T00:00:00Z .. 9999-12-31T23:59:59Z *)
let min_ts = -62167219200.
let max_ts = 253402300799.

let to_string ts =
  if (not (Float.is_finite ts)) || ts < min_ts || ts > max_ts then
    invalid_arg
      "Navette_kit.Date.to_string: timestamp out of IMF-fixdate range \
       (0000..9999)";
  let total_sec = Int64.of_float (Float.floor ts) in
  let rem = Int64.rem total_sec 86400L in
  let days, sod =
    if rem < 0L then
      (Int64.sub (Int64.div total_sec 86400L) 1L, Int64.add rem 86400L)
    else (Int64.div total_sec 86400L, rem)
  in
  let year, month, day = civil_from_days days in
  (* 1970-01-01 was Thursday (dow = 4). *)
  let dow =
    let r = Int64.to_int (Int64.rem (Int64.add days 4L) 7L) in
    if r < 0 then r + 7 else r
  in
  let sod_i = Int64.to_int sod in
  let hour = sod_i / 3600 in
  let min = sod_i mod 3600 / 60 in
  let sec = sod_i mod 60 in
  Printf.sprintf "%s, %02d %s %04d %02d:%02d:%02d GMT" dow_names.(dow) day
    month_names.(month) year hour min sec

(* Digits, then maybe a dot and more digits: "1.5" is not RFC 9110's
   delta-seconds, but some servers send it. *)
let decimal_seconds s =
  match String.index_opt s '.' with
  | None -> None
  | Some i ->
      let digits a b =
        let rec go k = k >= b || (s.[k] >= '0' && s.[k] <= '9' && go (k + 1)) in
        go a
      in
      if i > 0 && digits 0 i && digits (i + 1) (String.length s) then
        match float_of_string_opt s with
        | Some f when Float.is_finite f -> Some f
        | _ -> None
      else None

let retry_after ~now s =
  let s = trim_ows s in
  match parse_uint64 s with
  | Some secs -> Some (Int64.to_float secs)
  | None -> (
      match decimal_seconds s with
      | Some _ as d -> d
      | None -> (
          if not (Float.is_finite now) then None
          else
            match parse s with
            | Some target -> Some (Float.max 0. (target -. now))
            | None -> None))
