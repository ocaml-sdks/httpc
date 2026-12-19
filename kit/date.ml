(* Pure UTC calendar math (Howard Hinnant's civil/days algorithms). *)

let days_from_civil ~year ~month ~day =
  let y = if month <= 2 then year - 1 else year in
  let era = (if y >= 0 then y else y - 399) / 400 in
  let yoe = y - (era * 400) in
  let doy =
    (((153 * (month + if month > 2 then -3 else 9)) + 2) / 5) + day - 1
  in
  let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
  (era * 146097) + doe - 719468

let civil_from_days z =
  let z = z + 719468 in
  let era = (if z >= 0 then z else z - 146096) / 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let y = yoe + (era * 400) in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = mp + if mp < 10 then 3 else -9 in
  let y = if m <= 2 then y + 1 else y in
  (y, m, d)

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
    | Some h, Some m, Some sec when h <= 23 && m <= 59 && sec <= 59 ->
        Some (h, m, sec)
    | _ -> None

let make_epoch ~year ~month ~day ~hour ~min ~sec =
  if year < 1900 || year > 9999 then None
  else if day < 1 || day > days_in_month ~year ~month then None
  else
    let days = days_from_civil ~year ~month ~day in
    let secs =
      (float_of_int days *. 86400.)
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
              (* RFC 9110 §5.6.7: 2-digit year; 00-69 -> 2000-2069, 70-99 -> 1970-1999 *)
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
  let s = String.trim s in
  match parse_imf s with
  | Some _ as r -> r
  | None -> (
      match parse_rfc850 s with Some _ as r -> r | None -> parse_asctime s)

let to_string ts =
  let total_sec = Int64.of_float (Float.floor ts) in
  let rem = Int64.rem total_sec 86400L in
  let days, sod =
    if rem < 0L then
      (Int64.sub (Int64.div total_sec 86400L) 1L, Int64.add rem 86400L)
    else (Int64.div total_sec 86400L, rem)
  in
  let days_i = Int64.to_int days in
  let year, month, day = civil_from_days days_i in
  (* 1970-01-01 was Thursday (dow = 4). *)
  let dow = (((days_i + 4) mod 7) + 7) mod 7 in
  let sod_i = Int64.to_int sod in
  let hour = sod_i / 3600 in
  let min = sod_i mod 3600 / 60 in
  let sec = sod_i mod 60 in
  Printf.sprintf "%s, %02d %s %04d %02d:%02d:%02d GMT" dow_names.(dow) day
    month_names.(month) year hour min sec

let retry_after ~now s =
  let s = String.trim s in
  match parse_uint s with
  | Some secs -> Some (float_of_int secs)
  | None -> (
      match parse s with
      | Some target -> Some (Float.max 0. (target -. now))
      | None -> None)
