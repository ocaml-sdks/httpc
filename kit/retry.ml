let idempotent = Method.is_idempotent
let retry_after = Date.retry_after

let retry_after_ms s =
  let s = String.trim s in
  let len = String.length s in
  if len = 0 then None
  else
    let rec check i seen_digit seen_dot =
      if i >= len then seen_digit
      else
        match String.unsafe_get s i with
        | '0' .. '9' -> check (i + 1) true seen_dot
        | '.' when not seen_dot -> check (i + 1) seen_digit true
        | _ -> false
    in
    if not (check 0 false false) then None
    else
      match float_of_string_opt s with
      | Some ms when Float.is_finite ms && ms >= 0. -> Some (ms /. 1000.)
      | _ -> None

let retry_after_headers ~now headers =
  match Headers.get headers "retry-after-ms" with
  | Some v -> (
      match retry_after_ms v with
      | Some _ as r -> r
      | None -> (
          match Headers.get headers "retry-after" with
          | Some v -> Date.retry_after ~now v
          | None -> None))
  | None -> (
      match Headers.get headers "retry-after" with
      | Some v -> Date.retry_after ~now v
      | None -> None)

let finite_nonneg x = if (not (Float.is_finite x)) || x <= 0. then 0. else x

let default_jitter x =
  let x = finite_nonneg x in
  if x = 0. then 0. else Random.float x

let backoff ?(jitter = default_jitter) ~base ~cap attempt =
  let base = finite_nonneg base in
  let cap = if Float.is_nan cap || cap <= 0. then 0. else cap in
  let attempt = max 0 (min 30 attempt) in
  let raw = Float.min cap (base *. Float.ldexp 1. attempt) in
  finite_nonneg (jitter (finite_nonneg raw))

let delay ?jitter ?retry_after ~base ~cap attempt =
  match retry_after with
  | Some d when Float.is_finite d -> Float.max 0. d
  | Some _ | None -> backoff ?jitter ~base ~cap attempt
