let idempotent = Method.is_idempotent
let retry_after = Date.retry_after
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
