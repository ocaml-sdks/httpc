let idempotent = Method.is_idempotent
let retry_after = Date.retry_after
let default_jitter x = if x <= 0. then 0. else Random.float x

let backoff ?(jitter = default_jitter) ~base ~cap attempt =
  let base = Float.max 0. base in
  let cap = Float.max 0. cap in
  let attempt = max 0 (min 30 attempt) in
  let raw = Float.min cap (base *. Float.ldexp 1. attempt) in
  Float.max 0. (jitter raw)

let delay ?jitter ?retry_after ~base ~cap attempt =
  match retry_after with
  | Some d -> Float.max 0. d
  | None -> backoff ?jitter ~base ~cap attempt
