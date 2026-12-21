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

(* A generator seeded from the system for each draw: retries are rare, and
   the global one is seeded alike in every process, whose clients, failing
   together, would then retry together. *)
let default_jitter x =
  let x = finite_nonneg x in
  if x = 0. then 0.
  else x *. (1. -. Random.State.float (Random.State.make_self_init ()) 0.25)

let backoff ?(jitter = default_jitter) ?(multiplier = 2.) ~initial ~max_delay
    attempt =
  let initial = finite_nonneg initial and max_delay = finite_nonneg max_delay in
  if initial = 0. || max_delay = 0. then 0.
  else
    let raw =
      Float.min max_delay
        (initial
        *. (finite_nonneg multiplier ** float_of_int (max 0 (attempt - 1))))
    in
    finite_nonneg (jitter (finite_nonneg raw))

let delay ?jitter ?multiplier ?retry_after ~initial ~max_delay attempt =
  match retry_after with
  | Some d when Float.is_finite d -> Float.max 0. d
  | Some _ | None -> backoff ?jitter ?multiplier ~initial ~max_delay attempt
