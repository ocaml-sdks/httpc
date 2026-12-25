type t = { remaining : float option; reset : float option }

(* Decimal numbers only, not "0x10" or "1e3", which float_of_string takes. *)
let number ?(allow_negative = false) v =
  let v = String.trim v in
  let len = String.length v in
  let start = if allow_negative && len > 0 && v.[0] = '-' then 1 else 0 in
  if
    start < len
    && v.[start] <> '.'
    &&
    let rec ok i =
      i >= len
      ||
      let c = v.[i] in
      ((c >= '0' && c <= '9') || c = '.') && ok (i + 1)
    in
    ok start
  then
    match float_of_string_opt v with
    | Some f when Float.is_finite f -> Some f
    | _ -> None
  else None

let split_unquoted sep s =
  let parts = ref [] and start = ref 0 and quoted = ref false in
  let i = ref 0 and n = String.length s in
  while !i < n do
    (match s.[!i] with
    | '"' -> quoted := not !quoted
    | '\\' when !quoted -> incr i
    | c when c = sep && not !quoted ->
        parts := String.sub s !start (!i - !start) :: !parts;
        start := !i + 1
    | _ -> ());
    incr i
  done;
  List.rev (String.sub s !start (max 0 (n - !start)) :: !parts)

(* The middle drafts' RateLimit field, a dictionary: [limit=100,
   remaining=50, reset=30]. *)
let dictionary headers =
  let items =
    List.concat_map (split_unquoted ',') (Headers.get_all headers "ratelimit")
  in
  let get ?allow_negative k =
    List.find_map
      (fun item ->
        match String.index_opt item '=' with
        | Some e when String.trim (String.sub item 0 e) = k ->
            number ?allow_negative
              (String.sub item (e + 1) (String.length item - e - 1))
        | _ -> None)
      items
  in
  match get ~allow_negative:true "remaining" with
  | Some r -> Some (Some r, get "reset")
  | None -> None

(* The RateLimit field's items: (r, t) of each, when given. *)
let field headers =
  List.concat_map
    (fun v ->
      List.map
        (fun item ->
          let params = List.tl (split_unquoted ';' item) in
          let param ?allow_negative k =
            List.find_map
              (fun p ->
                match String.index_opt p '=' with
                | Some e when String.trim (String.sub p 0 e) = k ->
                    number ?allow_negative
                      (String.sub p (e + 1) (String.length p - e - 1))
                | _ -> None)
              params
          in
          (param ~allow_negative:true "r", param "t"))
        (split_unquoted ',' v))
    (Headers.get_all headers "ratelimit")

let of_headers ~now headers =
  let named name =
    match Headers.get headers ("x-ratelimit-" ^ name) with
    | Some v -> Some v
    | None -> Headers.get headers ("ratelimit-" ^ name)
  in
  (* The most constrained policy of the RateLimit field, or its
     dictionary. *)
  let policy =
    match
      List.fold_left
        (fun acc (r, t) ->
          match (acc, r) with
          | None, Some _ -> Some (r, t)
          | Some (Some r', _), Some r when r < r' -> Some (Some r, t)
          | _ -> acc)
        None (field headers)
    with
    | Some _ as p -> p
    | None -> dictionary headers
  in
  let remaining =
    match named "remaining" with
    | Some v -> number ~allow_negative:true v
    | None -> Option.bind policy fst
  in
  let reset =
    match named "reset" with
    | Some v ->
        Option.map
          (fun r ->
            if r < 1e9 then now +. r
            else if r >= 1e12 then (* milliseconds *) r /. 1000.
            else r)
          (number v)
    | None ->
        Option.map (fun t -> now +. t) (Option.bind policy (fun (_, t) -> t))
  in
  { remaining; reset }

let exhausted t = match t.remaining with Some r -> r <= 0. | None -> false

let contains ~sub s =
  let n = String.length sub and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  go 0

let is_reported name =
  let k = String.lowercase_ascii name in
  contains ~sub:"ratelimit" k
  || contains ~sub:"rate-limit" k
  || String.starts_with ~prefix:"retry-after" k
  || contains ~sub:"request-id" k
  || contains ~sub:"requestid" k
  || k = "cf-ray"

let reported headers =
  List.filter_map
    (fun (k, v) ->
      if is_reported k then Some (String.lowercase_ascii k, v) else None)
    headers
