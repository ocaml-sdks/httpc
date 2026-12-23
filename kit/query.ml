let encode ?(space_as_plus = false) params =
  let set = if space_as_plus then Pct.form else Pct.unreserved in
  String.concat "&"
    (List.rev
       (List.rev_map
          (fun (k, v) ->
            Pct.encode ~space_as_plus set k
            ^ "="
            ^ Pct.encode ~space_as_plus set v)
          params))

(* Each pair of a query, in order, or [None] for one that is not valid. *)
let pairs ~plus_as_space q =
  List.filter_map
    (fun pair ->
      if pair = "" then None
      else
        let raw_k, raw_v =
          match String.index_opt pair '=' with
          | Some i ->
              ( String.sub pair 0 i,
                String.sub pair (i + 1) (String.length pair - i - 1) )
          | None -> (pair, "")
        in
        match
          (Pct.decode ~plus_as_space raw_k, Pct.decode ~plus_as_space raw_v)
        with
        | Some k, Some v -> Some (Some (k, v))
        | _ -> Some None)
    (String.split_on_char '&' q)

let decode ?(plus_as_space = true) q =
  let q =
    if String.length q > 0 && q.[0] = '?' then
      String.sub q 1 (String.length q - 1)
    else q
  in
  let pairs = pairs ~plus_as_space q in
  if List.mem None pairs then None else Some (List.filter_map Fun.id pairs)

let append ?space_as_plus url params =
  match params with
  | [] -> url
  | _ ->
      let encoded = encode ?space_as_plus params in
      let before_frag, frag =
        match String.index_opt url '#' with
        | Some i ->
            (String.sub url 0 i, String.sub url i (String.length url - i))
        | None -> (url, "")
      in
      let sep =
        match String.index_opt before_frag '?' with
        | None -> "?"
        | Some i ->
            if
              i = String.length before_frag - 1
              || before_frag.[String.length before_frag - 1] = '&'
            then ""
            else "&"
      in
      before_frag ^ sep ^ encoded ^ frag

let split_target target =
  match String.index_opt target '?' with
  | Some i ->
      ( String.sub target 0 i,
        Some (String.sub target (i + 1) (String.length target - i - 1)) )
  | None -> (target, None)

let of_target target =
  match split_target target with
  | _, None -> []
  | _, Some q -> List.filter_map Fun.id (pairs ~plus_as_space:true q)
