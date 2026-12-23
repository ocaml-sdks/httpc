let content_type = "application/x-www-form-urlencoded"
let encode params = Query.encode ~space_as_plus:true params

let decode s =
  if s = "" then Some []
  else
    let parts = String.split_on_char '&' s in
    let rec go acc = function
      | [] -> Some (List.rev acc)
      | "" :: rest -> go acc rest
      | pair :: rest -> (
          let raw_k, raw_v =
            match String.index_opt pair '=' with
            | Some i ->
                ( String.sub pair 0 i,
                  String.sub pair (i + 1) (String.length pair - i - 1) )
            | None -> (pair, "")
          in
          match
            ( Pct.decode ~plus_as_space:true raw_k,
              Pct.decode ~plus_as_space:true raw_v )
          with
          | Some k, Some v -> go ((k, v) :: acc) rest
          | _ -> None)
    in
    go [] parts
