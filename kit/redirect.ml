type 'body request = {
  meth : Method.t;
  url : string;
  headers : Headers.t;
  body : 'body option;
}

type policy = { max : int; credentials : string list; cross_origin_body : bool }

let default_credentials =
  [
    "auth";
    "cookie";
    "key";
    "token";
    "secret";
    "password";
    "session";
    "signature";
  ]

let default =
  { max = 5; credentials = default_credentials; cross_origin_body = false }

let is_redirect = function 301 | 302 | 303 | 307 | 308 -> true | _ -> false

let contains_sub ~sub s =
  let n = String.length s and m = String.length sub in
  if m = 0 then false
  else
    let rec go i =
      if i + m > n then false
      else if String.sub s i m = sub then true
      else go (i + 1)
    in
    go 0

let is_credential policy name =
  let lc = String.lowercase_ascii name in
  List.exists
    (fun pat -> contains_sub ~sub:(String.lowercase_ascii pat) lc)
    policy.credentials

let is_body_header name =
  match String.lowercase_ascii name with
  | "content-length" | "content-type" | "content-encoding" | "content-language"
  | "content-location" | "content-range" | "transfer-encoding" ->
      true
  | _ -> false

let next policy req ~status ~headers =
  if not (is_redirect status) then Ok None
  else
    match Headers.get headers "location" with
    | None -> Ok None
    | Some raw_loc -> (
        let loc = String.trim raw_loc in
        if loc = "" then Error (`Bad_location "")
        else
          match Url.resolve ~base:req.url loc with
          | None -> Error (`Bad_location loc)
          | Some target_url ->
              let src_parsed = Url.parse req.url
              and dst_parsed = Url.parse target_url in
              let is_downgrade =
                match (src_parsed, dst_parsed) with
                | Ok s, Ok d -> s.https && not d.https
                | _ -> false
              in
              if is_downgrade then Error `Downgrade
              else
                let same_origin = Url.same_origin req.url target_url in
                let same_authority =
                  match (src_parsed, dst_parsed) with
                  | Ok s, Ok d ->
                      s.authority = d.authority && s.port = d.port
                  | _ -> false
                in
                let drop_body =
                  match (status, Method.to_string req.meth) with
                  | 303, ("GET" | "HEAD") -> false
                  | 303, _ -> true
                  | _ -> false
                in
                let meth = if drop_body then `GET else req.meth in
                let body = if drop_body then None else req.body in
                if
                  Option.is_some body && (not same_origin)
                  && not policy.cross_origin_body
                then Error `Cross_origin_body
                else
                  let headers =
                    List.filter
                      (fun (name, _) ->
                        let lc = String.lowercase_ascii name in
                        if lc = "host" then same_authority
                        else if drop_body && is_body_header name then false
                        else if (not same_origin) && is_credential policy name
                        then false
                        else true)
                      req.headers
                  in
                  Ok (Some { meth; url = target_url; headers; body }))
