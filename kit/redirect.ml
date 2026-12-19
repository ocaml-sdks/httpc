type 'body request = {
  meth : Method.t;
  url : string;
  headers : Headers.t;
  body : 'body option;
}

type policy = { max : int; downgrade : bool; credentials : string list }

let default_credentials =
  [ "authorization"; "cookie"; "key"; "token"; "secret"; "password"; "session" ]

let default = { max = 5; downgrade = false; credentials = default_credentials }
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

let is_credential creds name =
  let lc = String.lowercase_ascii name in
  List.exists
    (fun pat -> contains_sub ~sub:(String.lowercase_ascii pat) lc)
    creds

let is_body_header name =
  match String.lowercase_ascii name with
  | "content-length" | "content-type" | "content-encoding" | "content-language"
  | "content-location" | "transfer-encoding" ->
      true
  | _ -> false

let next policy req ~status ~headers =
  if not (is_redirect status) then Ok None
  else
    match Headers.get headers "location" with
    | None -> Ok None
    | Some raw_loc -> (
        let loc = String.trim raw_loc in
        match Url.resolve ~base:req.url loc with
        | None -> Error (`Bad_location loc)
        | Some target_url -> (
            let src_origin = Url.origin req.url
            and dst_origin = Url.origin target_url in
            match (src_origin, dst_origin) with
            | Some ("https", _, _), Some ("http", _, _)
              when not policy.downgrade ->
                Error `Downgrade
            | _ ->
                let same_origin = Url.same_origin req.url target_url in
                let drop_body =
                  match (status, req.meth) with
                  | 303, (`GET | `HEAD) -> false
                  | 303, _ -> true
                  | (301 | 302), `POST -> true
                  | _ -> false
                in
                let meth = if drop_body then `GET else req.meth in
                let body = if drop_body then None else req.body in
                let headers =
                  List.filter
                    (fun (name, _) ->
                      let lc = String.lowercase_ascii name in
                      if lc = "host" then same_origin
                      else if drop_body && is_body_header name then false
                      else if
                        (not same_origin)
                        && is_credential policy.credentials name
                      then false
                      else true)
                    req.headers
                in
                Ok (Some { meth; url = target_url; headers; body })))
