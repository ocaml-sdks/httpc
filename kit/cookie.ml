type same_site = [ `Strict | `Lax | `None ]

type t = {
  name : string;
  value : string;
  domain : string;
  host_only : bool;
  path : string;
  expires : float option;
  secure : bool;
  http_only : bool;
  same_site : same_site option;
  has_domain_attr : bool;
}

let name t = t.name
let value t = t.value
let domain t = t.domain
let host_only t = t.host_only
let path t = t.path
let expires t = t.expires
let secure t = t.secure
let http_only t = t.http_only
let same_site t = t.same_site

(* RFC 6265 §5.1.4 default-path. *)
let default_path target =
  let p =
    match String.index_opt target '?' with
    | Some i -> String.sub target 0 i
    | None -> target
  in
  if String.length p = 0 || p.[0] <> '/' then "/"
  else
    match String.rindex_opt p '/' with
    | None | Some 0 -> "/"
    | Some i -> String.sub p 0 i

let is_ip_host host =
  String.contains host ':'
  || String.for_all (function '0' .. '9' | '.' -> true | _ -> false) host

(* RFC 6265 §5.1.3 domain-match. *)
let domain_matches ~host ~domain =
  host = domain
  || (not (is_ip_host host))
     &&
     let hlen = String.length host and dlen = String.length domain in
     hlen > dlen
     && host.[hlen - dlen - 1] = '.'
     && String.sub host (hlen - dlen) dlen = domain

(* RFC 6265 §5.1.4 path-match. *)
let path_matches ~req_path ~cookie_path =
  let rlen = String.length req_path and clen = String.length cookie_path in
  req_path = cookie_path
  || rlen > clen
     && String.sub req_path 0 clen = cookie_path
     && (cookie_path.[clen - 1] = '/' || req_path.[clen] = '/')

let parse_int_strict s =
  let n = String.length s in
  if n = 0 then None
  else
    let start = if s.[0] = '-' then 1 else 0 in
    if start >= n then None
    else
      let ok =
        let rec go i = i >= n || (s.[i] >= '0' && s.[i] <= '9' && go (i + 1)) in
        go start
      in
      if not ok then None else int_of_string_opt s

let parse ~now ~url header =
  match Url.parse url with
  | Error _ -> None
  | Ok u -> (
      let parts = String.split_on_char ';' header in
      match parts with
      | [] -> None
      | nv :: attrs -> (
          match String.index_opt nv '=' with
          | None -> None
          | Some eq ->
              let name = String.trim (String.sub nv 0 eq) in
              let value =
                String.trim (String.sub nv (eq + 1) (String.length nv - eq - 1))
              in
              if name = "" || not (Headers.is_name name) then None
              else
                let max_age = ref None in
                let expires_attr = ref None in
                let domain_attr = ref None in
                let path_attr = ref None in
                let secure = ref false in
                let http_only = ref false in
                let same_site = ref None in
                List.iter
                  (fun attr ->
                    let attr = String.trim attr in
                    if attr <> "" then
                      let k, v =
                        match String.index_opt attr '=' with
                        | Some i ->
                            ( String.lowercase_ascii
                                (String.trim (String.sub attr 0 i)),
                              Some
                                (String.trim
                                   (String.sub attr (i + 1)
                                      (String.length attr - i - 1))) )
                        | None -> (String.lowercase_ascii attr, None)
                      in
                      match (k, v) with
                      | "max-age", Some v -> (
                          match parse_int_strict v with
                          | Some secs ->
                              max_age :=
                                Some
                                  (if secs <= 0 then Float.neg_infinity
                                   else now +. float_of_int secs)
                          | None -> ())
                      | "expires", Some v -> (
                          match Date.parse v with
                          | Some ts -> expires_attr := Some ts
                          | None -> ())
                      | "domain", Some v ->
                          let d = String.lowercase_ascii v in
                          let d =
                            if String.length d > 0 && d.[0] = '.' then
                              String.sub d 1 (String.length d - 1)
                            else d
                          in
                          if d <> "" then domain_attr := Some d
                      | "path", Some v ->
                          if String.length v > 0 && v.[0] = '/' then
                            path_attr := Some v
                      | "secure", _ -> secure := true
                      | "httponly", _ -> http_only := true
                      | "samesite", Some v -> (
                          match String.lowercase_ascii v with
                          | "strict" -> same_site := Some `Strict
                          | "lax" -> same_site := Some `Lax
                          | "none" -> same_site := Some `None
                          | _ -> ())
                      | _ -> ())
                  attrs;
                let expires =
                  match !max_age with Some _ as m -> m | None -> !expires_attr
                in
                let domain, host_only, has_domain_attr =
                  match !domain_attr with
                  | Some d -> (d, false, true)
                  | None -> (u.host, true, false)
                in
                let path =
                  match !path_attr with
                  | Some p -> p
                  | None -> default_path u.target
                in
                Some
                  {
                    name;
                    value;
                    domain;
                    host_only;
                    path;
                    expires;
                    secure = !secure;
                    http_only = !http_only;
                    same_site = !same_site;
                    has_domain_attr;
                  }))

module Jar = struct
  type entry = { cookie : t; created : int }

  type jar = {
    public_suffix : (string -> bool) option;
    entries : entry list Atomic.t;
    seq : int Atomic.t;
  }

  let create ?public_suffix () =
    { public_suffix; entries = Atomic.make []; seq = Atomic.make 0 }

  let rec atomic_update a f =
    let old = Atomic.get a in
    let next = f old in
    if not (Atomic.compare_and_set a old next) then atomic_update a f

  let is_expired ~now c =
    match c.expires with Some exp -> exp <= now | None -> false

  let store_one jar ~now ~url (u : Url.t) raw =
    match parse ~now ~url raw with
    | None -> ()
    | Some c -> (
        (* Enforce public suffix / host-only policy. *)
        let accepted =
          match jar.public_suffix with
          | None ->
              (* Without a public suffix list, ignore Domain attribute -> host-only. *)
              Some { c with domain = u.host; host_only = true }
          | Some is_psl ->
              if not c.has_domain_attr then Some c
              else if is_psl c.domain then
                if c.domain = u.host then
                  Some { c with domain = u.host; host_only = true }
                else None
              else if domain_matches ~host:u.host ~domain:c.domain then Some c
              else None
        in
        match accepted with
        | None -> ()
        | Some c ->
            let seq = Atomic.fetch_and_add jar.seq 1 in
            let expired = is_expired ~now c in
            atomic_update jar.entries (fun entries ->
                let filtered =
                  List.filter
                    (fun e ->
                      not
                        (is_expired ~now e.cookie
                        || e.cookie.name = c.name && e.cookie.domain = c.domain
                           && e.cookie.path = c.path))
                    entries
                in
                if expired then filtered
                else { cookie = c; created = seq } :: filtered))

  let store jar ~now ~url headers =
    match Url.parse url with
    | Error _ -> ()
    | Ok u ->
        List.iter
          (fun raw -> store_one jar ~now ~url u raw)
          (Headers.get_all headers "set-cookie")

  let header jar ~now ~url =
    match Url.parse url with
    | Error _ -> None
    | Ok u -> (
        let req_path =
          match String.index_opt u.target '?' with
          | Some i -> String.sub u.target 0 i
          | None -> u.target
        in
        let entries = Atomic.get jar.entries in
        let matching =
          List.filter
            (fun e ->
              let c = e.cookie in
              (not (is_expired ~now c))
              && ((not c.secure) || u.https)
              && (if c.host_only then u.host = c.domain
                  else domain_matches ~host:u.host ~domain:c.domain)
              && path_matches ~req_path ~cookie_path:c.path)
            entries
        in
        match matching with
        | [] -> None
        | _ ->
            (* RFC 6265 §5.4: longer paths first, then earlier creation time. *)
            let sorted =
              List.sort
                (fun a b ->
                  let p =
                    Int.compare
                      (String.length b.cookie.path)
                      (String.length a.cookie.path)
                  in
                  if p <> 0 then p else Int.compare a.created b.created)
                matching
            in
            Some
              (String.concat "; "
                 (List.map
                    (fun e -> e.cookie.name ^ "=" ^ e.cookie.value)
                    sorted)))

  let clear jar = Atomic.set jar.entries []
end

let parse_header s =
  let parts = String.split_on_char ';' s in
  List.filter_map
    (fun item ->
      let item = String.trim item in
      match String.index_opt item '=' with
      | None -> None
      | Some eq ->
          let k = String.trim (String.sub item 0 eq) in
          let v =
            String.trim (String.sub item (eq + 1) (String.length item - eq - 1))
          in
          if k = "" then None else Some (k, v))
    parts

let set_cookie ?max_age ?expires ?domain ?path ?(secure = false)
    ?(http_only = false) ?same_site name value =
  if not (Headers.is_name name) then
    invalid_arg "Navette_kit.Cookie.set_cookie: invalid cookie name";
  if not (Headers.is_value value) then
    invalid_arg "Navette_kit.Cookie.set_cookie: invalid cookie value";
  let buf = Buffer.create 64 in
  Buffer.add_string buf name;
  Buffer.add_char buf '=';
  Buffer.add_string buf value;
  (match max_age with
  | Some n ->
      Buffer.add_string buf "; Max-Age=";
      Buffer.add_string buf (string_of_int n)
  | None -> ());
  (match expires with
  | Some ts ->
      Buffer.add_string buf "; Expires=";
      Buffer.add_string buf (Date.to_string ts)
  | None -> ());
  (match domain with
  | Some d ->
      if not (Headers.is_value d) then
        invalid_arg "Navette_kit.Cookie.set_cookie: invalid domain";
      Buffer.add_string buf "; Domain=";
      Buffer.add_string buf d
  | None -> ());
  (match path with
  | Some p ->
      if not (Headers.is_value p) then
        invalid_arg "Navette_kit.Cookie.set_cookie: invalid path";
      Buffer.add_string buf "; Path=";
      Buffer.add_string buf p
  | None -> ());
  if secure then Buffer.add_string buf "; Secure";
  if http_only then Buffer.add_string buf "; HttpOnly";
  (match same_site with
  | Some `Strict -> Buffer.add_string buf "; SameSite=Strict"
  | Some `Lax -> Buffer.add_string buf "; SameSite=Lax"
  | Some `None -> Buffer.add_string buf "; SameSite=None"
  | None -> ());
  Buffer.contents buf
