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
  has_path_attr : bool;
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
     && (not (is_ip_host domain))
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

let parse_max_age ~now s =
  let n = String.length s in
  if n = 0 then None
  else
    let neg = s.[0] = '-' in
    let start = if neg then 1 else 0 in
    if start >= n then None
    else
      let all_digits =
        let rec go i = i >= n || (s.[i] >= '0' && s.[i] <= '9' && go (i + 1)) in
        go start
      in
      if not all_digits then None
      else if neg then Some Float.neg_infinity
      else
        let rec parse64 acc i =
          if i >= n then acc
          else
            let d = Int64.of_int (Char.code s.[i] - Char.code '0') in
            if acc > Int64.div (Int64.sub Int64.max_int d) 10L then
              Int64.max_int
            else parse64 (Int64.add (Int64.mul acc 10L) d) (i + 1)
        in
        let secs = parse64 0L start in
        if secs = 0L then Some Float.neg_infinity
        else Some (now +. Int64.to_float secs)

(* RFC 6265 §5.1.1 flexible cookie-date parser. *)
let is_cookie_date_delim c =
  let code = Char.code c in
  code = 0x09
  || (code >= 0x20 && code <= 0x2f)
  || (code >= 0x3b && code <= 0x40)
  || (code >= 0x5b && code <= 0x60)
  || (code >= 0x7b && code <= 0x7e)

let cookie_date_tokens s =
  let len = String.length s in
  let rec go acc i =
    if i >= len then List.rev acc
    else if is_cookie_date_delim s.[i] then go acc (i + 1)
    else
      let rec stop j =
        if j < len && not (is_cookie_date_delim s.[j]) then stop (j + 1) else j
      in
      let j = stop i in
      go (String.sub s i (j - i) :: acc) j
  in
  go [] 0

let parse_small_digits s i max_len =
  let len = String.length s in
  let rec go acc cnt j =
    if j < len && cnt < max_len && s.[j] >= '0' && s.[j] <= '9' then
      go ((acc * 10) + (Char.code s.[j] - Char.code '0')) (cnt + 1) (j + 1)
    else (acc, cnt, j)
  in
  go 0 0 i

let parse_cookie_time tok =
  let len = String.length tok in
  let h, hc, i = parse_small_digits tok 0 2 in
  if hc = 0 || i >= len || tok.[i] <> ':' then None
  else
    let m, mc, i = parse_small_digits tok (i + 1) 2 in
    if mc = 0 || i >= len || tok.[i] <> ':' then None
    else
      let sec, sc, i = parse_small_digits tok (i + 1) 2 in
      if sc = 0 then None
      else if i < len && tok.[i] >= '0' && tok.[i] <= '9' then None
      else if h <= 23 && m <= 59 && sec <= 59 then Some (h, m, sec)
      else None

let parse_cookie_month tok =
  if String.length tok < 3 then None
  else
    match String.lowercase_ascii (String.sub tok 0 3) with
    | "jan" -> Some "Jan"
    | "feb" -> Some "Feb"
    | "mar" -> Some "Mar"
    | "apr" -> Some "Apr"
    | "may" -> Some "May"
    | "jun" -> Some "Jun"
    | "jul" -> Some "Jul"
    | "aug" -> Some "Aug"
    | "sep" -> Some "Sep"
    | "oct" -> Some "Oct"
    | "nov" -> Some "Nov"
    | "dec" -> Some "Dec"
    | _ -> None

let parse_cookie_date s =
  match Date.parse s with
  | Some _ as r -> r
  | None -> (
      let time = ref None in
      let day = ref None in
      let month = ref None in
      let year = ref None in
      let handle_other tok =
        let v, cnt, j = parse_small_digits tok 0 4 in
        let rest_non_digit =
          j >= String.length tok || tok.[j] < '0' || tok.[j] > '9'
        in
        if !day = None && (cnt = 1 || cnt = 2) && rest_non_digit then
          day := Some v
        else
          let matched_month =
            if !month = None then
              match parse_cookie_month tok with
              | Some m ->
                  month := Some m;
                  true
              | None -> false
            else false
          in
          if
            (not matched_month) && !year = None
            && (cnt = 2 || cnt = 4)
            && rest_non_digit
          then year := Some (v, cnt)
      in
      List.iter
        (fun tok ->
          if !time = None then
            match parse_cookie_time tok with
            | Some t -> time := Some t
            | None -> handle_other tok
          else handle_other tok)
        (cookie_date_tokens s);
      match (!time, !day, !month, !year) with
      | Some (h, m, sec), Some d, Some mon, Some (y, ycnt) ->
          let y =
            if ycnt = 2 then if y >= 70 then 1900 + y else 2000 + y else y
          in
          if y < 1601 || y > 9999 || d < 1 || d > 31 then None
          else
            Date.parse
              (Printf.sprintf "Thu, %02d %s %04d %02d:%02d:%02d GMT" d mon y h m
                 sec)
      | _ -> None)

let max_attribute_bytes = 1024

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
              (* RFC 6265bis §5.6, as browsers read it: a name is any text
                 without a control character, [a[b]] or [a:b] too. *)
              if
                name = ""
                || (not (Headers.is_value name))
                || not (Headers.is_value value)
              then None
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
                      (* RFC 6265bis §5.6: ignored, so that a cookie's path
                         does not take unbounded memory. *)
                      | _, Some v when String.length v > max_attribute_bytes ->
                          ()
                      | "max-age", Some v -> (
                          match parse_max_age ~now v with
                          | Some exp -> max_age := Some exp
                          | None -> ())
                      | "expires", Some v -> (
                          match parse_cookie_date v with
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
                          else path_attr := None
                      | "path", None -> path_attr := None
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
                    has_path_attr = Option.is_some !path_attr;
                  }))

module Jar = struct
  type entry = { cookie : t; created : int }

  type jar = {
    public_suffix : (string -> bool) option;
    entries : entry list Atomic.t;
    seq : int Atomic.t;
  }

  let max_cookie_bytes = 4096
  let max_per_domain = 50
  let max_total = 3000

  let create ?public_suffix () =
    { public_suffix; entries = Atomic.make []; seq = Atomic.make 0 }

  let rec atomic_update a f =
    let old = Atomic.get a in
    let next = f old in
    if not (Atomic.compare_and_set a old next) then atomic_update a f

  let is_expired ~now c =
    match c.expires with Some exp -> exp <= now | None -> false

  let has_prefix ~prefix name =
    String.length name >= String.length prefix
    && String.lowercase_ascii (String.sub name 0 (String.length prefix))
       = prefix

  let accept_cookie jar (u : Url.t) c =
    if String.length c.name + String.length c.value > max_cookie_bytes then
      None (* RFC 6265bis §4.1.3: the prefixes promise how a cookie was set. *)
    else if has_prefix ~prefix:"__secure-" c.name && not c.secure then None
    else if
      has_prefix ~prefix:"__host-" c.name
      && ((not c.secure) || c.has_domain_attr || (not c.has_path_attr)
        || c.path <> "/")
    then
      None
      (* A [Domain] with a final dot would match a host written with one,
       past a [public_suffix] that knows the names without it. *)
    else if
      c.has_domain_attr
      && String.length c.domain > 0
      && c.domain.[String.length c.domain - 1] = '.'
    then None
    else if String.length c.path > max_attribute_bytes then
      (* The default path, from the request's URL. *)
      None
    else if c.secure && not u.https then None
    else if
      c.has_domain_attr && not (domain_matches ~host:u.host ~domain:c.domain)
    then None
    else if is_ip_host u.host then
      Some { c with domain = u.host; host_only = true }
    else
      match jar.public_suffix with
      | None -> Some { c with domain = u.host; host_only = true }
      | Some is_psl ->
          if not c.has_domain_attr then Some c
          else if is_psl c.domain then
            if c.domain = u.host then
              Some { c with domain = u.host; host_only = true }
            else None
          else Some c

  (* The oldest ones, but a [Secure] cookie only once no other is left: a
     response over http, which anyone on the network can write, must not
     push it out (RFC 6265bis, §5.7). *)
  let drop_oldest pred excess entries =
    if excess <= 0 then entries
    else
      let matching =
        List.sort
          (fun a b ->
            match Bool.compare a.cookie.secure b.cookie.secure with
            | 0 -> Int.compare a.created b.created
            | c -> c)
          (List.filter pred entries)
      in
      let rec take n acc = function
        | _ when n <= 0 -> acc
        | [] -> acc
        | x :: xs -> take (n - 1) (x.created :: acc) xs
      in
      let victims = take excess [] matching in
      List.filter (fun e -> not (List.mem e.created victims)) entries

  (* RFC 6265bis §5.7: from an insecure origin, a cookie may not go in
     front of a [Secure] one of the same name, whose domain matches its
     (either way) and whose path its path matches. *)
  let shadows_secure ~now (u : Url.t) entries c =
    (not u.https) && (not c.secure)
    && List.exists
         (fun e ->
           e.cookie.secure
           && (not (is_expired ~now e.cookie))
           && e.cookie.name = c.name
           && (domain_matches ~host:e.cookie.domain ~domain:c.domain
              || domain_matches ~host:c.domain ~domain:e.cookie.domain)
           && path_matches ~req_path:c.path ~cookie_path:e.cookie.path)
         entries

  let apply_one jar ~now (u : Url.t) entries c =
    if shadows_secure ~now u entries c then entries
    else
      let existing =
        List.find_opt
          (fun e ->
            (not (is_expired ~now e.cookie))
            && e.cookie.name = c.name && e.cookie.domain = c.domain
            && e.cookie.path = c.path)
          entries
      in
      match existing with
      | Some e when e.cookie.secure && not u.https ->
          (* RFC 6265bis §5.6: insecure origins cannot overwrite Secure cookies. *)
          entries
      | _ ->
          let filtered =
            List.filter
              (fun e ->
                not
                  (is_expired ~now e.cookie
                  || e.cookie.name = c.name && e.cookie.domain = c.domain
                     && e.cookie.path = c.path))
              entries
          in
          if is_expired ~now c then filtered
          else
            let created =
              match existing with
              | Some e -> e.created
              | None -> Atomic.fetch_and_add jar.seq 1
            in
            let entries = { cookie = c; created } :: filtered in
            let dom_count =
              List.fold_left
                (fun acc e ->
                  if e.cookie.domain = c.domain then acc + 1 else acc)
                0 entries
            in
            let entries =
              if dom_count > max_per_domain then
                drop_oldest
                  (fun e -> e.cookie.domain = c.domain)
                  (dom_count - max_per_domain)
                  entries
              else entries
            in
            let total = List.length entries in
            if total > max_total then
              drop_oldest (fun _ -> true) (total - max_total) entries
            else entries

  let store jar ~now ~url headers =
    match Url.parse url with
    | Error _ -> ()
    | Ok u -> (
        let parsed =
          List.filter_map
            (fun raw ->
              match parse ~now ~url raw with
              | Some c -> accept_cookie jar u c
              | None -> None)
            (Headers.get_all headers "set-cookie")
        in
        match parsed with
        | [] -> ()
        | cookies ->
            atomic_update jar.entries (fun entries ->
                List.fold_left (apply_one jar ~now u) entries cookies))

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
                 (List.rev
                    (List.rev_map
                       (fun e -> e.cookie.name ^ "=" ^ e.cookie.value)
                       sorted))))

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

let is_cookie_octet c =
  c >= '!' && c <= '~' && c <> '"' && c <> ',' && c <> ';' && c <> '\\'

let is_cookie_value s =
  let len = String.length s in
  if len >= 2 && s.[0] = '"' && s.[len - 1] = '"' then
    let rec go i = i >= len - 1 || (is_cookie_octet s.[i] && go (i + 1)) in
    go 1
  else String.for_all is_cookie_octet s

let is_cookie_domain d =
  let len = String.length d in
  len > 0
  && d.[0] <> '-'
  && d.[len - 1] <> '-'
  &&
  let rec go prev_dot i =
    if i >= len then not prev_dot
    else
      match d.[i] with
      | '.' -> (not prev_dot) && go true (i + 1)
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' -> go false (i + 1)
      | _ -> false
  in
  (* Leading '.' is allowed by legacy RFC 6265 clients as long as another
     label follows. *)
  if d.[0] = '.' then len > 1 && go true 1 else go false 0

let set_cookie ?max_age ?expires ?domain ?path ?(secure = true)
    ?(http_only = true) ?same_site name value =
  if not (Headers.is_name name) then
    invalid_arg "Navette_kit.Cookie.set_cookie: invalid cookie name";
  if not (is_cookie_value value) then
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
      if not (is_cookie_domain d) then
        invalid_arg "Navette_kit.Cookie.set_cookie: invalid domain";
      Buffer.add_string buf "; Domain=";
      Buffer.add_string buf d
  | None -> ());
  (match path with
  | Some p ->
      if (not (Headers.is_value p)) || String.contains p ';' then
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
