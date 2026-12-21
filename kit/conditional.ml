let revalidates headers =
  Headers.mem headers "if-none-match" || Headers.mem headers "if-modified-since"

let validators stored =
  match (Headers.get stored "etag", Headers.get stored "last-modified") with
  | Some etag, _ -> [ ("If-None-Match", etag) ]
  | None, Some date -> [ ("If-Modified-Since", date) ]
  | None, None -> []

let refresh ~stored headers =
  let own = [ "content-length"; "transfer-encoding" ] in
  List.filter (fun (n, _) -> not (Headers.mem headers n)) stored
  @ List.filter
      (fun (n, _) -> not (List.mem (String.lowercase_ascii n) own))
      headers

let no_store headers =
  List.exists
    (fun cc ->
      List.exists
        (fun d -> String.lowercase_ascii (String.trim d) = "no-store")
        (String.split_on_char ',' cc))
    (Headers.get_all headers "cache-control")

let storable ~status headers =
  status >= 200 && status < 300
  && (not (no_store headers))
  && (Headers.mem headers "etag" || Headers.mem headers "last-modified")
