(* At the [Debug] level, ocaml-tls's source "tls.tracing" writes the decrypted
   traffic and the keys. [Logs.set_level] changes all the sources, at any time:
   one look when a connection opens would not do. This does not put the level
   back after each call to ocaml-tls, since another domain may be in one. *)

let silence () =
  (* To call once ocaml-tls is there: a source exists from the time when its
     module starts. *)
  let sources =
    List.filter
      (fun src -> Logs.Src.name src = "tls.tracing")
      (Logs.Src.list ())
  in
  fun () ->
    List.iter
      (fun src ->
        if Logs.Src.level src = Some Logs.Debug then
          Logs.Src.set_level src (Some Logs.Info))
      sources
