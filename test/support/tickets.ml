(* A TLS 1.3 server configuration that gives tickets, and counts the
   tickets it gave that came back: the sessions resumed, for a client that
   offers each ticket once. A handshake may look its ticket up more than
   once. *)

type t = { config : Tls.Config.server; mutable resumed : int }

let server ?(alpn = [ "http/1.1" ]) () =
  let tickets = Hashtbl.create 8 and seen = Hashtbl.create 8 in
  let rec t =
    lazy
      {
        config =
          Result.get_ok
            (Tls.Config.server
               ~certificates:(`Single ([ Certs.cert ], Certs.key))
               ~alpn_protocols:alpn
               ~ticket_cache:
                 {
                   lookup =
                     (fun id ->
                       let found = Hashtbl.find_opt tickets id in
                       if found <> None && not (Hashtbl.mem seen id) then (
                         Hashtbl.replace seen id ();
                         (Lazy.force t).resumed <- (Lazy.force t).resumed + 1);
                       found);
                   ticket_granted =
                     (fun psk epoch ->
                       Hashtbl.replace tickets psk.identifier (psk, epoch));
                   lifetime = 300l;
                   timestamp = Ptime_clock.now;
                 }
               ());
        resumed = 0;
      }
  in
  Lazy.force t
