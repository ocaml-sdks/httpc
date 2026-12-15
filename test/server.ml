(* A server without I/O, for the tests: httpun's server connection, under
   TLS (Tls.Engine) or in clear. Bytes go in with [input] and come out of
   [output]. *)

module H = Httpun

type tls = No_tls | Tls of Tls.Engine.state | Tls_closed

type t = {
  h1 : H.Server_connection.t;
  mutable tls : tls;
  plain : Buffer.t; (* bytes httpun has not taken *)
  out : Buffer.t; (* bytes for the client *)
  mutable out_closed : bool; (* the server closed its side *)
  mutable received : int; (* bytes received, decrypted *)
}

let create ?tls handler =
  let h1 = H.Server_connection.create handler in
  {
    h1;
    tls =
      (match tls with None -> No_tls | Some c -> Tls (Tls.Engine.server c));
    plain = Buffer.create 100;
    out = Buffer.create 100;
    out_closed = false;
    received = 0;
  }

let rec feed t =
  if Buffer.length t.plain > 0 then
    match H.Server_connection.next_read_operation t.h1 with
    | `Read ->
        let s = Buffer.contents t.plain in
        let bs = Bigstringaf.of_string s ~off:0 ~len:(String.length s) in
        let used =
          H.Server_connection.read t.h1 bs ~off:0 ~len:(String.length s)
        in
        Buffer.clear t.plain;
        Buffer.add_string t.plain (String.sub s used (String.length s - used));
        if used > 0 then feed t
    | `Yield | `Close -> ()

let input t s =
  match t.tls with
  | No_tls ->
      t.received <- t.received + String.length s;
      Buffer.add_string t.plain s;
      feed t
  | Tls_closed -> ()
  | Tls st -> (
      match Tls.Engine.handle_tls st s with
      | Error (_, `Response alert) ->
          Buffer.add_string t.out alert;
          t.tls <- Tls_closed;
          t.out_closed <- true
      | Ok (st, _eof, `Response resp, `Data data) ->
          t.tls <- Tls st;
          Option.iter (Buffer.add_string t.out) resp;
          Option.iter
            (fun d ->
              t.received <- t.received + String.length d;
              Buffer.add_string t.plain d)
            data;
          feed t)

let input_eof t =
  let s = Buffer.contents t.plain in
  let bs = Bigstringaf.of_string s ~off:0 ~len:(String.length s) in
  ignore
    (H.Server_connection.read_eof t.h1 bs ~off:0 ~len:(String.length s) : int)

(* Moves httpun's output to [out]. *)
let rec pull t =
  if not t.out_closed then
    match H.Server_connection.next_write_operation t.h1 with
    | `Write iovecs ->
        let data =
          List.map
            (fun { H.IOVec.buffer; off; len } ->
              Bigstringaf.substring buffer ~off ~len)
            iovecs
        in
        let n = List.fold_left (fun n s -> n + String.length s) 0 data in
        (match t.tls with
        | Tls st -> (
            match Tls.Engine.send_application_data st data with
            | Some (st, record) ->
                t.tls <- Tls st;
                Buffer.add_string t.out record
            | None -> ())
        | No_tls | Tls_closed -> List.iter (Buffer.add_string t.out) data);
        H.Server_connection.report_write_result t.h1 (`Ok n);
        pull t
    | `Yield -> ()
    | `Close _ ->
        (match t.tls with
        | Tls st ->
            let _, alert = Tls.Engine.send_close_notify st in
            Buffer.add_string t.out alert;
            t.tls <- Tls_closed
        | _ -> ());
        t.out_closed <- true

(* Up to [n] bytes for the client. *)
let take t n =
  pull t;
  let s = Buffer.contents t.out in
  let k = min n (String.length s) in
  Buffer.clear t.out;
  Buffer.add_string t.out (String.sub s k (String.length s - k));
  String.sub s 0 k

let has_output t =
  pull t;
  Buffer.length t.out > 0

(* The server closes the connection, as a server does when it is idle. *)
let close t =
  H.Server_connection.shutdown t.h1;
  pull t;
  t.out_closed <- true
