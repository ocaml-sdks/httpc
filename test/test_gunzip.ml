(* Gunzip, the gzip decoder of Httpc.Client, alone (its source is copied
   here, as the library keeps it private). Each input is given whole, cut
   at every byte, a byte at a time, and cut at random: the outcome must not
   depend on the cuts. Each piece lies in a bigstring of its own, between
   bytes that are not part of it, and is scribbled over once the decoder
   asks for the next one. The inputs: valid gzip data, the same with a
   byte more or a byte less, damaged at each byte, and invalid headers and
   trailers. *)

let print fmt = Printf.printf (fmt ^^ "\n%!")

(* A generator of its own (xorshift), since [Random] draws differently on
   OCaml 4.14 and 5. *)
let int rng n =
  let x = !rng in
  let x = Int64.logxor x (Int64.shift_left x 13) in
  let x = Int64.logxor x (Int64.shift_right_logical x 7) in
  let x = Int64.logxor x (Int64.shift_left x 17) in
  rng := x;
  Int64.to_int (Int64.unsigned_rem x (Int64.of_int n))

(* gzip data made by decompress's encoder: its bytes may change from a
   version to the next, so they are not printed. *)
let gzip ?(level = 6) s =
  let i = De.bigstring_create De.io_buffer_size
  and o = De.bigstring_create De.io_buffer_size in
  let w = De.Lz77.make_window ~bits:15 and q = De.Queue.create 4096 in
  let pos = ref 0 and out = Buffer.create 256 in
  let refill buf =
    let n = min (String.length s - !pos) (Bigstringaf.length buf) in
    Bigstringaf.blit_from_string s ~src_off:!pos buf ~dst_off:0 ~len:n;
    pos := !pos + n;
    n
  in
  let flush buf n =
    Buffer.add_string out (Bigstringaf.substring buf ~off:0 ~len:n)
  in
  let cfg = Gz.Higher.configuration Gz.Unix (fun () -> 0l) in
  Gz.Higher.compress ~level ~w ~q ~refill ~flush () cfg i o;
  Buffer.contents out

(* Python's [gzip.compress(b"", mtime=0)] *)
let empty_member =
  "\x1f\x8b\x08\x00\x00\x00\x00\x00\x02\xff\x03\x00\x00\x00\x00\x00\x00\x00\x00\x00"

(* Python's [gzip.compress(b"hello, world\n", mtime=0)]: fixed Huffman
   codes. *)
let hello =
  "\x1f\x8b\x08\x00\x00\x00\x00\x00\x02\xff\xcb\x48\xcd\xc9\xc9\xd7\x51\x28\xcf\x2f\xca\x49\xe1\x02\x00\x53\x74\x24\xf4\x0d\x00\x00\x00"

(* [gzip -n] of 24 a's. decompress's De.Inf read one byte of the trailer
   as part of the deflate data, and gave it back only when asked again. *)
let a24 =
  "\x1f\x8b\x08\x00\x00\x00\x00\x00\x00\x03\x4b\x4c\xc4\x0e\x00\x84\x7a\x02\xe6\x18\x00\x00\x00"

(* FNAME "a.json" and FCOMMENT "a comment", around "{}" compressed by
   Python's zlib. *)
let names =
  "\x1f\x8b\x08\x18\x00\x00\x00\x00\x00\x03\x61\x2e\x6a\x73\x6f\x6e\x00\x61\x20\x63\x6f\x6d\x6d\x65\x6e\x74\x00\xab\xae\x05\x00\x43\xbf\xa6\xa3\x02\x00\x00\x00"

let crc32 s =
  Int32.to_int
    Checkseum.Crc32.(to_int32 (digest_string s 0 (String.length s) default))
  land 0xffffffff

(* [member], whose header has no flags, with a header that has every
   field: FEXTRA, FNAME, FCOMMENT and FHCRC, its CRC16 xored with [damage]. *)
let all_fields ?(damage = 0) member =
  let header =
    "\x1f\x8b\x08\x1e\x00\x00\x00\x00\x00\xff\x04\x00AB\x00\x00name\x00comment\x00"
  in
  let crc16 = crc32 header land 0xffff lxor damage in
  header
  ^ String.init 2 (fun i -> Char.chr ((crc16 lsr (8 * i)) land 0xff))
  ^ String.sub member 10 (String.length member - 10)

(* A header that decompress's encoder makes: it takes the CRC32's high 16
   bits for FHCRC, where RFC 1952 and zlib take the low ones. *)
let decompress_hcrc member =
  let header = "\x1f\x8b\x08\x02\x00\x00\x00\x00\x00\x03" in
  let crc16 = crc32 header lsr 16 in
  header
  ^ String.init 2 (fun i -> Char.chr ((crc16 lsr (8 * i)) land 0xff))
  ^ String.sub member 10 (String.length member - 10)

let set s i c = String.mapi (fun j d -> if j = i then c else d) s
let xor s i x = set s i (Char.chr (Char.code s.[i] lxor x))

(* Words, for text that compresses with dynamic Huffman codes. *)
let text rng n =
  let words =
    [|
      "the ";
      "body ";
      "of ";
      "a ";
      "response, ";
      "gzip ";
      "{\"id\": ";
      "42";
      "}\n";
    |]
  in
  let b = Buffer.create n in
  while Buffer.length b < n do
    Buffer.add_string b words.(int rng (Array.length words))
  done;
  Buffer.sub b 0 n

let buffer_size = 1024

(* What the decoder makes of [pieces]: its output, or its error. *)
let decode pieces =
  let d = Gunzip.create ~buffer_size () in
  let out = Buffer.create 256 in
  let current = ref None and finished = ref false and steps = ref 0 in
  let rec go pieces =
    incr steps;
    if !steps > 10_000_000 then Error "too many steps"
    else
      match Gunzip.next d with
      | `Output (buf, off, len) ->
          if len <= 0 || len > buffer_size then
            Error (Printf.sprintf "an output of %d bytes" len)
          else (
            Buffer.add_string out (Bigstringaf.substring buf ~off ~len);
            go pieces)
      | `Await -> (
          Option.iter (fun b -> Bigarray.Array1.fill b '\xaa') !current;
          if !finished then Error "asks for input after its end"
          else
            match pieces with
            | [] ->
                finished := true;
                Gunzip.finish d;
                go []
            | p :: rest ->
                let n = String.length p in
                let b = Bigstringaf.create (n + 6) in
                Bigarray.Array1.fill b '\x1f';
                Bigstringaf.blit_from_string p ~src_off:0 b ~dst_off:3 ~len:n;
                current := Some b;
                Gunzip.input d b ~off:3 ~len:n;
                go rest)
      | `End -> (
          match Gunzip.next d with
          | `End -> Ok (Buffer.contents out)
          | _ -> Error "not at its end again")
      | `Error m -> (
          match Gunzip.next d with
          | `Error m' when m = m' -> Error m
          | _ -> Error "not the same error again")
  in
  match go pieces with
  | r -> r
  | exception e -> Error ("exception: " ^ Printexc.to_string e)

let bytes s = List.init (String.length s) (fun i -> String.make 1 s.[i])

let random_cuts rng s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let k = min (1 + int rng 40) (String.length s - i) in
      go (i + k) (String.sub s i k :: acc)
  in
  go 0 []

(* The ways to cut [s]: [full] adds every cut in two pieces. *)
let cuttings ~full rng s =
  let n = String.length s in
  [ ("whole", [ s ]); ("a byte at a time", bytes s) ]
  @ List.init 4 (fun i ->
      (Printf.sprintf "random cuts %d" i, random_cuts rng s))
  @
  if full then
    List.init
      (max 0 (n - 1))
      (fun i ->
        ( Printf.sprintf "cut at %d" (i + 1),
          [ String.sub s 0 (i + 1); String.sub s (i + 1) (n - i - 1) ] ))
  else []

let show = function
  | Ok s ->
      if String.length s <= 24 then Printf.sprintf "%S" s
      else Printf.sprintf "%d bytes" (String.length s)
  | Error m -> "error: " ^ m

(* The kind of an error, without the details that zlib gives. *)
let kind = function
  | Ok _ -> "the same output"
  | Error m -> (
      match String.index_opt m ':' with
      | Some i -> "error: " ^ String.sub m 0 i
      | None -> "error: " ^ m)

(* zlib's own words may depend on the cuts: 1.4 says "invalid distance
   code" or "invalid literal/length/distance code" of the same data. *)
let same a b =
  match (a, b) with Error _, Error _ -> kind a = kind b | _ -> a = b

(* The outcome of [s] whole, after checking that the other cuttings give
   the same. *)
let outcome ?(full = true) rng s =
  let whole = decode [ s ] in
  List.iter
    (fun (how, pieces) ->
      let r = decode pieces in
      if not (same r whole) then
        print "  DIFFERS, %s: %s, whole: %s" how (show r) (show whole))
    (cuttings ~full rng s);
  whole

(* [tally]: [s] is a literal, whose damaged bytes are tried, and whose
   size is printed. *)
let valid ?(tally = false) rng name s expected =
  let full = String.length s <= 4096 in
  let r = outcome ~full rng s in
  print "== %s: %s%s%s" name
    (if tally then Printf.sprintf "%d bytes, " (String.length s) else "")
    (show r)
    (if r = Ok expected then "" else " (WRONG)");
  if s <> "" then (
    print "  a byte more: %s" (show (outcome ~full rng (s ^ "x")));
    print "  a byte less: %s"
      (show (outcome ~full rng (String.sub s 0 (String.length s - 1)))));
  if tally then (
    (* Each byte damaged: an error, or the same output, whatever the cuts. *)
    let kinds = Hashtbl.create 8 in
    String.iteri
      (fun i _ ->
        List.iter
          (fun x ->
            let r = outcome ~full:false rng (xor s i x) in
            let k =
              match r with
              | Ok o when o <> expected -> "WRONG OUTPUT"
              | r -> kind r
            in
            Hashtbl.replace kinds k
              (1 + Option.value (Hashtbl.find_opt kinds k) ~default:0))
          [ 0x01; 0x80; 0xff ])
      s;
    List.iter
      (fun (k, n) -> print "  damaged: %d %s" n k)
      (List.sort compare (List.of_seq (Hashtbl.to_seq kinds))))

let invalid rng name s = print "== %s: %s" name (show (outcome rng s))

let () =
  let rng = ref 0x9e3779b97f4a7c15L in
  valid ~tally:true rng "nothing" "" "";
  valid ~tally:true rng "an empty member" empty_member "";
  valid ~tally:true rng "fixed Huffman codes" hello "hello, world\n";
  valid ~tally:true rng "24 a's, from gzip -n" a24 (String.make 24 'a');
  let t = text rng 3000 in
  valid rng "stored blocks" (gzip ~level:0 t) t;
  let t = text rng 100_000 in
  valid rng "dynamic Huffman codes, 100 000 bytes" (gzip t) t;
  let t = text rng (2 * buffer_size) in
  valid rng "exactly two output buffers" (gzip t) t;
  let r = String.init 5000 (fun _ -> Char.chr (int rng 256)) in
  valid rng "random bytes" (gzip r) r;
  valid ~tally:true rng "FEXTRA, FNAME, FCOMMENT and FHCRC" (all_fields hello)
    "hello, world\n";
  valid ~tally:true rng "FNAME and FCOMMENT" names "{}";
  valid ~tally:true rng "two members" (a24 ^ hello)
    (String.make 24 'a' ^ "hello, world\n");
  valid ~tally:true rng "three members, the first empty"
    (empty_member ^ hello ^ a24)
    ("hello, world\n" ^ String.make 24 'a');
  invalid rng "not gzip" "{\"id\": 42}";
  invalid rng "zeros after the member" (hello ^ "\x00\x00");
  invalid rng "a wrong CRC-32" (xor hello (String.length hello - 8) 1);
  invalid rng "a wrong length" (xor hello (String.length hello - 1) 1);
  invalid rng "a wrong header CRC" (all_fields ~damage:1 hello);
  invalid rng "FHCRC as decompress makes it" (decompress_hcrc hello);
  invalid rng "a reserved flag" (set hello 3 '\x20');
  invalid rng "compression method 7" (set hello 2 '\x07');
  invalid rng "the header only" (String.sub hello 0 10);
  invalid rng "a dynamic block's header, then zeros"
    (String.sub hello 0 10 ^ "\xfc" ^ String.make 9 '\x00' ^ hello ^ a24)
