(* FIPS 180-4 SHA-1, used exclusively for RFC 6455 Sec-WebSocket-Accept. *)

let rotl32 x n =
  Int32.logor (Int32.shift_left x n) (Int32.shift_right_logical x (32 - n))

let read_be32 b off =
  let b0 = Int32.of_int (Bytes.get_uint8 b off) in
  let b1 = Int32.of_int (Bytes.get_uint8 b (off + 1)) in
  let b2 = Int32.of_int (Bytes.get_uint8 b (off + 2)) in
  let b3 = Int32.of_int (Bytes.get_uint8 b (off + 3)) in
  Int32.logor
    (Int32.logor (Int32.shift_left b0 24) (Int32.shift_left b1 16))
    (Int32.logor (Int32.shift_left b2 8) b3)

let write_be32 b off v =
  Bytes.set_uint8 b off
    (Int32.to_int (Int32.logand (Int32.shift_right_logical v 24) 0xffl));
  Bytes.set_uint8 b (off + 1)
    (Int32.to_int (Int32.logand (Int32.shift_right_logical v 16) 0xffl));
  Bytes.set_uint8 b (off + 2)
    (Int32.to_int (Int32.logand (Int32.shift_right_logical v 8) 0xffl));
  Bytes.set_uint8 b (off + 3) (Int32.to_int (Int32.logand v 0xffl))

let digest s =
  let len = String.length s in
  let bit_len = Int64.mul (Int64.of_int len) 8L in
  (* Message + 0x80 + zero padding + 8-byte big-endian bit length, multiple of 64. *)
  let pad_len =
    let rem = (len + 9) mod 64 in
    if rem = 0 then len + 9 else len + 9 + (64 - rem)
  in
  let buf = Bytes.make pad_len '\x00' in
  Bytes.blit_string s 0 buf 0 len;
  Bytes.set_uint8 buf len 0x80;
  let hi = Int64.to_int32 (Int64.shift_right_logical bit_len 32) in
  let lo = Int64.to_int32 bit_len in
  write_be32 buf (pad_len - 8) hi;
  write_be32 buf (pad_len - 4) lo;
  let h0 = ref 0x67452301l in
  let h1 = ref 0xEFCDAB89l in
  let h2 = ref 0x98BADCFEl in
  let h3 = ref 0x10325476l in
  let h4 = ref 0xC3D2E1F0l in
  let w = Array.make 80 0l in
  let blocks = pad_len / 64 in
  for blk = 0 to blocks - 1 do
    let base = blk * 64 in
    for i = 0 to 15 do
      w.(i) <- read_be32 buf (base + (i * 4))
    done;
    for i = 16 to 79 do
      w.(i) <-
        rotl32
          (Int32.logxor
             (Int32.logxor w.(i - 3) w.(i - 8))
             (Int32.logxor w.(i - 14) w.(i - 16)))
          1
    done;
    let a = ref !h0 in
    let b = ref !h1 in
    let c = ref !h2 in
    let d = ref !h3 in
    let e = ref !h4 in
    for i = 0 to 79 do
      let f, k =
        if i < 20 then
          ( Int32.logor (Int32.logand !b !c) (Int32.logand (Int32.lognot !b) !d),
            0x5A827999l )
        else if i < 40 then (Int32.logxor (Int32.logxor !b !c) !d, 0x6ED9EBA1l)
        else if i < 60 then
          ( Int32.logor
              (Int32.logor (Int32.logand !b !c) (Int32.logand !b !d))
              (Int32.logand !c !d),
            0x8F1BBCDCl )
        else (Int32.logxor (Int32.logxor !b !c) !d, 0xCA62C1D6l)
      in
      let temp =
        Int32.add (Int32.add (rotl32 !a 5) f) (Int32.add (Int32.add !e k) w.(i))
      in
      e := !d;
      d := !c;
      c := rotl32 !b 30;
      b := !a;
      a := temp
    done;
    h0 := Int32.add !h0 !a;
    h1 := Int32.add !h1 !b;
    h2 := Int32.add !h2 !c;
    h3 := Int32.add !h3 !d;
    h4 := Int32.add !h4 !e
  done;
  let out = Bytes.create 20 in
  write_be32 out 0 !h0;
  write_be32 out 4 !h1;
  write_be32 out 8 !h2;
  write_be32 out 12 !h3;
  write_be32 out 16 !h4;
  Bytes.unsafe_to_string out
