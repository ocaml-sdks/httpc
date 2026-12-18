(* A gzip decoder (RFC 1952) without I/O, which takes its input in pieces
   of any size: a body's chunks as they arrive. The deflate data goes to
   zlib, through camlzip; the members' headers and trailers are read here,
   as camlzip gives no access to zlib's own gzip decoder.

   The input is a series of gzip members, one or more, or nothing at all,
   which gives nothing. Anything else after a member is an error, as is
   input that ends inside a member. Each member's CRC-32 and length are
   checked. *)

type t

val create : ?buffer_size:int -> unit -> t
(** [buffer_size] (16 KiB) is the size of the output buffer: each piece of
    output is at most that long. *)

val next :
  t ->
  [ `Output of Bigstringaf.t * int * int | `Await | `End | `Error of string ]
(** - [`Output (buf, off, len)]: [len] bytes of output, at least one,
      valid until the next call to [next];
    - [`Await]: the input given so far is used: give more with {!input}, or
      say that there is no more with {!finish};
    - [`End]: the input ended after whole members;
    - [`Error m]: the input is not valid gzip data, or ended inside a
      member. Some of the output decoded just before the error may not
      have been given: with invalid deflate data, the decoder's buffer is
      lost.

    [`End] and [`Error] are given again by later calls. *)

val input : t -> Bigstringaf.t -> off:int -> len:int -> unit
(** After [`Await]: the next piece of input. The bytes must stay as they
    are until [next] gives [`Await] again. An empty piece is ignored. *)

val finish : t -> unit
(** After [`Await]: the input ends here. *)

val close : t -> unit
(** Frees the underlying zlib stream and drops any reference to the last
    input buffer. *)
