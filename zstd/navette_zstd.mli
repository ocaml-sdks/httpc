(** Zstandard ([Content-Encoding: zstd], RFC 8878) streaming compression and
    decompression for {!Httpc} and {!Httpd}, backed by [libzstd], version
    1.4.0 or later.

    Client usage (with any driver):

    {[
      let config =
        {
          Httpc.Client.default_config with
          decompress = true;
          decoders = [ Navette_zstd.decoder () ];
        }
    ]}

    Server usage (with any driver or [Httpd_router]):

    {[
      let handler =
        Httpd_eio.compress ~encoders:[ Navette_zstd.encoder () ] handler
    ]} *)

val version : unit -> int * int * int
(** Returns the linked [libzstd] version as [(major, minor, patch)]. *)

val min_level : unit -> int
(** Minimum compression level accepted by the linked [libzstd]. *)

val max_level : unit -> int
(** Maximum compression level accepted by the linked [libzstd]. *)

val decoder :
  ?window_log_max:int -> ?buffer_size:int -> unit -> Httpc.Client.decoder
(** [decoder ?window_log_max ?buffer_size ()] returns a pluggable ["zstd"]
    decoder for {!Httpc.Client.config.decoders}.

    - [window_log_max]: caps the window that a frame may ask for, which
      the decoder holds while it decodes the frame, at [2^window_log_max]
      bytes (default [23], 8 MiB, the most that RFC 9659 lets an encoder
      use for [Content-Encoding: zstd]; must be in [10..31]). A frame that
      asks for more is refused.
    - [buffer_size]: output slice size in bytes (default [16384]).

    Supports multi-frame concatenated zstd streams (RFC 8878 §3.1.1) and
    rejects truncated frames and trailing non-frame bytes. *)

val encoder : ?level:int -> unit -> Httpd.Server.encoder
(** [encoder ?level ()] returns a pluggable ["zstd"] encoder for
    {!Httpd.Server.S.compress} / {!Httpd.Server.S.compress_response} (and
    [Httpd_router.Make(S).Middleware.compress]).

    [level] defaults to [3] (zstd's default) and must be between
    {!min_level} and {!max_level}. *)

val compress_string : ?level:int -> string -> string
(** One-shot zstd compression of a string (default [level = 3]). *)

val decompress_string :
  ?window_log_max:int -> ?max:int -> string -> (string, string) result
(** Streaming zstd decompression of a string, enforcing [window_log_max]
    (default [23], as for {!decoder}) and an optional maximum output length
    [max] in bytes. *)
