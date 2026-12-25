(** Zstandard compression ([Content-Encoding: zstd], RFC 8878) for {!Httpc} and
    {!Httpd}, with the C library libzstd, version 1.4.0 or later.

    For a client, add the decoder to the configuration:

    {[
      let config =
        {
          Httpc.Client.default_config with
          decompress = true;
          decoders = [ Navette_zstd.decoder () ];
        }
    ]}

    For a server, give the encoder to [compress], here with Eio:

    {[
      let handler =
        Httpd_eio.compress ~encoders:[ Navette_zstd.encoder () ] handler
    ]} *)

val version : unit -> int * int * int
(** The version of libzstd that the program uses: [(major, minor, patch)]. *)

val min_level : unit -> int
(** The lowest compression level that libzstd accepts. *)

val max_level : unit -> int
(** The highest compression level that libzstd accepts. *)

val decoder :
  ?window_log_max:int -> ?buffer_size:int -> unit -> Httpc.Client.decoder
(** The decoder, for {!Httpc.Client.config.decoders}.

    - [window_log_max] limits the memory that a body can make the decoder use.
      To decompress a body, the decoder has to keep its most recent bytes,
      called the window, whose size the sender chooses. A body that asks for a
      window larger than [2^window_log_max] bytes is refused. The default is
      [23], or 8 MiB, the largest window that RFC 9659 allows for
      [Content-Encoding: zstd]. The value must be from [10] to [31].
    - [buffer_size] is the size in bytes of the pieces of output, [16384] by
      default.

    The formats of zstd before version 0.8, which libzstd may still read, are
    refused: they are not those of RFC 8878, and ignore [window_log_max].

    A body may consist of several zstd frames, one after the other (RFC 8878
    §3.1.1). It is an error if the last frame is cut short, or if anything else
    follows it.

    Each created {!Httpc.Client.decoder_instance} must be used from one domain
    at a time. *)

val encoder : ?level:int -> unit -> Httpd.Server.encoder
(** The encoder, for {!Httpd.Server.S.compress},
    {!Httpd.Server.S.compress_response}, and the [compress] middleware of
    [Httpd_router].

    [level] is [3] by default, as in zstd, and must be from {!min_level} to
    {!max_level}. Each created {!Httpd.Server.encoder_stream} must be used from
    one domain at a time. *)

val compress_string : ?level:int -> string -> string
(** Compresses a string. [level] is [3] by default. *)

val decompress_string :
  ?window_log_max:int -> ?max:int -> string -> (string, string) result
(** Decompresses a string. [window_log_max] is as for {!decoder}. With [max], it
    fails if the result is longer than [max] bytes. *)
