# To do

Ideas to make httpc more robust or faster, besides the milestones in
DESIGN.md. Each one is waiting for someone to do it, or to decide it is
not worth it.

## Robustness

- **Limits on what the server sends**: response heads are capped (see
  DESIGN.md), but not how much of an error body a runner keeps. This
  matters more once httpc decompresses bodies.

## Performance

- **Session resumption with OpenSSL, upstream.** The drivers resume
  sessions with functions from a branch of ocaml-ssl (see the README),
  to be proposed upstream.
- **Read-ahead with OpenSSL.** OpenSSL reads each record in two
  system calls, its header then the rest. With `SSL_CTX_set_read_ahead`,
  a small request takes two reads instead of three, and a large HTTP/1.1
  download about 11% less CPU; HTTP/2 does not change. ocaml-ssl has no
  binding for it yet: a branch of vouillon/ocaml-ssl, `read-ahead`, adds
  `Ssl.set_read_ahead`, and is proposed upstream. Once ocaml-ssl has it,
  the OpenSSL drivers' default context can turn it on: both call
  `SSL_read` before they wait for the socket, which read-ahead needs.
- **One copy fewer when reading.** With OpenSSL or plain TCP, the bytes
  a socket gives now go straight to httpun's or h2's buffer, and a
  download allocates 1.3 bytes for each byte of body, down from 2.3
  (`bench/run.sh` prints it). With ocaml-tls it allocates 7.6, mostly
  in ocaml-tls's decryption. `Body.next_slice` gives each chunk as a
  slice of the codec's bigstring, without the string that `Body.next`
  makes; the bench does not use it yet, so its gain is not measured.
