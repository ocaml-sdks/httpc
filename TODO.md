# To do

Ideas to make httpc more robust or faster, besides the milestones in
DESIGN.md. Each one is waiting for someone to do it, or to decide it is
not worth it.

## Robustness

- **Limits on what the server sends**: response heads are capped (see
  DESIGN.md), but not how much of an error body a runner keeps. This
  matters more once httpc decompresses bodies.
- **The HPACK table of what httpc sends.** h2 takes the server's
  `SETTINGS_HEADER_TABLE_SIZE` as the size of the table it keeps of the
  headers it sent. A server that gives a huge one makes the client keep
  every distinct header it sent, such as each `Idempotency-Key`, for the
  life of the connection. h2 could keep to 4 KiB, telling the server so.

## Performance

- **Session resumption with OpenSSL, upstream.** The drivers resume
  sessions with functions from a branch of ocaml-ssl (see the README),
  to be proposed upstream.
- **One copy fewer when reading.** With OpenSSL or plain TCP, the bytes
  a socket gives now go straight to httpun's or h2's buffer, and a
  download allocates 1.3 bytes for each byte of body, down from 2.3
  (`bench/run.sh` prints it). With ocaml-tls it allocates 7.6, mostly
  in ocaml-tls's decryption. What is left on httpc's side is the string
  that `Body.next` returns for each chunk: a variant that gives a slice
  of a bigstring, valid until the next call, would remove it, at the
  cost of a second way to read a body.
