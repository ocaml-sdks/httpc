# To do

Ideas to make httpc more robust or faster, besides the milestones in
DESIGN.md. Each one is waiting for someone to do it, or to decide it is
not worth it.

## Robustness

- **Limits on what the server sends**: response heads are capped (see
  DESIGN.md), but not how much of an error body a runner keeps. This
  matters more once httpc decompresses bodies.
- **Failing fast for a host that is down.** After a few failed
  connections, new requests to that host could fail at once for a short
  while, rather than each waiting for its own connect timeout.
- **Time that no timeout counts.** A request's timeout runs from the
  moment it has a connection to the end of the response's headers. Two
  waits are left to the caller: waiting for a place, which never ends if
  the server allows no HTTP/2 stream (`SETTINGS_MAX_CONCURRENT_STREAMS`
  of 0) and keeps it so; and reading a body whose server stops sending.
  A limit on each, off by default as in most clients, or a time without
  a byte while the caller waits for the next chunk, would cover them.
- **The HPACK table of what httpc sends.** h2 takes the server's
  `SETTINGS_HEADER_TABLE_SIZE` as the size of the table it keeps of the
  headers it sent. A server that gives a huge one makes the client keep
  every distinct header it sent, such as each `Idempotency-Key`, for the
  life of the connection. h2 could keep to 4 KiB, telling the server so.

## Performance

- **Session resumption with OpenSSL, upstream.** The drivers resume
  sessions with functions from a branch of ocaml-ssl (see the README),
  to be proposed upstream. A connection keeps one session, the last
  ticket it read: OpenSSL's callback for new sessions
  (`SSL_CTX_sess_set_new_cb`) would keep each ticket, such as the two
  that lighttpd and OpenSSL give after a full handshake.
- **Fewer copies when reading.** Each chunk goes from a bigstring to a
  string. Counting allocations in the download benchmark would say
  whether reusing buffers is worth it.
- **`Expect: 100-continue` for large uploads**, so that a server that
  refuses the request (401, 413) does so before the body is sent.

## Observability

- **Counters on the client**: connections opened, reused, retired and
  failed, and PINGs that got no answer. Long runs next to libcurl, before
  httpc becomes a default, need them.
