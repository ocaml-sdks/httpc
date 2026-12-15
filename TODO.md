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
