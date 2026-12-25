# The design of httpc

httpc is an HTTP client for OCaml. It supports HTTP/1.1 and HTTP/2,
keeps a pool of connections, and runs with Eio, Lwt and Async. This
repository also contains httpd, a server built the same way, and
packages built on the two.

The first users of httpc are the runners of
[openapi-gen](https://github.com/ocaml-sdks/openapi-gen): the code that
sends the requests of the ocaml-sdks SDKs. Today the runners use
libcurl, or cohttp, which opens a connection for each request. This
document says what they need from a client, and how httpc provides it.

Some terms are used throughout:

- a **driver** is the package that runs httpc or httpd with one
  concurrency library, such as `navette-eio`;
- the driver gives the client or the server a **runner**, a module with
  the operations it needs, such as tasks, timers and sockets (the
  runners of openapi-gen are something else);
- **without I/O** describes code that never touches a socket: it takes
  the bytes that were read, and returns the bytes to write;
- the **virtual runner** is the one used by tests. Its clock is
  simulated and its sockets are in memory;
- **h2c** is HTTP/2 without TLS.

## What the runners need

This list comes from three places in openapi-gen: the signature that the
Lwt runner requires of its HTTP library (`Openapi_http`), the libcurl
code that the Lwt and Async runners share, and the section "Connections
that each host gets right" of its TODO.

- **Two ways to send.** A request whose response comes back whole, and a
  request whose response body comes back as a stream, as soon as the
  status and headers are known. A streamed response can be aborted,
  which frees its connection, or its HTTP/2 stream, at once.
- **Streamed request bodies**, with their length when it is known, sent
  chunked otherwise.
- **The faster side waits for the slower one.** If the program does not
  read the response's body, the server has to stop sending once a buffer
  is full. A request's body is asked for one chunk at a time.
- **Errors that say whether the request left.** libcurl sends a request
  again, on a new connection, when a reused one turns out to be closed,
  so the runners send a request that must not be sent twice on a new
  connection. httpc instead says, with each error, whether any byte of
  the request was written. A runner can then retry a request that never
  left, whatever its method, and reuse connections for all requests.
- **A pool**, shared by the clients of a program, with a cap on the
  connections to each host, where:
  - the wait for a place does not count in an attempt's timeout;
  - a cancelled request gives its place back;
  - a streamed response keeps its place until its end.
- **Decompression**, when asked: the runners ask for gzip on JSON
  responses.
- **What libcurl does without being asked**: the system's CA
  certificates, SNI and ALPN, happy eyeballs, proxies from `HTTPS_PROXY`
  and `NO_PROXY`, and a timeout for each phase.

What stays in the runners: redirects, retries, rate limits and pacing.
httpc follows no redirect, so it never sends a request's credentials to
another host on its own. The rules that say what a redirect may keep are
in `navette-kit`, described below, which the runners and the session
share.

Two other users need more, which httpc also gives:

- gcloud's gRPC client needs long-lived HTTP/2 streams with trailers,
  and keepalive PINGs;
- the WebSocket transports of the OpenAI SDK need a connection handed
  over after `101 Switching Protocols`.

## Layers

### The shared functions, `navette-kit`

httpc only carries requests and responses. It sends the URL, the method
and the headers that it is given, as they are, and returns the status,
the headers and a stream of the body. That is what a signed request
needs, such as AWS's SigV4, and what openapi-gen's runners need, since
they compute every header and every query parameter of a request from an
operation of the spec. A program that calls an API by hand needs more: a
query built from parameters, a header looked up in any case, a form or
JSON body, redirects followed without leaking credentials, retries,
cookies.

That code is in two packages, so that a runner can use a part of it and
still control its requests:

1. `navette-kit` has functions that work on plain strings and lists,
   with no I/O. They read and write headers, URLs and bodies, and make
   decisions such as what to do with a redirect. httpc and httpd use it
   too.
2. `navette-httpc-session`, a session over httpc's client: a base URL, default
   headers, credentials, a cookie jar, a redirect policy and retries. It
   uses `navette-kit`, and makes choices that do not suit every program
   (see [The session](#the-session)).

The runners use the first and never the second. Their own rules are more
complex than a session's: pacing, deadlines, a log line for each
redirect and retry, GitHub's rate-limit rules, a cache. But the rules
that decide what is safe, such as which headers a redirect drops, are
then written once, for both. `navette-kit` does no I/O and does not know
httpc, so the runners can also use it with curl, cohttp, or `fetch` in a
browser. It depends on the standard library alone, and builds with OCaml
4.14. CI also runs its tests with js_of_ocaml, where an `int` has 32
bits.

Three rules give the caller precise control:

- **Plain types.** Headers are `(string * string) list`, and URLs are
  strings. There is no abstract map of headers, and no URL type that is
  parsed and printed again: that round trip is what made the `uri`
  package rewrite `a|b` into `a%7Cb`, which breaks a signature.
- **No hidden changes.** A function changes what it is asked to change
  and nothing else. `Headers.set` replaces the headers of one name and
  leaves the others in their order and case; `Query.append` adds
  parameters after a URL's query without decoding or re-encoding what is
  there.
- **Explicit encodings.** Percent-encoding takes the set of characters
  that stay as they are (`Pct`): RFC 3986's unreserved characters, those
  of a path segment, of a query value, of a form. The caller chooses
  one, as OpenAPI's styles require.

The modules fall in four groups:

- **Requests:** `Method`; `Headers`, looked up in any case; `Url`,
  httpc's own parser, so that what a program reads of a URL agrees with
  what httpc sends, with `origin`, `same_origin` and `resolve` for a
  `Location`, and nothing that prints a URL back from its parts; `Pct`
  and `Query`.
- **Headers that programs read**, each parser fuzzed: `Media_type`,
  `Date` (the three forms of RFC 9110 in, IMF-fixdate out), `Link`
  (RFC 8288, for pagination), `Auth` (Basic, Bearer, and the challenges
  of `WWW-Authenticate`), `Content_disposition` (with RFC 8187's
  `filename*`). `Sse` reads and writes server-sent events.
- **Bodies:** `Form` and `Multipart`. A multipart boundary is the
  caller's, so that the library needs no random numbers; the session
  draws one.
- **Decisions:** `Redirect`, `Retry` and `Cookie`.

`Redirect.next` takes a policy, the request and the response's status
and headers, and gives the next request, if any. A request is a record
generic in its body, so that the runners' and the session's both fit. A
redirect from https to http is always refused: dropping the credentials
would still leave the URL, the body and the response unencrypted, and a
program that must follow one can read the `Location` itself. The default
policy follows five redirects. Across origins, it drops the headers
whose name holds one of the words of `Redirect.default_credentials`:
`auth`, `cookie`, `key`, `token`, `secret`, `password`, `session` and
`signature`, the words of httpc's `sensitive_headers`, so that one list
says what a credential is. A 303 becomes a GET without a body and
without the headers that describe it. Any other redirect keeps the
method and the body, a 301 or 302 after a POST too, which browsers and
curl turn into a GET: GitHub's API asks that the request be sent again
as it was, and for an API, a POST that became a GET may succeed without
doing what was asked. But a body does not go to another origin: a
redirect that would carry one there is refused, unless the policy's
`cross_origin_body` allows it. A body often holds a secret, an OAuth
client secret or a password in a form, and dropping the credential
headers does not protect it: a token request to a wrong host name, which
redirects elsewhere, would post the secret to whoever the `Location`
names. Browsers and curl do send the body again on a 307 or 308 to
another origin; an API client has little reason to.

`Retry` says whether a method may be sent twice, and how long to wait
before a retry. The wait is what `Retry-After` or `retry-after-ms` asks
for. Without them, the first retry waits a given delay, and each one
after waits twice as long, up to a maximum. Up to a quarter of the delay
is then removed at random, so that clients that fail together do not
retry together. The random generator is seeded from the system. The
caller decides whether to retry, since the runners' rules know GitHub's
rate limits and GraphQL's error codes, which a general library should
not.

`Cookie` is RFC 6265, in memory. Without a list of public suffixes, a
server could set a cookie for a whole suffix such as `co.uk`, so a jar
made without `public_suffix` keeps every cookie host-only: it goes back
only to the host that set it. That is safe, and enough for APIs, which
rarely use cookies; a program that needs domain cookies gives the
function, from a package of the list. A plain http response cannot set
or replace a `Secure` cookie, and the jar bounds its size, the paths
of its cookies included. It can be
shared by threads and domains: its state is an `Atomic`.

No function of `navette-kit` parses a value and prints it back: headers
stay in their order and case, and a URL's target stays as written, since
a change of a byte breaks a signature made over the request. httpc's own
names stay too: `Client.meth` is the same type as
`Navette_kit.Method.t`.

### Connections, without I/O

A connection is a state machine that does no I/O. A driver moves bytes
between a socket and it, in two loops: one reads (`next_read`,
`read_done`), the other writes (`next_write`, `write_done`, waiting with
`on_writable` when there is nothing to write). This is the shape of
gcloud's HTTP/2 connection, and of httpun's and h2's own connections.

A connection has two parts:

- **TLS**, through `Tls.Engine` from ocaml-tls, which also has no I/O.
  The handshake offers, through ALPN, `h2` and `http/1.1`, or those of
  the two that the client speaks. TLS can also be left to the runner
  (below).
- **The protocol**, chosen by ALPN once the handshake is done: HTTP/1.1
  over httpun, or HTTP/2 over h2. A client that does not speak HTTP/1.1
  fails the connection when ALPN chooses anything else than `h2`.
  Without TLS, the client uses HTTP/1.1, or HTTP/2 from the first byte
  (h2c), which RFC 9113 calls "prior knowledge".

The protocols that a client speaks are a list (`config.protocols`):
HTTP/1.1, HTTP/2 over TLS, and h2c, as in Go's `Transport.Protocols`.
The default speaks HTTP/1.1 and HTTP/2 over TLS. A gRPC client uses only
HTTP/2. It also needs h2c, for the local emulators of Google's services.
Through an http:// or https:// proxy, an http request in HTTP/2 goes
through a tunnel, as an upgrade does, since a proxy forwards HTTP/1.1.
HTTP/3 would be one more protocol in the list.

httpun's and h2's client connections take care of the wire format. The
connection adds what the pool needs to know: whether it can take one
more request, whether a request's bytes were written, and whether the
server has closed it.

httpun and h2 come from forks,
[ocaml-sdks/httpun](https://github.com/ocaml-sdks/httpun) and
[ocaml-sdks/ocaml-h2](https://github.com/ocaml-sdks/ocaml-h2), whose
fixes are on their way upstream. httpc uses copies of them, under other
names, so that a program can use httpc together with the released httpun
and h2 (`vendor/README.md`). The copies are a package of their own,
`navette-wire`, which httpd uses too.

### The pool and the client, over a runner

The pool and the client are written once, in a functor over a small
`RUNNER` signature: a monad, a way to wait for a callback, a clock, a
way to let other tasks run, timers, background tasks, and TCP sockets.
gcloud's gRPC client has the same signature. Each driver gives its
runner: Eio, Lwt or Async. Tests give a runner with a virtual clock,
whose sockets are connected in memory to servers that are also state
machines (httpun's and h2's server connections). Every test is then
deterministic, including those about timeouts.

**The pool** keys connections by scheme, host and port, and by proxy
(see "Proxies" below). Each connection
has a capacity: one request at a time for HTTP/1.1, and the server's
`SETTINGS_MAX_CONCURRENT_STREAMS` for HTTP/2. A request takes a place on
a connection that has one, or waits in the host's queue, first come
first served. A new connection opens while the host is under its cap.

The protocol of a host is only known once its first connection has
finished its TLS handshake. Until then, the requests for that host wait
for it, instead of opening a connection each: if the server chooses
HTTP/2, they all go on that one connection.

An HTTP/2 connection whose server sends `GOAWAY` leaves the pool: its
requests in progress go on, it closes once they are done, and it no
longer counts against the cap, so a new connection can open at once. So
does a connection whose writes fail, while its reads go on, since the
server may have answered before it stopped reading; and one over
HTTP/1.1 whose response ended before its request's body, as the server
would take the rest for another request.

The pool reads from idle connections too, so it sees at once a
connection that the server closes. Idle connections close after a
while, before a load balancer drops them, and a second before the
server's own timeout when an HTTP/1.1 server gives one
(`Keep-Alive: timeout=N`): a request sent as the server closes may have
been performed, and cannot always be sent again. A request goes to the
connection used last, so that the others go idle and close when they
are not needed.

That race matters most for a request that may not be sent twice, such
as a POST without an idempotency key: once written, it cannot be sent
again. The caller says which requests those are (`idempotent`, by
default from the method). Such a request goes on an HTTP/1.1 connection
only if it was used in the last `non_idempotent_reuse` seconds (5), or
else on a new one; at the cap, an idle connection makes room. libcurl's
backend in openapi-gen gives each such request a new connection; reusing
a connection that just served a request is safe enough, and saves the
handshakes of a run of POSTs. The drivers measure that time with
`Mtime_clock.elapsed`, which on Linux and macOS goes on while the
machine is suspended: after a laptop wakes, a connection idle for hours
is seen as such, though `CLOCK_MONOTONIC` would count it as used a
moment ago. Over HTTP/2, a `GOAWAY` or a refused stream
says which requests the server did not process, so the rule does not
apply. A POST that waits for a new connection does not hold back the
requests behind it: the first waiting request that an open connection
can take gets it, and the order holds among the others.

A host that does not answer costs each request `connect_timeout` (20 s),
and a runner's retries as much again. With `fail_fast`, the requests
that come after a failed connection fail at once with `` `Connect `` and
its reason (a timeout too: their own time did not run out), for
that many seconds or until a connection to the host opens. It is off by
default, since a runner then spends its retries within that time: it
suits a runner that waits longer between them.

A connection that stays busy never goes idle, so it also retires after
`max_lifetime` (10 minutes, give or take 10%, so that connections do
not all retire at once): it leaves the pool as after a `GOAWAY`. The
pool then follows the server's changes, such as a new address for its
name.

**The client** sends a request on a place from the pool. Each wait has
its limit:

- `queue_timeout`, off by default, for the wait for a place, which never
  ends if an HTTP/2 server allows no stream; if the request is sent again,
  both waits together, without the time in between. The clock of a waiting
  request stops while a connection opens for it, so that each limit
  counts its own time;
- `connect_timeout` (20 s), for a new connection's TCP and TLS, and a
  proxy's tunnel. The event says which of them it was in;
- `response_timeout` (60 s), for the time without progress until the
  response's head: it starts again each time a piece of the request's
  body is written, so that a long upload is not cut, but one that the
  server stops reading is;
- `read_timeout` (60 s), for the time without a byte while the caller
  waits for the body's next chunk.

A language model may think for longer before it answers, and a stream of
events may stay quiet for longer, so a request may give its own limits,
as well as a limit from connection acquisition to the response headers
(`attempt_timeout`). From the start of the call, `headers_timeout` covers
the wait through the headers and `total_timeout` also covers reading the
body. It is not called a deadline, which is usually a date: one given in
place of a duration would be no limit, so 1e9 seconds or more is refused.
A session passes the time left in its budget as `headers_timeout` on each
attempt, so queueing and connecting count towards that budget. No argument
is called just `timeout`: it would not say what it covers, and the client
and the session once gave that name to different limits. The error says
what the request was doing when its time ran out (`` `Timeout phase ``),
not which limit passed: a `total_timeout` can pass in any phase.
openapi-gen's runners time requests themselves and turn off
`response_timeout` and `read_timeout`. An error says what happened and
whether the request left:

- nothing was written: the connection or TLS failed, or HTTP/2 refused
  the stream (`REFUSED_STREAM`, or a `GOAWAY` whose last stream is below
  it). The request can be sent again whatever its method;
- some was written: the connection closed, timed out, or broke the
  protocol.

When an error says that the request was not sent, the server will not
process it, even later. This needs care, because a request may end while
its bytes still wait for the socket:

- Over HTTP/1.1, the connection ends with the request and drops these
  bytes, so the request was not sent.
- Over HTTP/2, the connection continues. It must still send the
  request's `HEADERS` frame, because HPACK, the header compression, has
  already counted it in its state. So the error says that the request
  was sent, even if no byte of it had left yet. The exception is when
  the connection fails at the same time.

Two of those failures say little about the server, and the client sends
the request again at once, a single time, before it reports anything: a
refused stream, and a connection that had carried requests and closes,
or is reset, before any byte of the response. Servers close idle
connections, and one may do so just as a request goes: the request then
meets the closed socket, which resets the connection. The other idle
connections are likely closed too, so over HTTP/1.1 the second time goes
on a connection that has carried no request. A request that may not be
sent twice, and was written, is not sent again, nor one whose body is
streamed. A runner retries after this, with its own delays.

`test/test_random.ml` runs the client against servers drawn at random:
late answers, closed connections, silent servers, `GOAWAY`, refused or
hanging connects, with cancellations and timeouts on the client's side.
For each of a thousand seeds, it checks that every request ends, gets
its own response, is never said not sent when the server saw it, and is
never processed twice if it is a POST; that the cap holds; and that once
idle, the client has no connection or timer left. The sockets' writes
also wait for a while, or fail while their reads go on: a request said
not sent must not come out once they resume. Requests have streams for
bodies, some of which fail, and which must not be pulled once nothing
takes them. Responses are read by slices held for a while, which must
not change, whatever timer ends the body meanwhile. A few requests
switch protocols, and must get all that the server sent. Some of the
seeds draw their events around one connection, for the faults that take
several events in a row.

**Freeing the connection.** A response's body holds its connection,
or its HTTP/2 stream, until it has been read to its end or aborted.
`with_response` gives the response to a function, and frees the
connection when the function returns, raises or is cancelled. What has
already arrived of the body, up to 64 KiB, is dropped without waiting:
a body that ends there, such as that of a 204 or a HEAD, keeps its
connection, and any other is aborted, which closes an HTTP/1.1
connection or resets an HTTP/2 stream. A body given up before its reader
got the end, so or with `abort`, fails later reads with `` `Aborted ``:
an end there would pass for that of a whole body.
`send` returns the response
itself, and leaves its body to the caller. Requests that race, with
`Lwt.pick` or `Eio.Fiber.first`, need `with_response`: a response that
arrives as its request is cancelled may still be returned, and the race
drops it, with a body that nobody will read. `test/lwt` reproduces that
with two HTTP/2 responses that come in the same read. `request` reads the
whole body into a string, for the programs that need no more.

**Releasing an upload.** A request's stream may hold a file or a cursor.
The client calls its `release` function exactly once, as httpd does for a
response's: after the last piece, or as soon as the request ends without
it, whether it failed, was cancelled, was never sent, or got its response
first. A call to `next` may still be waiting then, and `release` can make
it return. An exception that `release` raises does not fail the request,
which may have succeeded: it goes to the client's `on_error`.
`test/test_random.ml` checks that each stream is released once,
no later than its request's end.

**Closing the client.** After `close`, a new request fails with
`` `Client_closed ``, which `is_retryable_unsent` does not count, although
the request was not sent: a retry would fail again. The requests made
before `close` go on, those in the queue included.

**What is sent.** A request goes out as the caller gives it, so that it
can be signed beforehand, as AWS's SigV4 signs the path, the query and
chosen headers. httpc sends the path and the query unchanged, without
normalizing `./`, `../` or percent-escapes, and drops only the fragment.
It keeps the headers' order, their case and their repetitions. It adds
only `Host` when the request has none, the body's length
(`Content-Length`, or `Transfer-Encoding: chunked` over HTTP/1.1 for a
stream of unknown length), and `Accept-Encoding: gzip` with
decompression. Over HTTP/2, names go in lowercase and the headers that
HTTP/2 forbids are left out. `test/test_wire.ml` checks the bytes and
the HTTP/2 headers that servers receive.

**Credentials over HTTP/2.** HPACK sends a header that it has sent
before as a reference to its table. An attacker who can add text to the
requests and see their size could then guess a secret a byte at a time,
as CRIME did with TLS compression. A header whose lowercase name
contains one of the strings of `sensitive_headers` (by default `auth`,
`cookie`, `key`, `token`, `secret`, `password`, `session` and
`signature`, which match `X-Api-Key` or `X-Shopify-Access-Token`) is
sent in full, as never indexed, so that intermediaries do not index it
either.

**Hostile servers.** A server may send data that never ends, or that
makes the client use more and more memory. The client limits these:

- **Headers over HTTP/1.1.** The connection does not give a response's
  headers to httpun until the empty line that ends them has arrived
  (CRLF only, as httpun reads lines). Headers larger than 256 KiB fail
  the request. Interim responses (`100 Continue`, `103 Early Hints`) are
  dropped, up to 16 of them, because httpun would take the first one for
  the response.
- **Headers over HTTP/2.** The fork of h2 drops interim responses.
  `H2_tap`, which reads the frames before h2 does, counts the bytes of
  each block of headers, `CONTINUATION` frames included. A block larger
  than 256 KiB fails the connection before h2 reads it. The limit also
  applies to the decoded headers, since a small block may repeat entries
  of HPACK's table many times.
- **Acknowledgements.** h2 queues an answer for each `PING` and
  `SETTINGS` frame. If more than 10,000 of them arrive before a write
  completes, the connection fails. Go has the same limit. A server that
  reads the answers may send as many frames as it likes.

Other endless data does not use memory: a body that never ends, or empty
`DATA` and `CONTINUATION` frames. The caller's timeout or cancellation
stops it.

If h2 or httpun raises an exception because of what the server sent, as
httpun does for a response that no request waits for, the connection
stops reading and leaves the pool. Its requests fail, except those whose
response is already complete.

`test/test_hostile.ml` runs the client against such servers: heads that
never end, bad lengths, floods of frames, frames h2 must refuse, TLS
handshakes that never end, bodies that stop, and valid responses damaged
at random. Each request must end with a response or an error, leaving no
connection or timer behind. It also checks what a client takes from a
server sending a body that nobody reads: over HTTP/1.1, one read, as
httpun stops asking for bytes; over HTTP/2, a stream's window, after
which h2 resets the stream of a server that sends beyond it.

`test/test_conformance.ml` is a corpus of HTTP/1.1 cases. Each one is a
request, the exact bytes that a server sends back, and the rule of
RFC 9112 (the syntax of messages) or RFC 9110 (their meaning) that it
checks: the status line, header fields, the length of the body
(Content-Length, Transfer-Encoding, the chunked coding), responses
without a body, interim responses, the reuse of connections, and the
bytes that httpc writes for each kind of request. A second request
follows the first, to show whether the connection is reused and still
works. The expected output says, for each case, whether httpc conforms,
whether the RFC leaves the choice open, or where httpc departs from it;
the comments say where curl behaves differently. Each case runs with the
server's bytes at once, one byte at a time, and cut in two at each place
(at sampled places for long responses), and all must give the same
trace.

A timeout closes an HTTP/1.1 connection, but over HTTP/2 it resets only
the request's stream: the connection carries other requests. If its
server is gone, though, the connection would take every request until
TCP gives up. So after a timeout, or a cancellation before the response
(how openapi-gen's runners time requests out), the client sends a PING,
unless something has come from the server since the request went. Go's
client does the same.

The connection then takes no request until the answer; requests wait for
it as they wait for a connection that opens. But a cancellation is
routine, for gRPC among others, and each would cost the next requests a
round trip, or more when the PING's answer comes behind a long response.
So this begins only once the server has left the request without a byte
for a second, and any byte ends it. The price: the requests sent within
that second to a server that is gone fail with the connection, where they
would have waited and gone to a new one. The PING goes, and the wait
begins, before the request's place is freed.

gRPC's servers close a connection that sends a fourth PING without a
`HEADERS` or `DATA` frame from them in between, so the client stops at
three, idle PINGs included. When a silent second would call for another,
the connection leaves the pool instead: its requests go on, and the next
ones open a new one. Idle PINGs go past three only if the configuration
asks for as many without any cancellation.

A `GOAWAY` counts as an answer. Without one within `ping_timeout` (5 s),
the connection fails with its requests, and the next requests go to a new
one. A body whose read times out sends a PING too, if nothing has come
from the server for as long as the read waited. A body given up sends none: that is routine, after a redirect for
instance, and the next request's timeout catches a server that is gone.

Long streams, such as gRPC's, may have no timeout at all. For them,
`http2_busy_ping` sends PINGs while a connection has requests in
progress, as gcloud's `keepalive.ml` and gRPC's keepalive do: once
nothing has come from the server for that many seconds, the connection
gets a PING, and fails with its requests without an answer within
`ping_timeout`. These go through the same code as the PINGs after a
timeout, so a connection has one PING at a time waiting for its answer,
and takes no new request until then. Unlike those, they are also sent to
a connection that has left the pool, after a `GOAWAY` or past its
lifetime, since its streams go on; a `GOAWAY` then counts as an answer
only when it comes after the PING. The time counts only while a request
waits for the server: for its response, for more of a body that the
caller reads, or for room to send its own. The server of a caller that
reads slowly is silent because the stream's window is full, or because
it has sent everything. One timer per busy connection checks when the
last bytes came, rather than a timer set again at each read. It is off
by default, where gcloud's is on: servers punish frequent PINGs
(grpc-go's close a connection with `GOAWAY` `ENHANCE_YOUR_CALM`,
"too_many_pings", when it keeps sending them more often than every 5
minutes while the server sends nothing), and a request with a timeout,
or cancelled, gets a PING after it anyway. Values under 10 seconds are
taken as 10, as grpc-go's clients do; gcloud has no floor.

**Events.** `stats` counts what happens to the connections; `on_event`
tells it as it happens, for logs, metrics and checks, as gcloud's channels
do. Each connection has a number and ends with one `` `Connect_failed ``,
`` `Connect_timeout `` or `` `Closed ``, however it ends, and nothing comes after: the random test
checks that. The function is called from inside the client, in the middle
of its changes, rather than from a task of its own, which would tell things
late and out of step with the requests' results; so it must not use the
client, but to read its counters. `connection_list` also gives the
connections that have left the pool, which `connections` does not count.

**Windows.** `http2_stream_window` is how much of a response's body a
server may send before the program reads it: more is faster far from the
server, less takes less memory when many bodies are read slowly. It is at
least 65535, HTTP/2's default, which a server uses until it reads the
client's settings. The connection's window is the largest there is, and not
configurable: a few bodies that nobody reads would fill a smaller one, and
hold back every other response of the connection.

**Data before an error.** Over HTTP/2, what the server sent goes on
arriving while the caller does something else, up to the stream's window.
If the stream is then reset, or the connection lost, the caller gets that
data first, and the error after it: a gRPC server may send messages, then
end the call with a reset. The request keeps its place on the connection
until the caller has read to the error, or gives the body up, as for a
response that came in full, but the rest of its own body is not sent. A
`GOAWAY` that says the request was not processed fails it at once.

A reset has a reason of its own, `` `Reset ``, with HTTP/2's code, since
callers act on it: gRPC gives CANCEL and ENHANCE_YOUR_CALM statuses of
their own. `` `Failed `` is for the connection. h2 reports both in the same
way, so `H2_tap` notes the code of a reset before h2 reads the frame.
REFUSED_STREAM stays `` `Refused ``, as the server did not process the
request.

**Trailers.** A response's trailers, the fields that come after its
body, are given once the body has ended (`Body.trailers`), over both
protocols. Over HTTP/1.1, they are the trailer section of a chunked
body: httpun reads it with its header parser, so that a trailer field
follows the rules of a header field (obs-fold unfolded, a bare CR or LF
or a NUL an error), within 64 KiB, and gives it once the body has ended
(`Body.Reader.trailers`, from our fork of httpun). h2 hands the trailers
over as soon as their HEADERS frame is read, which may be before the
caller has read the body's last bytes, so the connection keeps them
until the body's end. A body aborted, or failed, has none. Trailers are
checked as headers are. h2 refuses pseudo-headers, upper-case names, and
names or values with bytes that a field may not hold (RFC 9113 §8.1 and
§8.2.1); httpc checks them again as it checks headers, which also
refuses a `Content-Length` that is not a number; the frame tap caps
their block on the wire, and their decoded size is capped too, at the
same 256 KiB as a head. A malformed block of trailers fails the body;
over HTTP/1.1, the connection closes too, as it does after malformed
headers. A client says that it takes trailers with `TE: trailers`, which
gRPC asks for: that is the only `TE` that HTTP/2 allows, and the only
one that httpc passes on over HTTP/2; over HTTP/1.1, a request's `TE`
goes as the caller gives it.

**Decompression** is asked for in the configuration (`decompress`), or
for one request (`send ~decompress`). The request then has
`Accept-Encoding: gzip`, and a response whose only coding is `gzip` (or
`x-gzip`, which RFC 9110 asks to take as `gzip`) is decompressed as the
caller reads its body. httpc does as Go's client does, rather than
libcurl:

- it asks for gzip only. `deflate` means zlib's format, but some servers
  send raw deflate data under that name;
- it does not ask when the request has its own `Accept-Encoding`: the
  caller then wants the body as the server encoded it. Nor for HEAD,
  whose headers describe a body that is not there, nor for a `Range`,
  which a server may apply to the compressed body;
- a decompressed response loses its `Content-Encoding` and
  `Content-Length`, which no longer describe its body. libcurl keeps
  them;
- a response with other codings comes as it is, headers and all: `br`,
  which was not asked for, or `gzip, gzip`. libcurl decodes the codings
  it knows, stacked or not, and fails on the others, such as `foo`.

The body may hold several gzip members, one after the other, as RFC 1952
allows and as Go's client and gzip(1) accept. Bytes after them that do
not start a member, a member that the end of the body cuts short, and a
CRC-32 or a length that does not match, fail the body (`` `Decompression
``), as other bytes after a member do with Go's client (gzip(1) ignores
them with a warning). libcurl 8.20 fails on a second member, and takes a
member whose trailer is cut short. A decompressed body fails with ``
`Too_large `` past `max_decompressed` bytes, 64 MiB by default: deflate
can compress a run of bytes about a thousand times, so a megabyte of
gzip can make a gigabyte. `Body.to_string ~max` puts the same kind of
limit on any body, such as an error's body that a runner keeps.

The decoder takes the body's chunks as they come, with an output buffer
of 16 KiB and a window of 32 KiB. It reads the headers and trailers of
members itself, and gives the deflate data to zlib, through camlzip,
whose `Zlib.inflate` takes raw deflate data but not gzip's framing. zlib
reads no byte past the end of the deflate data, and says how many it
used, so the trailer starts where it stopped. camlzip reads and writes
`bytes`, not bigstrings: each chunk is copied in, 16 KiB at a time, and
each output is copied out, which costs little next to inflating. When
zlib fills the output buffer, it may hold more output back: the decoder
asks for it before asking for more input. httpc used `decompress`, in
OCaml, before; zlib decodes JSON in a fifth of its instructions.
`test/test_gunzip.ml` checks that the decoder's output does not depend
on how its input is cut.

### Two kinds of TLS

TLS is either ocaml-tls, inside the connection, or the runner's own,
such as OpenSSL. ocaml-ssl, the binding to OpenSSL, reads and writes a
file descriptor itself: it has no memory buffers that a connection
without I/O could feed. So with OpenSSL, the runner secures the socket
(`start_tls`), tells which protocol ALPN chose, and the
connection sees plain HTTP. The client chooses when it is made
(`create ~tls`): `Ocaml_tls` with an authenticator, or `Runner_tls`.
Each driver has its default, ocaml-tls with the system's CA
certificates, or OpenSSL for the `-ssl` drivers. The system's
certificates are read at the first connection that needs them
(`Ocaml_tls_deferred`): a program that only speaks http, to an emulator
in a container without a CA store, must not fail for want of one. The
store is ca-certs's, which reads `SSL_CERT_FILE` but not `SSL_CERT_DIR`;
the drivers add the directories of `SSL_CERT_DIR` (`Httpc.Ca`), as
OpenSSL reads them. TLS is not in the
configuration record, so that `{ default_config with ... }`, the way to
change one setting, is right with every driver.

With OpenSSL, the caller can provide the context. It is used as it is,
but every connection checks, after the handshake, that the server gave a
certificate and that OpenSSL's verification of it passed, the chain and
the host's name or address: OpenSSL verifies and keeps the result even
when the context does not ask it to fail the handshake. A context made
without CA certificates, or without `Ssl.set_verify`, thus refuses every
server. `configure` gives such a context httpc's settings.

ocaml-tls keeps TLS inside the tests on a virtual clock. OpenSSL is
there for its speed and its maturity. A driver's OpenSSL support is a
package of its own, so that a program that does not want OpenSSL does
not depend on it.

Both ask the same of a server, whatever the system's configuration:
OpenSSL's security level 2, which refuses RSA keys under 2048 bits and
SHA-1 signatures, set on the contexts the drivers make, and with
ocaml-tls, a check of the chain's RSA keys after the authenticator's.
Neither does finite-field Diffie-Hellman before TLS 1.3: the server
chooses the group, and badssl.com showed ocaml-tls taking one of 1024
bits, and both taking one with a small subgroup. ECDHE does the same
job with named curves. `test/eio-ssl` tries servers that both must
refuse; `checks/badssl` tries badssl.com's, by hand.

`bench/run.sh` measures both from `Httpc_eio`, against lighttpd on the
same machine, with TLS 1.3, AES-128-GCM and X25519 on both sides. On
2026-12-15, with OCaml 5.4.0, tls 2.1.5, mirage-crypto 2.4.1, ocaml-ssl
0.8.1 over OpenSSL 4.0.3, and lighttpd 1.4.85, on an Intel i7-1165G7,
one run gave:

| | ocaml-tls | OpenSSL |
|---|---|---|
| download, HTTP/1.1 | 241 MiB/s | 668 MiB/s |
| download, HTTP/2 | 284 MiB/s | 482 MiB/s |
| new connections, HTTP/1.1 | 405 /s | 1 102 /s |
| new connections, HTTP/2 | 318 /s | 606 /s |
| small requests, one by one, HTTP/1.1 | 26 100 /s | 25 800 /s |
| small requests, one by one, HTTP/2 | 20 200 /s | 19 100 /s |
| small requests, 50 at once, HTTP/1.1 | 38 400 /s | 26 400 /s |
| small requests, 50 at once, HTTP/2 | 30 000 /s | 30 600 /s |

OpenSSL moves bytes 1.7 to 2.8 times as fast, and opens connections 1.9
to 2.7 times as fast. For small requests, TLS is not what costs: the
rates are about the same, except 50 at once over HTTP/1.1, where
ocaml-tls was faster. Most API calls are small requests on a reused
connection, so ocaml-tls stays the default, and OpenSSL is for large
transfers and for programs that open many connections.

With ocaml-tls, a client resumes its TLS 1.3 sessions: the server gives
tickets on each connection, and the next connection to the same host
offers one, so that the server skips its certificate and the client its
checks. Each ticket is offered once, as RFC 8446 asks, and not after its
lifetime. The bench's last row, one client opening 500 connections one
after the other, measures it. On a busy machine, where OpenSSL's rows,
which do not resume, varied by up to a third from one run to the next,
two runs gave 2.0 and 3.8 times as many connections a second as without
resumption over HTTP/1.1, and 1.4 and 1.6 times over HTTP/2.

With OpenSSL, the drivers do not resume sessions yet: the functions that
it takes (`Ssl.set_session_callback`, `Ssl.set_session`) are merged in
ocaml-ssl but not released. The branch `openssl-unreleased` has the
code, which worked as follows. Each connection gives its new sessions as
they come: with TLS 1.3, one for each ticket the server sends, and a
server may send several. A new connection to the same host and port
offers the newest one that OpenSSL still deems resumable (it no longer
does once its connection ended badly). A TLS 1.3 session is offered
once, as with ocaml-tls; a TLS 1.2 session, which a resumption does not
replace, is kept for the next connection. lighttpd gives two tickets
after a full handshake and none after a resumption, so in the bench two
connections out of three resume. OpenSSL's full handshake is already
cheap, and on the busy machine the gain was within the noise.

The first measures found something else: HTTP/2 lost about 40 ms at a
time, for at most 1 200 small requests and 20 new connections a second.
Nagle's algorithm held a write back until the server acknowledged the
one before, which servers delay. `Httpc_eio` now sets `TCP_NODELAY` on
every connection, as libcurl does.

### Proxies

httpc reads its proxies from the environment by default, as libcurl
does, which the SDKs use otherwise: a program that works behind a proxy
with libcurl keeps working when its SDK moves to httpc. The
configuration may also turn proxies off (`No_proxy`), or give one
(`Proxy`), with its own list of hosts to reach directly; the
environment is then not read. The environment is read once, when the
client is created.

The rules are those of libcurl 8.20.0, as its sources give them:
`detect_proxy` and `create_conn_helper_init_proxy` in `lib/url.c`,
`Curl_check_noproxy` in `lib/noproxy.c`, `curl_getenv` in
`lib/getenv.c`, and the manual pages of `CURLOPT_PROXY` and
`CURLOPT_NOPROXY`:

- an http URL goes through `http_proxy`, in lowercase only: in a CGI
  program, `HTTP_PROXY` may come from the `Proxy` header of the request
  being served ("httpoxy"). An https URL goes through `https_proxy`,
  else `HTTPS_PROXY`. Both fall back on `all_proxy`, else `ALL_PROXY`;
- an empty variable counts as unset;
- `no_proxy`, else `NO_PROXY`, lists the hosts to reach directly. It is
  checked first: a host in it goes directly even when the proxy's URL is
  not valid. Its entries are separated by commas, with blanks around
  them or not; `*` alone matches every host. A name matches itself and
  the names that end with it after a dot, in any case, a dot at either
  end of the entry aside: `example.com` and `.example.com` both match
  `www.example.com`. An IPv4 or IPv6 address, without brackets, matches
  the same address, or with a number of bits a range (`10.0.0.0/8`,
  since curl 7.86); `/0` stands for the address alone. Names never match
  addresses, nor addresses names. Entries have no port. A blank followed
  by anything but a comma ends the list;
- the proxy's URL is `[scheme://][user[:password]@]host[:port]`, where
  the scheme is http (when there is none), https, socks5 or socks5h,
  with 1080 as the port by default, 443 for https
  (`CURL_DEFAULT_HTTPS_PROXY_PORT`); the user and the password are
  percent-decoded.

httpc departs from libcurl here:

- it supports http://, https://, socks5:// and socks5h:// proxies:
  libcurl also speaks SOCKS 4 (socks4://, socks4a://, and socks://,
  which is SOCKS 4 for libcurl). httpc fails the requests that would go
  through one, as libcurl fails the schemes it does not know;
- a proxy's URL without a scheme is an http:// one. libcurl guesses the
  scheme from the name, such as ftp:// for a name that starts with
  `ftp.`, and then refuses it;
- with a proxy of its own, httpc does not read `NO_PROXY`; libcurl does,
  unless `CURLOPT_NOPROXY` is set;
- the credentials go as `Proxy-Authorization: Basic`, without waiting
  for a 407; libcurl has other schemes when asked
  (`CURLOPT_PROXYAUTH`), and GSSAPI for SOCKS5;
- a SOCKS5 proxy that chooses user and password authentication when the
  URL gives none fails the request; libcurl sends an empty user and
  password. A SOCKS5 user or password longer than 255 bytes, which RFC
  1929 cannot carry, is an error when the URL is read, and a password
  without a user too;
- libcurl adds `Proxy-Connection: Keep-Alive` to its CONNECT request,
  and its `User-Agent` when it has one; httpc sends `Host` and the
  credentials only.

An http request goes to the proxy in absolute form (`GET
http://example.com/path HTTP/1.1`, RFC 9112 §3.2.2), with its `Host`
header. The pool keys these connections by the proxy and its
credentials, whatever the request's host, and the proxy's connections
count against `max_connections` as a host's do. An https request goes
through a tunnel: the client sends `CONNECT example.com:443` with a
`Host` header (RFC 9110 §9.3.6, RFC 9112 §3.2.3), and once the proxy
answers with a 2xx, starts TLS with the host on the same socket, ALPN
included, so that HTTP/2 works through the tunnel. Tunnels are keyed by
host, as direct connections are, and by proxy. A status other than 2xx
fails the request as a failure to connect, not sent, with the status in
the message; the answer's body is not read, and the connection closes.
Bytes after the head of a 2xx, before the client has started its TLS
handshake, are an error: they cannot come from the host. Without TLS,
they do, as an HTTP/2 server may send its settings first. The answer's
head has the same limit as a response's, 256 KiB, and the connect
timeout covers the tunnel. The proxy's credentials go with each request
in absolute form, or with the CONNECT request, never through a tunnel;
the host's `Authorization` never goes on the CONNECT request. Error
messages name the proxy by its host and port, without the credentials.

The CONNECT exchange takes place in the client, before the connection's
loops start: nothing else reads or writes the socket meanwhile, and the
TLS handshake, ocaml-tls's in the connection or the runner's, starts on
the socket right after. The client writes and reads it with the runner's
`write` and `read`, and the module `Proxy`, which does no I/O, makes the
request and reads the answer: the tests on the virtual runner cover it,
against proxies that refuse, close, stall or send too much. The runner's
TLS thus starts on a socket that is already connected: the `RUNNER`
signature has `start_tls`, where it had `connect_tls`, which made the
TCP connection too. Happy eyeballs applies to the proxy's addresses.
The client also holds the socket during the runner's handshake, and
closes it at the connect timeout: a handshake that stalls no longer
keeps its socket open, as it did with Eio and Lwt.

**https:// proxies.** The client speaks TLS to the proxy first, then as
to an http:// proxy inside it: http requests in absolute form, and
CONNECT for https, whose TLS with the host runs inside the proxy's. The
proxy's certificate is checked as a server's, with the same
authenticator or CA certificates, for the proxy's name. ALPN offers
`http/1.1` only: CONNECT over HTTP/2 (RFC 9113 §8.5) would carry tunnels
as streams of one connection, which h2 does not do for a client. The
client's certificate does not go to the proxy, which is not the host it
was meant for; nor do the host's TLS tickets, and the proxy's sessions
are not resumed. libcurl has options of their own for the proxy's TLS
(`CURLOPT_PROXY_SSLCERT` and the like); httpc has none.

With ocaml-tls, the client runs the proxy's handshake, and the CONNECT
exchange over it, with `Tls.Engine` on the socket, before the loops
start, as for CONNECT without TLS. It then hands the TLS state to the
connection (`Connection.set_proxy_tls`), which puts it under everything
it writes and reads: the encrypted records for the host, or plain HTTP.
The connection's single writer thus sends the records of both TLS states
in the order they were made, those that answer the proxy's (a key
update, say) included, without a lock; the proxy's close_notify follows
the connection's own, after its shutdown, through the runner's
`write_last`. A layer around the socket, in the client, would have
needed a lock around its writes, as the reading loop may have to answer
the proxy. A failure of the proxy's TLS once the loops run fails the
connection, with a message that starts with "TLS to the proxy".

With OpenSSL (`Runner_tls`), the runner's `start_tls` runs the proxy's
TLS, on the proxy's name, and then http requests, and tunnels without
TLS (for a ws:// WebSocket), work as with an http:// proxy. TLS with the
host inside it would need OpenSSL to run over the first SSL object
instead of a socket, with a BIO of memory or of its own, which ocaml-ssl
does not expose: eio-ssl and lwt_ssl embed a file descriptor
(`Ssl.embed_socket`). So an https URL through an https:// proxy fails
with `Runner_tls` (`` `Connect ``, not sent, before any connection), and
says to use ocaml-tls. A socket pair, with a task that moves the bytes
between its far end and the proxy's TLS, would work around it, at the
cost of a copy and a task for each connection.

**SOCKS5 proxies** (RFC 1928). Every request, http or https, goes
through a tunnel to its host, keyed by the host and by proxy as
CONNECT's tunnels are; then TLS with the host for https, as for a direct
connection, with either TLS. The exchange is a state machine in `Proxy`,
without I/O, that the client drives before the loops start, as CONNECT:
the client offers no authentication, and also a user and a password (RFC
1929) when the URL gives them, and takes the proxy's choice; another
choice fails. With socks5h://, the host goes to the proxy as a name, or
as an address if it is one; with socks5://, the client resolves the name
with the runner's `resolve`, and gives the proxy the first address, IPv6
before IPv4, as libcurl does; there is no racing of addresses through a
proxy. A reply other than success fails the request, with the reply's
code and its meaning in RFC 1928; so do an answer that is not SOCKS5, an
address of unknown type, and bytes after an answer, which the proxy may
not send before the client's next message. Each answer is decided from
its first bytes when they show a failure, and once whole otherwise, so
that the outcome does not depend on how the bytes come (the tests cut
each answer at every byte, and `fuzz/fuzz_proxy.ml` fuzzes it). A name
longer than 255 bytes, which SOCKS5 cannot carry, fails before any
connection.

The pool keys the proxy by its kind too (`Proxy.t`'s `key`: the scheme,
the host, the port and the credentials), so that connections through two
proxies at the same address, or through a proxy and directly, are never
shared.

### Client certificates

A server may ask the client for a certificate: TLS client
authentication, or mutual TLS. The client is given one when it is made
(`create ~certificate`), a chain and its private key, as libcurl's
`CURLOPT_SSLCERT` and `CURLOPT_SSLKEY` do. `certificate_of_files` reads
them from PEM files, and `certificate_of_pem` from strings; both check,
as ocaml-tls does, that the key is the certificate's, so that a wrong
pair fails when the client is configured, not at its first request.
Their messages never quote the key. With ocaml-tls, the connection gives
the certificate to `Tls.Config.client`, which checks it again: one that
it refuses, in a record made by hand, fails the requests (`` `Connect
``, not sent) before any connection. An earlier version had a bug here:
if ocaml-tls refused the configuration, the connection was opened
without TLS.

With OpenSSL, the certificate goes into the driver's context: the
OpenSSL drivers' `context` takes one, and `create` makes its context at
once with the client's, so that OpenSSL's refusal comes from `create`. A
context that the caller provides can hold what httpc's record cannot,
such as an encrypted key, with `Ssl.set_password_callback` and
`Ssl.use_certificate` (libcurl's `CURLOPT_KEYPASSWD`). Since httpc
cannot see that context's certificate, `create` refuses to be given both
a context and a certificate. Async's driver has no OpenSSL yet; with
ocaml-tls, all drivers take the certificate.

The certificate belongs to the client, not to a host or a request. The
pool belongs to the client too, as do the TLS sessions it resumes
(ocaml-tls's tickets, OpenSSL's sessions), so a connection, or a
session, made with one certificate never serves a request meant for
another, or for none. A certificate goes to every server that asks for
one, and tells it who the client is: a certificate meant for one service
thus needs a client of its own, as with reqwest, whose builder takes one
identity for each client. libcurl sets a certificate on each handle, and
its pool compares the TLS settings of a connection, the certificate
included, before it reuses it (`match_ssl_primary_config` in
`lib/vtls/vtls.c`).

A server refuses a certificate, or the lack of one, with an alert. With
TLS 1.2, the client's handshake ends with the server's Finished, which
comes after the server has checked the certificate: the alert fails the
handshake, and the request fails as with any failure to connect. With
TLS 1.3, the client's side ends first, with its certificate and its
Finished, and the server checks them after the client has seen the
handshake end. Over HTTP/2, the connection waits for the server's
SETTINGS before it takes a request, and the alert comes first. Over
HTTP/1.1, the request goes at once, and the alert comes in place of the
response. The server did not process it, since a TLS 1.3 server takes no
data before the client's Finished. So a fatal alert about the handshake
(RFC 8446 §6.2: `bad_certificate`, `unknown_ca`, `certificate_required`
and the like), before any data from the server, fails the requests as a
failure to connect: `` `Connect ``, not sent, counted among
`connect_failures`. With ocaml-tls, the connection sees the alert, and
names those that ocaml-tls 2.1.5 calls unknown, such as `unknown_ca` and
`certificate_required`. With OpenSSL, the driver's reads raise
`Handshake_refused`, from OpenSSL's reason for the error (the alert's
number plus 1000) and the protocol's version. A server that closes the
connection at once, without reading the request, makes TCP reset it, and
the client may read the reset rather than the alert: the request then
fails with `` `Failed ``, sent, which is true of its bytes, but says
less. Against an OpenSSL server that did so on loopback, OpenSSL's
client read the reset each time, and ocaml-tls's the alert.

`test/test_client_cert.ml` runs these cases on the virtual runner, with
a server that wants a certificate from its own CA and gets the right
one, none or another CA's, over HTTP/1.1 and HTTP/2, TLS 1.3 and 1.2,
and with the alert held until the request has come, and a chain with an
intermediate CA; then certificates that cannot be used, and checks that
no message quotes the key. The Eio tests run them on real sockets with
ocaml-tls and with OpenSSL, against a server behind ocaml-tls, and both
against a server behind OpenSSL, whose alerts differ; the Lwt tests with
OpenSSL against ocaml-tls.

### Drivers

There is a package per concurrency library, `navette-eio`, `navette-lwt`
and `navette-async`, whose library `httpc` gives a runner: sockets,
timers, DNS. Their library `httpd` gives the server's driver, which
shares the sockets and TLS with httpc. `navette-eio-ssl` and
`navette-lwt-ssl` add OpenSSL, through eio-ssl and lwt_ssl. `Httpc_eio`
makes its runner with a functor over a TLS, which `Httpc_eio_ssl`
applies to eio-ssl, and `Httpc_lwt` the same, for lwt_ssl. `Httpc_async`
has the same functor, but no `navette-async-ssl` applies it yet:
async_ssl does not build with OpenSSL 4. eio-ssl's release needs Eio
before 1.4, so httpc pins its development version until the next
release. `Httpc_lwt` works with OCaml 4.14, and ignores `SIGPIPE`, which
Eio ignores itself: a write to a connection that the server closed must
fail, not kill the program. `Httpc_async` works with OCaml 4.14 too,
with Async v0.16, and with v0.17 on OCaml 5; Async's scheduler handles
`SIGPIPE` itself. JavaScript keeps `fetch`, which openapi-gen's JS
backend already uses.

Async cannot cancel a deferred, where Lwt cancels a promise and Eio a
fiber. `Httpc_async.with_interrupt` takes the place of cancellation: it
runs a function with an interrupt, a deferred, in its execution context,
and the runner's waits started there, those of `with_response`, `send`
and a body's reads among them, register with it. Once the interrupt is
determined, the wait in progress is undone, as a cancelled one is with
Lwt, and the result is `` `Interrupted ``. httpd's runner has the same
waits (`navette-async.interrupt`), for `with_timeout`. Background tasks and
timers run outside that context, since they serve other requests too. Async's
sockets are IPv4 only (`Socket.Type.tcp`), so the runner makes its own, over
`Fd`, for both families; Async resolves names with `getaddrinfo` in a thread.

A caller's function, such as a handler or a body's `next`, may fail with
a cancellation that is not its task's: it waited for a promise, or a
fiber, that something else cancelled. In a background task, which nobody
cancels, that is a failure as any other, for `on_error` or the request's
error, and the runner's `catch_all` gives it to its handler. Let
through, it would end the program with Lwt, by
`Lwt.async_exception_hook`, and the whole switch with Eio. Eio can tell
the two apart (`Fiber.check` fails only if the fiber itself is
cancelled), so there `catch` does the same. Lwt cannot, so `catch` lets
`Lwt.Canceled` through, for the callers' promises, and `catch_all`
nothing. With Async, both are the same: a wait that `with_interrupt`
stops never ends, so no handler sees the interrupt.

eio-ssl waits for the socket's descriptor, then has OpenSSL read or
write it by its number. If the connection closed meanwhile, that number
could be another file's, whose bytes OpenSSL would take. So `Httpc_eio`
and `Httpd_eio` hold the descriptor (`Eio_unix.Fd.use`) during a TLS's
reads, writes and handshake: closing shuts the socket down, which wakes
them, and the descriptor closes after the last. `Lwt_unix` and Async's
`Fd` wake what waits for a descriptor when it closes.

The drivers resolve a host and connect to its addresses as RFC 8305 asks
("happy eyeballs"), with `Happy_eyeballs` in httpc, written once over
the runner's primitives and tested on the virtual clock. The IPv6 and
the IPv4 addresses are asked for apart, with `getaddrinfo` for one
family each, in a thread: Eio's own `getaddrinfo` asks for both at once.
With Eio, the thread is one of httpc's: a wait for one of Eio's cannot be
cancelled, and a name server that does not answer would hold back the end
of the switch. Each domain has 32 at most, which end once no name waits
for one, as a domain ends only after its threads; an IP address needs none.
An IPv4 address mapped to IPv6 in the answer for IPv6, as macOS gives for
a host without IPv6, is left out: the other query gives it.
The attempts start with the IPv6 answer, or with the IPv4 one if the
IPv6 one has not come 50 ms later; an answer that comes later joins the
addresses not tried yet, ahead of them. The addresses alternate between
IPv6 and IPv4; a new attempt starts every 250 ms, or at once when one
fails, and the first connection wins. An IPv6 address that does not
answer thus costs a quarter of a second, not the connect timeout, and a
slow answer for one family does not hold up the other. One difference
with the RFC: IPv6 goes first, whatever the system's preference
(`gai.conf`), which the two queries apart no longer give. The opam
package happy-eyeballs does the same, but its versions since 2.0 are
under the AGPL, which would bind the programs that use httpc.

By default, http URLs only work for local addresses, that is, loopback
and link-local ones (`config.cleartext`). This way, a URL written
`http://` by mistake does not send an API key unencrypted over the
network, while a cloud's metadata server
(`http://metadata.google.internal`, 169.254.169.254), local servers and
test servers stay reachable. The driver checks the addresses it
resolved, so that a name cannot get around it, and leaves the others
out. Through a proxy, the proxy must be local too, and the host, which
the proxy resolves, local by its name: `localhost`, or a local address;
https requests go through any proxy, in a tunnel. SOCKS5 follows the
same rule, but for socks5://, whose host the client resolves: the
address it gives the proxy must be local, as a direct connection's. An
https:// proxy need not be local, since the bytes go to it encrypted;
the host still must be, by its name, as the proxy sends the request on
in the clear. libcurl, Go and reqwest allow cleartext anywhere by
default (reqwest has an `https_only` option); Android and iOS refuse it
unless the application allows it. `Cleartext_anywhere` gives libcurl's
behaviour, and `No_cleartext` refuses every http URL.

RFC 10095 (BCP 249) asks the same of the clients of HTTP APIs: with
credentials, https only, unless the caller says otherwise by something
else than the URL. httpc departs from it in three ways:

- local addresses are allowed without being asked for, for the reasons
  above;
- a password in the URL of an http:// or SOCKS5 proxy must go to it in
  the clear, even for an https request. httpc refuses to send it, unless
  the proxy is local. But many companies have such proxies, which libcurl
  accepts: a setting of its own, `cleartext_proxy_password`, allows
  them, so that nobody has to allow http URLs everywhere for that;
- httpc reads neither HSTS headers nor HTTPS DNS records. HSTS needs a
  storage that outlives the program, and `getaddrinfo` does not give the
  HTTPS records. Both would turn http URLs into https ones, or refuse
  them, and the default already refuses those that leave the local
  network.

A TCP connection may end without TLS's closing message, and anyone on
the path can end it so. A body with a length or chunks shows that it is
cut, but one that lasts until the connection's end does not: that
response fails. The other requests take it for the usual end, since many
servers close idle connections so, and a request on one of them is still
retried. ocaml-tls lets httpc see the two apart; eio-ssl gives the same
end for both, so `Httpc_eio_ssl` asks OpenSSL again, and reports a cut
(`Input_cut`).

A server's `listen` ends when its socket is no longer a listening one
(`EBADF`, `EINVAL`, `ENOTSOCK`). Any other error of `accept` may pass:
no descriptor left (`EMFILE`), no memory, or a network error of the new
connection, which Linux reports there. It goes to `on_error`, and the
loop goes on 50 ms later, so that an error that stays does not keep the
processor busy. A connection that its client gave up before `accept` is
skipped at once, without a word.

`shutdown_write` ends a socket's output and leaves its input open. With
OpenSSL, it sends the whole of close_notify first, for a second at most
if the peer reads nothing, and then TCP's end.

### The server

httpd is built as httpc is. `Httpd.Connection`, private, is a connection
without I/O, with the same two loops as httpc's: TLS from `Tls.Engine`,
then httpun's or h2's server connection. Over TLS, ALPN chooses the
protocol. Without TLS, the first bytes do: `PRI * HTTP/2.0`, the text
that starts every HTTP/2 connection, means HTTP/2, and anything else
means HTTP/1.1. `Httpd.Server.Make` runs it over a runner, whose
signature, `Navette_wire.Runner.S`, httpc's `RUNNER` includes: httpd
needs no way to connect, since the driver accepts the connections.

A handler gets the request's head, and its body as a reader; it returns
a response whose body is a string or a stream. The server asks the
stream for its next piece once the last one is written to the socket,
so a client that does not read stops the handler. A stream also has a
`release`, which the server calls once, however the stream ends: at its
end, on a failure, when the client leaves, or when its body is not sent,
as for HEAD. A handler closes there the file or the cursor that the
stream reads; compression closes its encoder there, and the router's
`conditional`, which turns a 200 into a 304, calls it. The other way, a
handler that does not read leaves the client stopped by HTTP/1.1's
socket buffers, or by HTTP/2's windows, 1 MiB for each stream and 4 MiB
for the connection by default: the tests measure both, through pipes in
memory with buffers of 64 KiB.

`push_stream` turns this around: a function pushes the pieces, in a task
of its own. It is a `Stream` whose `next` waits for the function's next
piece, so compression and the rest see nothing new. As the server only
asks for a piece once the one before is written, that is when the
function's write returns; if the server calls `release` first, the write
fails, and the program knows that the event was not sent. The task needs
the server's scope, as do the timers of `Io`. A handler exists before its
server does, so the scope comes with the request, in its context, under a
key that only httpd has.

The connection's window limits the memory that unread bodies can use, to
4 MiB for each connection. With only the limit of each stream, 100
streams could use 100 MiB.

The cost is that unread bodies can fill the window while another handler
waits to read its own. The server does not end their requests just for
that: a handler may answer after a while without reading a small body,
and ending the request would lose its response. The server ends some of
them only when all of these are true:

- a read has waited for `read_timeout`;
- these bodies have not been read for as long;
- the free part of the window is smaller than a stream's window.

It starts with the largest body, and ends only as many requests as it
takes to free that much. The read then waits again. A request ended this
way gets a 500 if its handler has not answered yet, and loses its
response otherwise.

There is one more condition on the free part, because of h2. h2 lets the
client send more once handlers have read half of the window, up to 1
MiB, and when a stream ends, for the bytes that its body still held. So
the free part must be at least that large too. Otherwise, the reader
would read what comes, and the window would never open again.

The clients of the random test respect the connection's window, which
the test makes as small as 64 KiB.

An exception of a handler, or of a response's stream, goes to the
server's `on_error` with the request. By default it is written to the
standard error, since the client's 500 says nothing of it, with the path
but not the query, which may hold secrets. A client that leaves is not an
error there: a hostile one could fill the log. For the same reason, what
the server turns away itself (a malformed request, a TLS handshake that
fails) goes to another function, `on_refused`, which does nothing by
default.

If the response cannot start, because one of its headers is not valid for
instance, the client gets a 500, as if the handler had failed. Once it
has started, it can only be cut short.

A handler that waits before it answers learns with `watch_client` that
the client has left. It is told apart whether the request has ended or
the client's side has, since a client that ends its side may still want
the response, and only the program knows how much an answer costs. The
server reads ahead over HTTP/1.1 to see this, but not past a body that
nobody has read, nor past the next request. Without a `watch_client`, it
starts after 0.1 second: such a read finds nothing most of the time, and
its two system calls add up when a handler only waits for a small file.

`on_response` is told what became of each response, once. A response has
gone when it is complete, the client's windows hold none of it back, and
the writer has nothing left to write. Its count of bytes is of those that
the system took, as no more is known. The server looks when the writer is
idle, so that nothing is counted for each write. A response's own `on_sent`
is called with it: a program that logs its own values has them there, while
`on_response` only has the request.

A request carries a `Context`, values under typed keys, so that a
middleware can tell the handler what it found, such as the user. A header
in its place could be the client's own. The program can also make
requests (`S.request`) and their bodies (`Body.of_stream`), to test a
handler without a server, or for a middleware that decodes a body.

Each runtime's package holds the server's driver next to the client's:
`navette-eio.httpd` (`Httpd_eio`), `navette-lwt.httpd` and
`navette-async.httpd`, and OpenSSL in the `-ssl` packages. A driver
listens, accepts, and gives each socket to the server. `drain` stops
accepting and lets the requests in progress end: over HTTP/2, a GOAWAY
refuses new streams; over HTTP/1.1, the responses not started yet say
`Connection: close`. `close` ends everything at once.

A client may leave in the middle of a request, and neither codec tells
the handler in every case. h2 closes a stream that the client resets
without ending a read of its body in progress, so the server reads
HTTP/2's frames as httpc does (`Navette_wire.H2_tap`), and on a
RST_STREAM, ends the reads of the requests whose stream h2 has closed.
httpun does not end the read of a body that the client's end of the
input cuts short, so the server ends it once the input has ended. And
once the client has ended its side and has every response, the server
closes the connection, which httpun would otherwise keep open, waiting
for the rest of a body that nobody reads.

A client that ends its side may be done sending, or gone, and the server
cannot tell which short of writing to it. A response that goes on
writing finds out, but one whose stream waits for its next piece, as one
of server-sent events does between two events, would keep the
connection, and its place among `max_connections`, until the next event,
hours later perhaps. So once the client's side has ended, a stream that
gives nothing for a second (from the end, or from the server's asking
for the piece if the end came first) ends the request as if the client
had left: the server stops waiting for it, calls its `release`, and
closes the connection. The stream's `next` is called in a task of its
own, so that its wait can end without it. Go's server goes further: the
end of the client's side cancels the request's context at once. The
second lets a stream that gives its pieces as it reads them, such as a
file's, still reach a client that only ended its side. Over HTTP/2, the
server always reads; over HTTP/1.1, it reads during a response for this,
once the request's body has ended, and stops at the first byte of the
next request, which waits in its buffer. A client that vanishes without
a word, such as a laptop put to sleep, sends no end: a stream that may
stay quiet should send something every few seconds, so that a write
tells.

A server faces clients that it does not trust, so each phase has a limit
(`config`): the TLS handshake and a request's head, the wait for the
next request, each read of a request's body, each write. With OpenSSL,
the driver does the handshake, and tells the server when it started, so
that the handshake and the first head share their time. These limits are
for each step: a client that reads a few bytes now and then keeps a
response going for long, unless `min_data_rate` sets a least speed, and
`server.mli` says what is left to a proxy in front, or to the handler.
Only the time spent waiting for the client counts, against an allowance
that never goes over the timeout, so that a fast start does not pay for
hours of trickle. A large response is written 64 KiB at a time, so that
`write_timeout` is not for the whole of it. Over HTTP/2, token buckets
bound the resets (`max_resets`) and the control frames that a connection
may send, as in the "rapid reset" and flood attacks; a client that goes
over gets a GOAWAY with ENHANCE_YOUR_CALM, and is disconnected.

The server takes at most `max_connections` connections at once. A
driver holds the next one, already accepted, until there is room, and the
others wait in the system's queue: a client
that waits a little is better off than one that is turned away.
Meanwhile, the server closes the oldest connection that waits for a
request. It is only done when another connection wants the place, and
spares those that have waited for less than a second: under load, those
that have just been let in would go first otherwise, before their
request is read. The handshakes of OpenSSL, which the drivers do, count
too, and can be stopped in the same way.

The limit is that of a `Pool`, which several servers can share: a program
with a certificate for each port has a server for each, but one table of
file descriptors. The pool is outside of the functor, so that servers of
different drivers can have the same. It knows of each connection only
since when it is unused, and how to close it.

`on_connection` runs before a connection waits for its place, so that an
address with too many connections does not hold up the others, and
before the TLS handshake, which costs the server more than it does the
client.

Over HTTP/1.1, a head that is too large never reaches httpun. It gets a
small request in its place, whose response is the 414 or the 431: httpun
then writes it after the responses that come before, and closes the
connection as it does after any other.

`set_config` replaces the configuration, but each connection keeps the
one it started with, except for `max_connections`: the timers of a
connection are in queues that rely on equal durations.

The server also limits the work and the memory that a client can cost:

- **Handlers.** When a stream is reset, h2 accepts a new one in its
  place, but the handler of the first still runs. So the server runs at
  most `max_concurrent_streams` handlers at once for a connection, and
  the other requests wait for one to end. A client can also cause a
  reset without sending `RST_STREAM`, with an invalid frame (the
  "MadeYouReset" attack). These resets count in the same limit as the
  client's own.
- **Resets that are not the client's fault.** When a handler answers 413
  without reading an upload, the server resets the stream, and `DATA`
  frames that were on their way arrive after that. h2 remembers the last
  1024 streams that it reset while the client could still send, and how
  much their window allowed. `DATA` within that amount is only given
  back to the connection's window. `DATA` past it, or on a stream that
  the client never opened, counts against the client.
- **Headers.** A small block of HPACK can stand for megabytes of
  headers. The decoder has a limit, which the server announces to the
  client. Past it, the request gets a 431 response. The block is still
  decoded to its end, to keep HPACK's table correct.
- **Output.** While a write waits, the server stops reading once 256 KiB
  of output are waiting behind it. If the client keeps its window shut,
  the response must make progress within `write_timeout`.

All the streams of a connection share one timer for their time limits.
Limits of the same kind have the same duration, so a queue keeps them in
order.

httpun reads one request at a time (`stop_between_requests`), so that
the server sees each head before httpun does, even one that comes in the
same bytes as the end of a body, and applies the limits on its size and
its time. The bytes of the next request wait in the server's buffer.

Over HTTP/2, a request whose `Host` is not its `:authority` gets a 400
response: a proxy may have let it in by the one, and the handler would
read the other. httpun and h2 refuse only what would break the framing
(CR, LF, NUL), so the server checks the rest of RFC 9112 §3 and RFC 9113
§8.3.1: a method that is a token, a target in one of the four forms, in
visible ASCII and without a fragment, a `Host` without a user, a path or
a query. A handler may then build a log line, a redirect or a request to
a backend from these strings. The absolute form, which a client sends to
a proxy, reaches the handler as its path and query, with the URL's host
as `Host`: the target's host wins (RFC 9112 §3.2.2), and a check of
`Host` would otherwise pass for a request about another host.

A socket closed with bytes not read, or before those on their way,
resets the connection, and the client may lose the end of the response.
So when the client may still be sending, the server only ends its output
(`shutdown_write`), and drops what comes until the client closes, for a
limited time: after a response that comes before the end of the
request's body, after a 400, and at the end of an HTTP/2 connection,
where WINDOW_UPDATE frames are always on their way.

`test/httpd/test_httpd_limits.ml` has each of these cases, and
`test_httpd_random.ml` runs clients and handlers drawn at random, as
`test/test_random.ml` does for httpc: what a handler reads is what the
client sent, a response is whole or visibly cut, and in the end, nothing
is left, neither a connection nor a timer.

The rest follows the client's side: `Expect: 100-continue` answered once
the handler reads the body, trailers both ways, a connection handed over
after `101 Switching Protocols` (`upgrade`), on which `navette-ws`
builds WebSockets for both sides, and responses compressed on request
(`compress`), with gzip, deflate, or an encoder of another package, such
as `navette-zstd`'s. `navette-httpd-router` is the server's counterpart of the
session: routes with parameters, middleware, and helpers for requests
and responses, over any driver. A path's literal segments are compared
once decoded, so that `/%61dmin` does not get around the middleware of
`/admin`, and a scope's middleware is applied once, when the routes are
compiled, so that it can keep a state, such as a rate limiter's. A path
under a scope that no route takes is not found through the scope's
middleware: a scope with authentication then guards its whole prefix,
and does not tell a client without credentials which of its paths exist;
a rate limiter or a logger sees those requests too.

The middleware `require_https` answers 403 to every request that did not
come over TLS, with or without credentials (RFC 10095 §2.4). The router
cannot know every header or parameter that holds a credential, and one
answer for all reveals nothing about those it was sent. `basic_auth` and
`bearer_auth` include it: a 401 in the clear would ask the client for
its password in the clear. A server behind a proxy that ends TLS sees
only unencrypted requests, and so refuses them all until the program
says how to tell them apart: a mistake there shows at the first request,
while an exposed password does not show. For the same reason, cookies
are `Secure` unless the program says otherwise. They are `HttpOnly` too:
a script injected in a page cannot then steal a session.

That is a setting of the server, `config.tls_proxy`, not of each
middleware, so that every handler reads the same answer in the request's
`https`. The proxy either takes only https, or gives the client's scheme
in a header. httpd reads no such header by default: without a proxy to
set it, a client could write it. When the header has several values, as
with a proxy that adds its own to the client's, all must be `https`.

`navette-ws` checks the `Origin` of a handshake: by default, a page may
open a WebSocket only to its own host. A browser lets any page open one
to any server, with the user's cookies, so a server that did not check
would talk to any site as its user.

`navette-ws` keeps time where the protocol says when to give up: once a
side has sent its Close frame, the peer has `close_timeout` (5 s) to
answer with its own, after which the connection closes (RFC 6455
§7.1.1). The Close frame gets as long to be written, since it may wait
behind a socket that the peer no longer reads, and `close` then returns
whether or not the write that waits is ever woken. Pings, which tell a
peer that has gone from one that is quiet, are off by default: only
`receive` sees the Pong, so the keep-alive drops a connection only if a
read has waited since its Ping. How long to wait for a message is the
program's choice. A server's handler that ends without closing closes
with 1000, or 1011 if it raised, so that the client sees a close, not a
dropped connection. The timers come from the upgraded connection
(`Upgraded.timer`, `spawn` and `with_timeout`), in the client's or the
server's scope.

### The session

`navette-httpc-session` is a functor over the client of any driver:

```ocaml
module Session = Httpc_session.Make (Httpc_eio)
```

A program writes that line once. The drivers do not depend on the
session, and stay small. Its choices:

- **Connections are always freed.** `request`, `with_response` and `send`
  are those of httpc: the whole response, a function that reads it, or
  the response itself. The first two release every body: those of the
  redirects, which the session drops, and the last, whatever happens.
- **A status is not an error.** A 404 is a response like another.
- **Relative URLs** join `base_url`, with `Url.resolve`, and `query`
  goes after the URL's own with `Query.append`. An absolute URL goes as
  it is, but without the session's credentials if it leads to another
  origin than `base_url`: such a URL often comes from a response, a
  `Link` to the next page for instance.
- **Redirects** follow `Redirect.next`, and the session also drops the
  headers of its own credentials across origins. A body that is a
  stream cannot be sent again, so a redirect that would need it fails.
- **Retries** cover only what is safe without knowing the API: a request
  that was not sent, or that an HTTP/2 server refused, whatever its
  method, and a 429 or 503 for an idempotent one, after the wait that
  `Retry-After` asks for, or a backoff, as long as the wait fits the
  request's time. A stream is never sent twice.
- **Cookies**, with a jar: stored from each response, redirects
  included, and sent with each request.
- **Bodies**: a string with its content type, a form, JSON encoded by
  the caller, a multipart body, or a stream. A multipart body with large
  parts can be a stream too, `Multipart_stream`: its parts are sent one
  after the other, and each is released as soon as it ends. It has a
  length if they all do. A part that is not as long as it says fails the
  request, rather than send a body whose parts are cut elsewhere.
- **A cache, if asked for**, and only to revalidate. A 2xx with an
  `ETag` or a `Last-Modified` is stored; the next `request` for the
  same URL sends `If-None-Match` or `If-Modified-Since`, and a 304 gives
  the stored response, with the kit's `Conditional` for the rules. The
  server is always asked, so the cache never gives a stale response:
  what it saves is a body that has not changed, and, with an API that
  does not count a 304 against its rate limit, as GitHub's, the quota.
  Serving a response as fresh, by `max-age`, would need the whole of
  RFC 9111 (ages, `Vary`, invalidation), and its mistakes are stale
  data. The key holds the URL and a digest of the request's headers,
  credentials and the jar's cookies included, so that two users never
  share an entry. What a `prepare` hook adds cannot be in the key, since
  a signature changes at each attempt, nor can the token of a
  `` `Bearer_provider ``, which is only asked for later; with either, only
  a response with an `ETag` is kept. An `ETag` names one representation, and a
  server compares it; `If-Modified-Since` only asks whether something changed
  since a date, and another user's version, as old, would pass. A response that
  came after a redirect, or after a retry once a response has changed the
  cookies, is not kept, as it may be another user's than the key's; one that
  says `Vary: *` is not either. The validators go only with the request that the
  key describes: followed through a redirect, they could bring a 304 for another
  page. A hook that changes the method, URL or Host also bypasses the cache. If
  a validator was supplied, the session runs the hook again without it, keeping
  signatures valid. Only `request` uses the cache: a cached response has no
  connection behind its body, which `with_response` and `send` give as a
  `C.Body.t`. The store is an immutable map in an `Atomic`, as the cookie jar
  is, and sessions may share it across domains.

### Signed requests

httpc and its layers support signers, and provide none. A signer, such
as AWS's SigV4, belongs with the SDK that needs it, the Smithy runtime
for AWS for instance. A signer needs two things from httpc: a place to
sign, and a request that is then sent exactly as it was signed.

SigV4 has the strictest requirements, so it guided the design. It signs
a canonical form of the request: the method, the path, the query, some
headers and the hash of the body. The server rebuilds that form from the
bytes it receives. If any signed byte changes before the request is
sent, the signature is not valid. This happens if the path is
normalized, the query re-encoded, or a header trimmed. So the signer
runs last, on the request exactly as it will be sent, and nothing after
it touches what it signed.

httpc sends a request as it is given, and lists the few headers that it
adds or replaces (the section "What is sent" of `Client`'s
documentation); the tests check the bytes on the wire, over HTTP/1.1 and
HTTP/2. A path keeps its `./`, `//` and `%2F`, which an S3 key may hold.
(curl, by contrast, squashes `/./` and `/../` unless
`CURLOPT_PATH_AS_IS` is set, which the runners' curl backend must then
do.) `navette-kit` gives a signer the same reading of a URL as httpc's,
since `Url` is httpc's parser, and `Pct.unreserved`, which is SigV4's
`UriEncode`, with `Query.decode` to put a query in its canonical form.
Nothing in it knows a signature algorithm, and it stays free of crypto.

A signature holds the time and the host, and expires. Signing is
therefore a step of each attempt, not of the request: after a redirect,
for the new host; on each retry, with the current time; when
credentials are refreshed, which needs I/O. So the session takes
`prepare : request -> request C.io`, applied last before each attempt,
after the redirect and retry decisions, on the request in its final
form. By then the base URL is joined, the query appended, the default
headers, credentials and cookies merged, and the body encoded, with its
`Content-Type`. The session also sets `Host` and, when it is known,
`Content-Length`, to the values httpc would send, so that the signer
sees every header that goes out but `Accept-Encoding`. A stream reaches
the hook as a stream, which a signer may wrap, as AWS's `aws-chunked`
framing does.

A token that expires needs less than a signer: `` `Bearer_provider `` is a
function that returns it. The session decides where the token goes, by the
rule of its other credentials, so the function cannot send it to another
origin, as a `prepare` hook that forgets to check `trusted` would.

An SDK with a loop of its own, openapi-gen's runner or a Smithy runtime,
signs the same way in its loop, without the session.

The tests have a SigV4 signer of their own, never installed, with
SHA-256 and HMAC from digestif, which ocaml-tls already depends on. It
is checked first against the worked example of AWS's documentation, its
canonical request, string to sign and signature, so that it is not code
that only agrees with itself. AWS's full suite of test cases would make
it a better reference. Then requests go
through the session and httpc to a verifier in an httpd handler, which
rebuilds the canonical request from the bytes it received, over both
protocols: paths with `./`, `%2F` and `//`, queries out of order,
duplicate headers, explicit ports, a redirect to another host and a
retry, each signed again, and a stream framed as `aws-chunked`.

### openapi-gen's runner

openapi-gen gets one more runner, next to those on libcurl and cohttp,
which an SDK opts into. It lives in openapi-gen, in the package
openapi-navette: httpc does not depend on it. It is written once, over
`Client.S`, so that `Openapi_navette.Make_driver (Httpc_lwt)` is a
runner for Lwt, and the same functor gives one for Eio, for Async, or
for the virtual runner in its tests. A request that httpc did not send
is sent again whatever its method. On the fault-injection checks that
every runner of openapi-gen passes, it has the outcomes of the others.
It replaced the three backends, one per runner, that the first glue
was. It is on openapi-gen's `httpc` branch, until httpc is released.

httpc will become the runners' default only after enough testing:
h2spec, a corpus of HTTP/1.1 conformance cases, fuzzing of the parsers,
and long runs of the SDKs' checks, compared with libcurl.

The runners' redirect rules, their reading of `Retry-After` and HTTP
dates, and their reading of `Link` for pagination are `navette-kit`'s,
on openapi-gen's `httpc` branch, under the runners' own names. The
runners still build each request themselves, header by header, and
openapi-navette calls httpc directly, never the session. Before
the move, a test compared the runners' old functions with the kit's on
some forty thousand inputs, and the runners' tests then showed what
changed: the runners no longer follow a redirect from https to http,
nor one to a `Location` that is empty or not a valid URL. Where the
two disagreed otherwise, the kit was the stricter or the more correct,
but for decimal seconds in `Retry-After`, which the kit now reads too,
and a 301 or 302 after a POST, which the runners kept as it was, and
which the kit now keeps too.

## Prior art

- **libcurl**, which the runners use today, sets the bar: its pool,
  its reuse of connections and its HTTP/2 multiplexing.
- **Piaf**, by the author of httpun and h2, is a client for Eio over
  the same two libraries, with TLS through OpenSSL. httpc also runs on
  Lwt and Async, uses ocaml-tls, and keeps its connections free of I/O,
  so that its tests run on a virtual clock.
- **gcloud's gRPC client** gives the shape of the connection without
  I/O, of the runner, and of the virtual runner.
- **dev/notes/http-transport.md** in openapi-gen, a survey written
  before the libcurl worker was built. httpc departs from it where the
  runners already decide: redirects, and the policy of each cloud.
