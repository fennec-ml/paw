# How paw works

For whoever wants to change it. What it does for a program is in [the documentation](index.mld) and in the interfaces.

## The parts

Each folder of `lib` stands on those before it.

| | |
|---|---|
| `path` | What a path says. Everybody who goes by a path goes by the one form that this gives it. |
| `setting` `secret` | What the environment says; keys, tokens, and what is compared without telling how much of it was right. |
| `http` | Requests, answers and what is in them. Nothing here waits, except where a body is read. |
| `socket` | What the system tells of sockets, and what is to be sent to them. |
| `conn` | `Conn.t`: a request with what has become of its answer. |
| `pipeline` `routing` | Paws, routes, endpoints, hosts. |
| `middleware` | The paws that come with it, each in a file of its own. |
| `ws` | Websockets, for both sides. |
| `server` | From a socket to a request, and from an answer to a socket. |
| `http2` | The same for HTTP/2. |
| `tls` | Certificates: read, ordered, renewed, chosen. |
| `client` | Calls to others. |
| `crypto` | AES-GCM and SHA-256 with the instructions of ARM, a library of its own, since TLS needs it, too. Not seen from outside. |

`vendor/tls` is the library [tls](https://github.com/mirleft/ocaml-tls) with a few changes. [Its README](../vendor/tls/README.md) says which, why, and how to take a newer version. Nothing of it is in an
interface of paw, so nobody outside depends on it.

## The way of a request

`Paw.serve` looks at the endpoints and settings, `Server` opens the sockets and starts a domain for each core, and in each of them an `Acceptor` takes connections. A connection
stays with its domain, so it is given to the one that has the fewest. `Connection` finds
out what a connection is: whether there is a header of a proxy before it, whether it is TLS, and whether it speaks HTTP/2, which the client says in the handshake or with its first
bytes.

`Http1` or `Http2` reads the head of a request. `Dispatch` has all that is the same for both: it finds the endpoints for the host, says how much of a body the route takes, runs the
paws, and makes an answer out of whatever goes wrong. `Answer` runs what is to be done before sending, and gives a finished answer or a stream to the protocol. `Responder` makes the
`ETag`, compresses, and adds the headers that every answer has.

With HTTP/1 a connection has one fiber while a request is read and answered, and none while the next one is waited for: it is a step then, which the `Poller` calls when something has come, or when nothing has
come for too long. With HTTP/2 one fiber reads frames, one writes, one looks at the time, and each request has one of its own.

## Sockets

`Poller` asks kqueue or epoll itself, once in each domain, and tells the fibers. Eio would ask the system for each socket that is waited for, and each time that it looks costs as much as a whole request. All
else, such as files, timers and connections to others, is Eio's.

Before the poller sleeps it goes on looking for up to 25 microseconds, since a client that asks for one thing after the other has its next request here sooner than a sleeper wakes up. After the first five it lets
all other fibers have their turn. Where looking was in vain it is done less and less, and a server at rest uses no processor at all.

A socket is told of once for each change, so the poller remembers whether there is still something to read, and whether something can be written. Time limits are counted in ticks by one fiber for
all sockets of a domain.

An answer is written into a buffer that the domain lends, and a long text is sent from where it is. `Tls_flow` does the same for TLS: the library makes the records, and this sends them.

## What must stay true

**The connection changes.** `Conn.t` looks like a value and is changed by each paw. It belongs to one fiber. When several endpoints are for one host, each gets a new one, so that one which did not
answer has left no trace.

**Hosts count in development as in production.** The common port answers a host that no endpoint has with a 404, also when there is only one endpoint, so that tenants, wildcards and a forgotten host can be
tried out with `curl -H "Host: …"`. The ports behind it are for the browser, which says `localhost`.

**A path has one form.** `Path.plain` makes it when the request is made, and routes, rules and files see nothing else. A slash that was escaped stays `%2F` in it, and only `segment`
decodes that. A new way to compare paths would be a way around somebody's guard.

**A guard is asked before the handler, whoever answers.** `use_matched` puts it into the connection, and routes, pages and files ask it through `Conn.enter`. If a paw answers without that, `check_answer`
keeps the answer back and asks the guard then.

**Routes cost nothing for being many.** Those without parameters are in a hash table. The others are in a tree by the names in the path. Among several that fit, one without parameters wins, and then the one that
was declared first; the test compares that with trying all of them.

**The head of a request is read by C.** `http_parse_stubs.c` finds where its parts begin and end and writes the places into an array. It allocates nothing and reads nothing beyond the length it was given. It takes only
what RFC 9112 allows, to the letter: a proxy in front that reads something else in it would see other requests than we do.

**Nobody holds a place by being slow.** A head has to be there within a time, a body has to go on at a certain pace, and an answer has to be taken. `Patience` sets a timer only when somebody really has to be waited for: one for
each request would cost more than all else, so what is there already is read without any.

**After a cancelled read nothing is sent over TLS.** The library takes the connection for broken then. So whoever is late is told before the read is cancelled, or by another fiber.

**An answer that breaks off is seen to break off.** The connection ends without the last piece, or the stream is reset, and no client takes half of a file for all of it.

**The end is quiet.** `Drain` counts requests. On a signal nobody new is let in, those that wait for a next request are closed, and those that have begun have their time.

## HTTP/2

It is written for a server, so there is no push, and priorities are passed over, as RFC 9113 allows. A client can ask for an endless number of things with little effort, and these are the limits:

| | |
|---|---|
| requests at a time | 128, and those that were cancelled count until their handlers have ended |
| of a body, before somebody has read it | 1 MB for a stream, 4 MB for the connection |
| bodies that are read as a whole | 32 MB for the connection |
| headers of a request | 64 KB in at most 33 frames |
| frames that ask for nothing | a thousand in ten seconds |

A websocket over HTTP/2 is refused with `HTTP_1_1_REQUIRED`, and browsers then open a connection of HTTP/1.1 for it.

## Left out on purpose

- The header `Forwarded` (RFC 7239): proxies write `X-Forwarded-For`, and to believe two of them is a way to lie.
- Proxies for the client, HTTP/3, and websockets over HTTP/2.
- To pass on the answer of another server while it comes, with whatever status it has: that is the work of a proxy. The client reads such an answer piece by piece, and
  `send_chunked` sends it where the status is known.
- HTML, JSON and databases. The one reader of JSON here is for the authority of certificates, so that no package has to come along for it.

## Tests

`dune runtest` runs all of them, with [hunt](https://github.com/fennec-ml/hunt). Those of a function stand right below it, in `lib`. They are not in what is installed.
In `test` is what takes more than one module:

| | |
|---|---|
| `test/connections` | Requests over a connection, with and without TLS, sockets in memory, and a clock on which hours pass at once. |
| `test/sockets` | A real server and real connections, also slow ones, broken ones, and ones that mean harm. |
| `test/certificates` | An authority of our own that orders, checks and refuses. `with_pebble.ml` orders from [Pebble](https://github.com/letsencrypt/pebble), when somebody starts both by hand. |
| `test/paths` | One path in all the ways to write it, asked of a server for everybody who goes by a path. |
| `test/doc` | Every example in the documentation is compiled. |
| `test/installed.sh` | The first program of the README, built outside with the package as it is installed. Only CI runs it. |
