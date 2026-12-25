# Beside other servers

Five servers that do the same, each as somebody would write it in its language, and on all cores:

| | |
|---|---|
| Go | `net/http` |
| Rust | `actix-web` |
| Elixir | `Plug` on `Bandit` |
| Node.js | `Fastify`, with one process for each core |
| paw | `Paw.serve` |

They answer `/plaintext` with `Hello, World!`, `/json` with a fixed piece of JSON, and `/user/:id` with the id. None of them has a log. Paw makes an `ETag` for each answer besides, as it does by
itself.

```sh
bash run.sh                             # all of them, with wrk and a small program in Go for HTTP/2
SECONDS_EACH=2 bash run.sh paw go       # these two, and quickly
```

The first time, this gets the packages of the others from crates.io, npm and hex. `BUILD=no` takes what is built already and asks nobody.

## Results

Requests per second on an Apple M5 with ten cores, in December 2026, each measured for two seconds:

| | plaintext | json | as a browser asks | 16 at once on a connection | HTTP/2, 100 at once |
|---|--:|--:|--:|--:|--:|
| Rust | 117 000 | 140 000 | 133 000 | 1 745 000 | 905 000 |
| paw | 102 000 | 112 000 | 112 000 | 963 000 | 938 000 |
| Go | 122 000 | 123 000 | 113 000 | 311 000 | 201 000 |
| Node.js | 110 000 | 123 000 | 116 000 | 293 000 | |
| Elixir | 108 000 | 108 000 | 86 000 | 180 000 | 98 000 |

The load runs on the same ten cores, and other programs did, too. From one round to the next a number changes by a tenth, and sometimes by more.

- In the first three columns each request is a packet of its own there and back, and the system needs most of the time for that. So all are close to each other. Paw is a
  little behind Go there: Eio waits for sockets with `poll` on macOS, which costs more the more connections there are.
- With many requests in one packet what a server does by itself counts. Paw does three times as many as Go, and with HTTP/2 four times. Rust does nearly twice as many as paw with
  HTTP/1, and as many with HTTP/2.
- Nothing here was measured on Linux, where Eio uses `io_uring`.
