# Beside other servers

Five servers that do the same, each as somebody would write it in its language, and on all cores:

| | |
|---|---|
| Go | `net/http` |
| Rust | `actix-web` |
| Elixir | `Plug` on `Bandit` |
| Node.js | `Fastify`, with one process for each core |
| paw | `Paw.serve` |

They answer `/plaintext` with `Hello, World!`, `/json` with a fixed piece of JSON, `/page` with a page of 14 KB, and `/user/:id` with the id. None of them has a log. Paw makes an `ETag` for each answer besides, as it does by
itself.

```sh
bash run.sh                             # all of them, with wrk and a small program in Go for HTTP/2
SECONDS_EACH=2 bash run.sh paw go       # these two, and quickly
CORES=1 bash run.sh                     # each on one core
HTTPS=yes bash run.sh paw go node       # those that speak it by themselves
```

The first time, this gets the packages of the others from crates.io, npm and hex. `BUILD=no` takes what is built already and asks nobody.

`idle.js` opens connections, asks once on each, and says what memory the server needs for them (on Linux): `node idle.js PORT PID 9000`.

## Results

Measured in December 2026 in a container with Linux (Debian 13, arm64) on an Apple M5, which has ten cores. Each server is on cores of its own and `wrk` on others, the servers take turns, and the number is the
middle one of the rounds. The machine did other things meanwhile, for all of them alike, so compare within a table and not between two.

**One core, HTTP**, nine rounds: requests per second, and the microseconds of processor that the server takes for one.

| | one client | 2 clients | 32 clients | 256 clients | page of 14 KB, 32 | 16 at once, 32 |
|---|--:|--:|--:|--:|--:|--:|
| paw | 75 000, 13.9 | 182 000, 5.9 | 389 000, 2.8 | 466 000, 2.3 | 256 000, 4.3 | 1 344 000, 0.8 |
| Rust | 50 000, 8.1 | 81 000, 5.0 | 458 000, 2.4 | 548 000, 2.0 | 353 000, 3.2 | 1 585 000, 0.7 |
| Go | 36 000, 12.6 | 80 000, 7.5 | 235 000, 4.6 | 227 000, 4.4 | 143 000, 7.7 | 270 000, 4.1 |
| Node.js | 30 000, 23.9 | 113 000, 9.7 | 113 000, 9.5 | 110 000, 9.2 | 84 000, 13.1 | 152 000, 7.3 |

**More cores, HTTP**, 128 clients on six other cores, seven rounds:

| | 1 core | 2 cores | 4 cores |
|---|--:|--:|--:|
| paw | 386 000 | 613 000 | 884 000 |
| Rust | 465 000 | 716 000 | 1 096 000 |
| Go | 215 000 | 291 000 | 276 000 |

**One core, HTTPS**, five rounds, while the machine had more to do. The Rust server has no HTTPS here.

| | one client | 2 clients | 32 clients | 256 clients | page of 14 KB, 32 | 16 at once, 32 |
|---|--:|--:|--:|--:|--:|--:|
| paw | 68 000, 14.9 | 142 000, 7.0 | 280 000, 3.9 | 252 000, 4.0 | 137 000, 8.1 | 1 009 000, 1.1 |
| Go | 38 000, 13.8 | 74 000, 11.1 | 199 000, 5.6 | 155 000, 6.4 | 92 000, 11.9 | 198 000, 5.1 |
| Node.js | 28 000, 25.8 | 74 000, 14.9 | 94 000, 11.7 | 72 000, 14.1 | 54 000, 19.3 | 124 000, 8.4 |

**At rest**, with 9,000 open connections of which each has asked once:

| | memory before | with them | for each |
|---|--:|--:|--:|
| paw | 14 MB | 99 MB | 9.6 KB |
| Rust | 8 MB | 175 MB | 19.1 KB |
| Go | 6 MB | 176 MB | 19.3 KB |
| Node.js | 66 MB | 139 to 146 MB | 8.3 to 9.1 KB |

- With one client paw takes a little more of the processor for each request than Go, since it looks for the next one for a moment before it sleeps. That is why there are twice as many. When client and server
  are on the same core paw is ahead of Go by a fifth or more, too.
- macOS takes no more than about 190 000 small packets per second, whoever sends them, so there all fast servers look alike.
- Encryption uses instructions of the processor: on ARM those of paw, on x86 those of `mirage-crypto`. **Nothing here was measured on x86.**
- Elixir was not measured since paw got faster.
