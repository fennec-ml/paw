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

## Results

Measured in December 2026 on an Apple M5, which has ten cores.

**On Linux**, in a container (Debian 13, arm64), the server on one core and `wrk` on another, the middle one of five rounds that took turns: requests per second, and the microseconds of processor that
the server takes for one.

| HTTP | one client | 2 clients | 32 clients | 256 clients | page of 14 KB, 32 | 16 at once, 32 |
|---|--:|--:|--:|--:|--:|--:|
| paw | 71 000, 14.1 | 159 000, 6.8 | 322 000, 3.4 | 389 000, 2.6 | 235 000, 4.8 | 1 256 000, 0.9 |
| Go | 39 000, 12.2 | 87 000, 7.8 | 184 000, 6.0 | 188 000, 5.5 | 130 000, 8.5 | 247 000, 4.5 |
| Node.js | 30 000, 23.5 | 90 000, 11.9 | 94 000, 11.4 | 93 000, 10.9 | 79 000, 13.9 | 148 000, 7.5 |

| HTTPS | one client | 2 clients | 32 clients | 256 clients | page of 14 KB, 32 | 16 at once, 32 |
|---|--:|--:|--:|--:|--:|--:|
| paw | 68 000, 14.9 | 142 000, 7.0 | 280 000, 3.9 | 252 000, 4.0 | 137 000, 8.1 | 1 009 000, 1.1 |
| Go | 38 000, 13.8 | 74 000, 11.1 | 199 000, 5.6 | 155 000, 6.4 | 92 000, 11.9 | 198 000, 5.1 |
| Node.js | 28 000, 25.8 | 74 000, 14.9 | 94 000, 11.7 | 72 000, 14.1 | 54 000, 19.3 | 124 000, 8.4 |

With more cores for the server, 128 clients on six other cores, the middle one of three rounds that took turns:

| | HTTP, 1 core | 2 cores | 4 cores | HTTPS, 1 core | 2 cores | 4 cores |
|---|--:|--:|--:|--:|--:|--:|
| paw | 284 000 | 454 000 | 665 000 | 237 000 | 337 000 | 521 000 |
| Go | 161 000 | 227 000 | 240 000 | 138 000 | 193 000 | 212 000 |

**On macOS**, shortly before the last changes, all ten cores, 256 clients on the same ones, the middle one of five rounds that took turns:

| | HTTP | cores busy | HTTPS | cores busy |
|---|--:|--:|--:|--:|
| Rust | 190 000 | 4.3 | | |
| paw | 187 000 | 4.9 | 179 000 | 4.9 |
| Go | 181 000 | 5.7 | 166 000 | 5.3 |

- The machine did other things meanwhile, for all of them alike. On a quiet one paw gave 994 000 on four cores, and Go 272 000.
- With one client paw takes a little more of the processor than Go for each request, since it looks for the next one for a moment before it sleeps. That is why there are nearly twice as many.
- When client and server are on the same core paw is ahead by a fifth or more, too.
- macOS takes no more than about 190 000 small packets per second, whoever sends them, so the last table says more with the cores that are busy.
- Encryption uses instructions of the processor: on ARM those of paw, on x86 those of `mirage-crypto`. **Nothing here was measured on x86.**
- Rust was not measured on Linux, and Elixir not since paw got faster.
