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

**On Linux**, in a container (Debian 13, arm64), the server on one core and `wrk` on another, three seconds each: requests per second, and the microseconds of processor that the server takes for one.

| HTTP | one client | 32 clients | 256 clients | page of 14 KB, 32 | 16 at once, 32 |
|---|--:|--:|--:|--:|--:|
| paw | 36 000, 10.7 | 379 000, 2.7 | 436 000, 2.3 | 246 000, 4.2 | 1 316 000, 0.8 |
| Go | 36 000, 11.9 | 222 000, 4.7 | 206 000, 4.9 | 137 000, 7.5 | 258 000, 4.0 |
| Node.js | 31 000, 19.3 | 141 000, 7.3 | 125 000, 8.0 | 97 000, 10.7 | 204 000, 5.1 |

| HTTPS | one client | 32 clients | 256 clients | page of 14 KB, 32 | 16 at once, 32 |
|---|--:|--:|--:|--:|--:|
| paw | 33 000, 12.0 | 273 000, 3.8 | 261 000, 3.8 | 130 000, 7.9 | 955 000, 1.1 |
| Go | 35 000, 13.9 | 164 000, 6.1 | 152 000, 6.5 | 87 000, 11.9 | 188 000, 5.4 |
| Node.js | 27 000, 23.8 | 85 000, 11.8 | 75 000, 13.4 | 55 000, 18.9 | 129 000, 8.1 |

With more cores for the server, 128 clients on six other cores, the middle one of three rounds that took turns:

| | HTTP, 1 core | 2 cores | 4 cores | HTTPS, 1 core | 2 cores | 4 cores |
|---|--:|--:|--:|--:|--:|--:|
| paw | 390 000 | 657 000 | 994 000 | 298 000 | 439 000 | 407 000 |
| Go | 216 000 | 281 000 | 272 000 | 192 000 | 237 000 | 179 000 |

**On macOS**, all ten cores, 256 clients on the same ones, the middle one of five rounds that took turns:

| | HTTP | cores busy | HTTPS | cores busy |
|---|--:|--:|--:|--:|
| Rust | 190 000 | 4.3 | | |
| paw | 187 000 | 4.9 | 179 000 | 4.9 |
| Go | 181 000 | 5.7 | 166 000 | 5.3 |

- One client that waits for each answer measures how long a core takes to wake up, twice for each request. All are close to each other there, and Go is ahead by a few hundredths. When client and server
  are on the same core nobody has to be woken: 235 000 for paw, 198 000 for Go.
- macOS takes no more than about 190 000 small packets per second, whoever sends them, so the last table says more with the cores that are busy.
- HTTPS with four cores was not faster than with two for either of them. The load, which has to decrypt all of it, is likely to be what was at its end; that was not looked into.
- Encryption uses instructions of the processor: on ARM those of paw, on x86 those of `mirage-crypto`. **Nothing here was measured on x86.**
- Rust was not measured on Linux, and Elixir not since paw got faster.
