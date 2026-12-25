<img src="https://raw.githubusercontent.com/fennec-ml/paw/main/.github/scene.png" alt="paw. The whole web server, with a light touch. A fennec sets one paw on still water, and rings run out from it.">

**A fennec crosses hot sand so lightly that it hardly leaves a trace.** paw touches every request like that. It is the web server for OCaml 5: faster than Go, as small to write as
Express, and complete, with HTTP/2, websockets, sessions, uploads and automatic HTTPS in one library.

<img src="https://raw.githubusercontent.com/fennec-ml/paw/main/doc/speed.svg" width="720" alt="Requests per second. One core, 32 clients: paw 389 000, Rust with actix-web 458 000, Go with net/http 235 000, Node.js with Fastify 113 000. Four cores, 128 clients: paw 884 000, Rust 1 096 000, Go 276 000.">

- **Fast.** On four cores it answers three times as many requests as Go. [The numbers](#how-fast)
- **Frugal.** An open connection takes 10 KB, half of what it takes in Go or Rust, and a server at rest uses no processor. The smallest machine you can rent is enough.
- **Easy.** One idea to learn, and handlers are plain functions: no monad, no callbacks. A test calls your app without a server.
- **Complete.** It orders its own certificates, speaks HTTP/2 and compresses, so there is no nginx to set up in front of it.
- **From laptop to production without a change.** Several apps, their hosts and HTTPS behave on your machine as they will out there.

## Start

Paw needs OCaml 5.2 or later, on Linux or macOS.

```
opam install paw
```

```dune
(executable
 (name hello)
 (libraries paw))
```

```ocaml
let app =
  Paw.endpoint ()
  |> Paw.use (Paw.Logger.make ())
  |> Paw.get "/" (Paw.html "<h1>Hello</h1>")
  |> Paw.get "/users/:id" (fun c -> Paw.text ("This is user " ^ Paw.segment c "id") c)

let () = Paw.serve [ app ]
```

```
$ dune exec ./hello.exe &
paw: serving app at http://localhost:4001, and by host, as in production, at 127.0.0.1:4000, for this machine only. This is development; PAW_ENV=production is for everybody
$ curl localhost:4000/users/7
This is user 7
```

With `PAW_ENV=production` the same program listens for everybody, on all cores. Port 4000 behaves as it will then, so an app for several hosts can be tried out before:
`curl -H "Host: admin.example.com" localhost:4000`. At its own port, 4001 and so on, each app is there without a host.

## One idea

A **paw** is a function from a connection to a connection. It answers the request, or it passes the connection on. Handlers, guards, static files, logs and websockets are all paws,
so they all go together:

```ocaml
let only_users c = if Paw.Session.get c "user" = None then Paw.redirect "/login" c else c

let app =
  Paw.endpoint ()
  |> Paw.use (Paw.Session.make ())
  |> Paw.use (Paw.Static.make (Dir "public"))
  |> Paw.use_matched (Paw.under [ "/account" ] only_users)
  |> Paw.get "/account" (fun c -> Paw.text ("Hello " ^ Option.get (Paw.Session.get c "user")) c)
```

What reads a request takes the connection first, `Paw.segment c "id"`. What answers takes it last, so an answer is put together with `|>`.

A test needs neither a server nor a port:

```ocaml
let answer = Paw.run (Paw.Endpoint.handler app) (Paw.Http.make_request ~meth:GET ~path:"/account" ())
let () = assert (answer.status = 302)
```

## What takes one line here

**HTTPS that looks after itself.** Certificates of Let's Encrypt are ordered when the server starts and renewed while it runs, for the hosts of the app, for `*.example.com`, and for the
domains of your customers when somebody first visits them:

```ocaml
let is_customer host = List.mem host [ "shop.example.org"; "www.example.net" ]
let () = Paw.serve ~acme:(Paw.Acme.auto ~on_demand:is_customer ()) [ app ]
```

**Live pages.** Websockets are compressed, and refuse pages of other sites unless you allow them. Sending never waits, so one slow client holds up nobody. Where only the server has something to
say, there are server-sent events:

```ocaml
let live =
  Paw.endpoint ()
  |> Paw.use (Paw.Websocket.make "/echo" (fun socket -> socket.on_text <- socket.send))
  |> Paw.get "/ticks" (Paw.sse (fun ~push -> for n = 1 to 60 do push (string_of_int n); Eio_unix.sleep 1. done))
```

**Uploads of any size.** A route says how much it takes, and reads it while it comes in. Four gigabytes go to the disk through a few kilobytes of memory:

```ocaml
let store c =
  let path = Filename.temp_file "video-" "" in
  Eio.Path.with_open_out ~create:`Never Eio.Path.((Paw.env ())#fs / path) (Eio.Flow.copy (Paw.body c));
  Paw.text ~status:201 "stored" c

let videos = Paw.endpoint () |> Paw.post "/videos" ~body:(`Stream (4 * 1024 * 1024 * 1024)) store
```

**Protection.** Forms that other sites cannot send, and logins that nobody can try out by the thousand:

```ocaml
let guarded =
  app
  |> Paw.use (Paw.Same_origin.make ())
  |> Paw.use (Paw.Security_headers.make ())
  |> Paw.use_matched (Paw.under [ "/login" ] (Paw.Rate_limit.make ~capacity:5 ~per_second:0.1 ()))
```

**Several apps at one port**, told apart by host, and **calls to other servers** that keep their connections. With `~public:true` a URL that a user typed in can never reach
your own network:

```ocaml
let preview c = Paw.text (Paw.Client.request ~net:(Paw.env ())#net ~public:true (Paw.segment c "url")).body c
let api = Paw.endpoint ~name:"api" ~hosts:[ "api.example.com" ] () |> Paw.get "/preview/:url" preview
let () = Paw.serve [ app; api ]
```

## Build something bigger on it

What paw brings is made of paws, and yours are worth as much. A framework is a set of functions that add to an endpoint:

```ocaml
let resource name ~all ~one endpoint =
  endpoint |> Paw.get ("/" ^ name) all |> Paw.get ("/" ^ name ^ "/:id") one

let shop =
  Paw.endpoint ()
  |> resource "orders" ~all:(Paw.text "all orders") ~one:(fun c -> Paw.text ("order " ^ Paw.segment c "id") c)
```

[Fennec](https://github.com/Anonyfox/fennec) is such a framework: pages that render on the server and live on in the browser, live data and accounts, all of it standing on paw.

## All that is in it

| | |
|---|---|
| **Protocols** | HTTP/1.1, HTTP/2 with and without TLS at the same port, websockets, server-sent events, TLS 1.2 and 1.3 |
| **Routes** | names in paths (`/users/:id`, `/files/*rest`), 405 and `OPTIONS` by themselves, and any number of routes at the same cost |
| **Answers** | gzip, `ETag` and 304 by themselves, ranges, answers made while they are sent, `.br` and `.gz` files |
| **Visitors** | sessions in signed or encrypted cookies or in your own store, CSRF, CORS, basic and bearer authentication, signatures of webhooks, limits for each client |
| **Hosts** | virtual hosts, wildcards, certificates by ACME or your own, proxies in front and the PROXY protocol |
| **Operation** | logs for people or as JSON, metrics for Prometheus, health checks, request ids, sockets from systemd, and a stop that lets requests finish |
| **Client** | HTTP and websockets, streaming, checked certificates, redirects, kept connections |

It is built for an open internet. A path has one form however it is written, so `//admin` and `/%61dmin` get past no guard. Whoever stalls on purpose loses the connection, and a phone
that takes an hour for a file does not. No request leads out of a folder of static files.

HTML, JSON and databases are left to the library of your choice.

## How fast

Requests per second on one core, each server written as is usual in its language:

| | one client | 32 clients | 256 clients | a page of 14 KB | 16 at once on a connection |
|---|--:|--:|--:|--:|--:|
| **paw** | **75 000** | 389 000 | 466 000 | 256 000 | 1 344 000 |
| Rust, actix-web | 50 000 | **458 000** | **548 000** | **353 000** | **1 585 000** |
| Go, net/http | 36 000 | 235 000 | 227 000 | 143 000 | 270 000 |
| Node.js, Fastify | 30 000 | 113 000 | 110 000 | 84 000 | 152 000 |

Over HTTPS, with 32 clients, paw gave 280 000, Go 199 000 and Node.js 94 000. Paw makes an `ETag` for each answer meanwhile, which the others do not.

What an open connection takes: **9.6 KB** in paw, 19 KB in Go and in Rust, 9 KB in Node.js.

Measured on Linux on an Apple M5, with the server and its clients on different cores. [bench/stacks](bench/stacks) has the programs and all the numbers, and measures your machine. The speed comes from a poller of its own, a parser in C that allocates nothing, encryption with the instructions of ARM, and [a design](doc/design.md) in which a request
pays only for what it uses.

## Read on

- [Examples](examples): nine whole programs, from a chat to a gateway.
- [The documentation](https://ocaml.org/p/paw/latest/doc), with an example for nearly everything.
- [Operation](https://ocaml.org/p/paw/latest/doc/operation.html): settings, proxies, systemd, limits, and what to watch.
- [How it works](doc/design.md) and [how to change it](CONTRIBUTING.md).

## The family

A fennec is the fox of the desert, where OCaml lives. [Fennec](https://github.com/Anonyfox/fennec) is the web framework, and its parts stand on their own feet:
[**hunt**](https://github.com/fennec-ml/hunt) finds the bugs, [**burrow**](https://github.com/fennec-ml/burrow) keeps the data safe, **paw** touches the network.

## License

MIT. The copy of the library tls in [vendor/tls](vendor/tls) has [one of its own](vendor/tls/LICENSE.md), BSD-2-Clause.

Made by [Fox](https://anonyfox.com).
