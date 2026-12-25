# paw

A web server and all that belongs to it, for OCaml 5 on [Eio](https://github.com/ocaml-multicore/eio): HTTP/1.1, HTTP/2 and websockets, routes, sessions,
files, certificates that come by themselves, and a client for other servers. It runs on all cores, and handlers are plain functions without a monad.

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
paw: serving app at http://localhost:4001, on 127.0.0.1:4000 and 127.0.0.1:4001, for this machine only
$ curl localhost:4000/users/7
This is user 7
```

With `PAW_ENV=production` the same program listens for everybody.

## One idea

A **paw** is a function from a connection to a connection. It answers the request, or it passes the connection on. A handler, a guard, the files of a folder, a log
and a websocket are all paws, so all of them go together, and the first one that answers is the last one that is asked:

```ocaml
let only_users c = if Paw.Session.get c "user" = None then Paw.redirect "/login" c else c

let app =
  Paw.endpoint ()
  |> Paw.use (Paw.Session.make ())
  |> Paw.use (Paw.Static.make (Dir "public"))
  |> Paw.use_matched (Paw.under [ "/account" ] only_users)
  |> Paw.get "/account" (fun c -> Paw.text ("Hello " ^ Option.get (Paw.Session.get c "user")) c)
```

What reads takes the connection first, `Paw.segment c "id"`, and what answers takes it last, so that an answer is put together with `|>`. No server is needed to test an
app: `Paw.run` gives it a request and has the answer.

## What it has

- **Routes** with names in them (`/users/:id`, `/files/*rest`), of which any number costs the same. A wrong method is a 405, and `OPTIONS` answers by itself. A path has
  one form, however somebody writes it, so nobody gets around a rule with `//admin` or `/%61dmin`.
- **HTTP/2** with and without TLS, beside HTTP/1.1 at the same port. Nothing has to be switched on.
- **Bodies of any size.** A route says how much it takes, and whether it wants it as a whole or while it comes in. So a form with a file of four gigabytes needs a few
  kilobytes of memory. Answers can be made while they are sent, too.
- **Websockets**, compressed, and only for pages of your own unless you say otherwise. To send never waits, so one client that reads slowly holds up nobody.
  Events for an `EventSource` are there as well.
- **HTTPS.** `Paw.serve ~acme:(Paw.Acme.auto ())` orders certificates of Let's Encrypt for the hosts of the app and renews them while it runs, also for `*.example.com`
  and for the domains of customers. Or bring your own.
- **Several apps at one port**, by the host that a visitor asks for.
- **Who somebody is**: sessions in signed or encrypted cookies or in a store of yours, tokens for forms, requests from other sites, passwords, bearer tokens, signatures of webhooks, limits
  for each client.
- **Files** with ranges, `ETag`, and `.br` and `.gz` beside them. No path leads out of the folder.
- **A client** for HTTP and websockets that keeps its connections, checks certificates, and can be told to call the internet alone and never your own network.
- **To see what goes on**: logs for people and for programs, numbers for Prometheus, ids of requests.
- **Clients that mean harm**, or have a bad connection: whoever does not go on loses the place, and a phone that takes an hour for a file does not. When the server is told
  to stop, it answers what has been asked.

It has no opinion about HTML, JSON and databases. [The documentation](https://ocaml.org/p/paw/latest/doc) has a page about [operation](https://ocaml.org/p/paw/latest/doc/operation.html), with
all settings, and [examples](examples) has nine whole programs, from a chat to a gateway.

## How fast

Requests per second on an Apple M5 with ten cores, which the load shares with the server, each server in its usual form:

| | a short text | as a browser asks | 16 at once on a connection | HTTP/2, 100 at once |
|---|--:|--:|--:|--:|
| Rust, actix-web | 117 000 | 133 000 | 1 745 000 | 905 000 |
| **paw** | 102 000 | 112 000 | 963 000 | 938 000 |
| Go, net/http | 122 000 | 113 000 | 311 000 | 201 000 |
| Node.js, Fastify | 110 000 | 116 000 | 293 000 | |
| Elixir, Bandit | 108 000 | 86 000 | 180 000 | 98 000 |

In the first two columns all of them wait for the system most of the time, and differences of a tenth mean nothing. The others show what a server costs by itself. Paw makes an
`ETag` for each answer meanwhile, which the others do not. [bench](bench) has the programs, and says how to run them.

## OCaml and systems

OCaml 5.2 or later, on Linux and macOS. [doc/design.md](doc/design.md) says how it works, and [CONTRIBUTING.md](CONTRIBUTING.md) how to change it.

## License

MIT
