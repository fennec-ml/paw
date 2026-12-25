# paw

A web server and toolkit for OCaml on Eio. [doc/design.md](doc/design.md) says how it works and what must stay true; read it before changing the server.
[doc/release.md](doc/release.md) says how a version is published.

```sh
dune build @default @runtest             # everything, about a minute; green before every commit
dune build @test/unit/runtest            # one part of it
dune exec test/unit/main.exe -- --only-file test/unit/test_session.ml --grep "a cookie"
dune build @doc                          # the documentation, in _build/default/_doc/_html, where a reference to nothing is an error
dune exec --release bench/bench.exe      # what a request costs without a socket
```

Compare a benchmark only with another run on the same machine, a moment before or after.

- All of `lib` is one library, in folders by what it is about, but for `lib/path`, which is the package `paw-path`: a program in a browser reads paths with that, too, so it has no dependency and no C.
- Everything that a client sends may be sent to do harm. It has a limit for its size and one for its time, and the test for it is written with the change.
- What a feature costs is paid by whoever uses it. A request that needs none of it allocates nothing for it: no timer, no line for a log that nobody reads, no table.
- What only has to be done once is done when the server starts, such as reading routes and hosts. A mistake there ends the program with a sentence that says how to do it right.
- Handlers run on several domains. What they share is atomic, or has a lock, and nobody waits for anything while holding one.
- Nothing is sent over a connection with TLS after a read of it was cancelled: the TLS library takes it for broken then.
- Whatever a program reads in the environment goes through `Setting`, so that a framework on top can give it its own name.
- The tests are in `test`, not beside the code: what is built into `lib` is built into every program. Those of a module are in `test/unit/test_<module>.ml`, which sees
  all that the module has. A new file needs no word elsewhere.
- Every public module has an `.mli` with an example in it, written as a program would write it. `test/doc` has the compiler read all of them, and those of the
  README and the pages in `doc`; what they speak of without saying where it is from is in its `names.ml`. One concept per file.
- `paw.mli` has what people use. What is only there for the server and its tests is in `Paw.Parts`.
