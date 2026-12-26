# Contributing

With OCaml 5.2 or later, opam brings the rest:

```sh
opam install . --deps-only --with-test
dune build @default @runtest
```

Whoever touches C code also runs `test/sanitized.sh`: the same tests, with each read, write and calculation checked.

- [doc/design.md](doc/design.md) says how it works, what must stay true, and which tests there are.
- [CLAUDE.md](CLAUDE.md) has the rules for a change. They are for people too.
- The best report of a mistake has the request as it was sent, `curl -v` for example, the answer, and what it should have been.
- What endangers somebody's server is not for an issue: [this way](https://github.com/fennec-ml/paw/security/advisories/new) only the maintainers read it.
