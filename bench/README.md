# Benchmarks

What paw itself does with a request, without a socket, so that the numbers are nearly the same each time:

```sh
dune exec --release --workspace release.workspace bench/bench.exe
```

It prints the time for each step and how many bytes it allocates. The bytes count as much as the time: all cores stop together when one of them has to tidy up. Compare only
with another run on the same machine, a moment before or after.

On an Apple M5 a request for a short text takes 210 ns from its route to the finished answer, and reading it takes 100 to 300 ns before that. Which of 300 routes with parameters
it is takes 190 ns. Eight paws around the handler, for security headers, ids and the like, add 100 ns.

[stacks](stacks) compares paw with servers in other languages.
