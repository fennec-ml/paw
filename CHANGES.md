# 0.1.0

The first release. Paw was the web server inside of the framework Fennec, and is there for every program now.

- A server for HTTP/1.1, HTTP/2 and websockets on all cores, with routes, hosts, bodies of any size, answers that are made while they are sent, and an end that cuts nobody off.
- Speed: on Linux with ARM it answers 1.7 times as many requests as Go on one core and three times as many on four, at half the memory for each connection.
- Certificates of Let's Encrypt that are ordered and renewed by themselves, also for wildcards and for the domains of customers, or your own.
- Middleware for sessions, forms, passwords, tokens, limits, files, logs, metrics and what else a server needs.
- A client for HTTP and websockets.
- `paw-path`, a package of its own for programs that have no server, as pages in a browser: what a path says, and patterns such as `/tags/:tag`.
