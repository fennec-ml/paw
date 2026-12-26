(lang dune 3.17)

(name paw)

(implicit_transitive_deps false)

(generate_opam_files true)

(source
 (github fennec-ml/paw))

(license MIT BSD-2-Clause)

(authors "Anonyfox")

(maintainers "Anonyfox")

(package
 (name paw)
 (synopsis "Fast web server: HTTP/1.1, HTTP/2, websockets, automatic HTTPS, on all cores")
 (description
  "A web server for OCaml 5 on Eio that is faster than Go's net/http, needs no proxy in front of it, and is as small to write as Express. It has HTTP/1.1, HTTP/2, websockets and server-sent events, routes, sessions, protection of forms, limits, static files, uploads and downloads of any size, virtual hosts, certificates of Let's Encrypt that are ordered and renewed by themselves, logs, metrics, and a client for HTTP and websockets. Handlers are plain functions without a monad, and all middleware is one type of function, Conn.t -> Conn.t.")
 (documentation https://ocaml.org/p/paw/latest/doc)
 (tags
  ("org:fennec-ml" http http2 websocket sse web server client router middleware session tls https acme eio multicore))
 (depends
  (ocaml
   (>= 5.2))
  (base64
   (>= 3.5.0))
  (bigstringaf
   (>= 0.9.0))
  (ca-certs
   (>= 1.0.1))
  (cstruct
   (>= 6.2.0))
  (digestif
   (>= 1.3.0))
  (domain-name
   (>= 0.4.1))
  (eio
   (>= 1.2))
  (eio_main
   (>= 1.2))
  (fmt
   (>= 0.8.7))
  (ipaddr
   (>= 5.6.0))
  (logs
   (>= 0.7.0))
  (mirage-crypto
   (>= 2.4.1))
  (mirage-crypto-ec
   (>= 2.4.1))
  (mirage-crypto-pk
   (>= 2.4.1))
  (mirage-crypto-rng
   (>= 2.4.1))
  (mtime
   (>= 2.1.0))
  (ohex
   (>= 0.2.0))
  (optint
   (>= 0.3.0))
  (ptime
   (>= 1.2.0))
  (ppxlib
   (and
    (>= 0.36.0)
    :build))
  (x509
   (>= 1.2.0))
  (zarith
   (>= 1.13))
  (zlib
   (>= 0.8))
  (hunt
   (and
    (>= 0.1.4)
    :with-test))))
