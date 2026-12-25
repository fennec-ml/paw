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
 (name paw-path)
 (synopsis "What the path of a URL says, read the same on a server and in a browser")
 (description
  "The paths of Paw, a web server, without the server: taking a path apart, putting names into it, bringing it into the one form it has, and patterns such as /tags/:tag. It is plain OCaml without any dependency, so a page compiled with js_of_ocaml reads a path exactly as its server does.")
 (license MIT)
 (documentation https://ocaml.org/p/paw-path/latest/doc)
 (tags
  ("org:fennec-ml" url path router web js_of_ocaml))
 (depends
  (ocaml
   (>= 5.2))))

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
  (paw-path
   (= :version))
  (ptime
   (>= 1.2.0))
  (x509
   (>= 1.2.0))
  (zarith
   (>= 1.13))
  (zlib
   (>= 0.8))
  (hunt
   (and
    (>= 0.1.3)
    :with-test))))
