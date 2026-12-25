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
 (synopsis "A web server and toolkit for OCaml on Eio")
 (description
  "HTTP/1.1, HTTP/2 and websockets with routes, middleware, sessions, static files, event streams, virtual hosts, TLS and certificates of Let's Encrypt that come by themselves, on all cores, and a client for other servers. All of it is made of one type of function, Conn.t -> Conn.t.")
 (documentation https://ocaml.org/p/paw/latest/doc)
 (tags
  (http http2 websocket web server client middleware tls acme eio))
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
   (>= 2.0.1))
  (mirage-crypto-ec
   (>= 2.0.1))
  (mirage-crypto-pk
   (>= 2.0.1))
  (mirage-crypto-rng
   (>= 2.0.1))
  (mtime
   (>= 2.1.0))
  (ohex
   (>= 0.2.0))
  (optint
   (>= 0.3.0))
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
