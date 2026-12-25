(lang dune 3.17)

(name paw)

(generate_opam_files true)

(source
 (github fennec-ml/paw))

(license MIT)

(authors "Anonyfox")

(maintainers "Anonyfox")

(package
 (name paw)
 (synopsis "A web server and toolkit for OCaml on Eio")
 (description
  "HTTP/1.1 and WebSockets with routes, middleware, sessions, static files, event streams, virtual hosts, TLS and automatic certificates of Let's Encrypt, on every core and without Lwt. One function type, Conn.t -> Conn.t, is all there is to compose.")
 (documentation https://ocaml.org/p/paw/latest/doc)
 (tags
  (http websocket web server middleware tls acme eio))
 (depends
  (ocaml
   (>= 5.2))
  (base64
   (>= 3.5.0))
  (ca-certs
   (>= 1.0.0))
  (digestif
   (>= 1.2.0))
  (domain-name
   (>= 0.4.0))
  (eio
   (>= 1.2))
  (eio_main
   (>= 1.2))
  (ipaddr
   (>= 5.6.0))
  (mirage-crypto-pk
   (>= 1.2.0))
  (mirage-crypto-rng
   (>= 1.2.0))
  (ptime
   (>= 1.2.0))
  (tls
   (>= 2.1.5))
  (tls-eio
   (>= 2.1.5))
  (x509
   (>= 1.2.0))
  (zlib
   (>= 0.8))
  (hunt
   (and
    (>= 0.1.3)
    :with-test))))
