# tls, with changes

This is [ocaml-tls](https://github.com/mirleft/ocaml-tls) 2.1.5 (`lib/`, and `tls_eio.ml` from `eio/`), under its own [license](LICENSE.md). It is here because encryption is most of what
an answer over HTTPS costs, and what makes that fast on ARM cannot be given to the library from outside. It goes as soon as the library can do it itself.

All changes are marked with `PAW`:

| | |
|---|---|
| `crypto.ml` | AES-GCM and SHA-256 are those of `lib/crypto`, where the processor has instructions for them; HKDF makes no block more than is needed |
| `state.ml` | the type of a cipher has only what is used of it |
| `engine.ml` | `send_application_data_into` puts records into a buffer that is there already |
| `handshake_server13.ml` | hashes with that, too |
| `handshake_crypto13.ml` | what two secrets are made of is hashed once |
| `tls_eio.ml` | `Tls.` is gone from the names, since it is a part of the same library here |

## To take a newer version

Copy its files over these, look at what `git diff` says about each `PAW`, put those back, and run the tests. `test/unit/test_tls_flow.ml` tries every cipher against the client of the library. **This
has to be done for each release that closes a hole**: nobody gets that from opam for a copy.
