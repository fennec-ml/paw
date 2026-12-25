(* Server-side TLS termination: load a PEM certificate chain + private key into a
   [Tls.Config.server], so {!Server.run} can terminate HTTPS in-process — no
   reverse proxy. TLS needs a running RNG; we install the default once, lazily. *)

type t = Tls.Config.server

(* a certificate chain + its private key — the unit mirage-tls selects among by SNI *)
type chain = X509.Certificate.t list * X509.Private_key.t

let rng_installed = ref false
let ensure_rng () = if not !rng_installed then (Mirage_crypto_rng_unix.use_default (); rng_installed := true)

let or_fail what = function Ok v -> v | Error (`Msg m) -> failwith (Printf.sprintf "TLS %s — %s" what m)

(* decode a PEM cert chain + key into a {!chain} (no config — for building a multi-cert server) *)
let chain_of_pem ~cert ~key : chain =
  ensure_rng ();
  (or_fail "certificate" (X509.Certificate.decode_pem_multiple cert), or_fail "private key" (X509.Private_key.decode_pem key))

(* a server config presenting one chain, or selecting among many by SNI (with the first as the
   fallback for a client that sends no / an unmatched SNI).

   Secure by default WITHOUT tuning: we pass no [~version], and as ciphers what mirage-tls takes by itself, in an order of our own
   ({!Tls_ciphers}). So the floor is TLS 1.2 (1.0/1.1 are not even offered) with a modern set (no RC4/export/NULL). We deliberately
   do NOT pin them: mirage-tls is security-maintained and its floor only ever rises, so tracking the library is safer than freezing a
   range here. A dev never has to think about protocol/cipher hardening. *)
let server_of_chains (chains : chain list) : t =
  ensure_rng ();
  let config certificates = or_fail "config" (Tls.Config.server ~ciphers:Tls_ciphers.ours ~alpn_protocols:[ "h2"; "http/1.1" ] ~certificates ()) in
  match chains with
  | [] -> failwith "TLS — no certificate"
  | [ c ] -> config (`Single c)
  | _ -> config (`Multiple chains) (* SNI-select among the certs *)

let of_pem ~cert ~key : t = server_of_chains [ chain_of_pem ~cert ~key ]

let of_files ~cert ~key : t =
  let read p = In_channel.with_open_bin p In_channel.input_all in
  of_pem ~cert:(read cert) ~key:(read key)

(* several PEM cert+key file pairs -> one SNI-selecting config: mirage-tls picks the cert by the SNI
   host against each cert's SANs (the first is the fallback). Per-domain BYO certs in one [serve ~tls]. *)
let of_file_pairs (pairs : (string * string) list) : t =
  let read p = In_channel.with_open_bin p In_channel.input_all in
  server_of_chains (List.map (fun (cert, key) -> chain_of_pem ~cert:(read cert) ~key:(read key)) pairs)

(* a throwaway, in-memory self-signed certificate covering [hosts] (default ["localhost"]) — for
   OPT-IN local HTTPS in DEVELOPMENT only ({!Paw.serve} reaches for this only in dev when
   PAW_DEV_TLS is set, never in production). It chains to no trusted CA, so a browser shows the
   usual "not secure" warning to click through — expected for a dev cert, and the point is to exercise
   the HTTPS path (Secure cookies, HSTS, redirects, SNI) locally without hand-managing a cert. *)
let sign_itself ~hosts key =
  let dn = Common_name.subject (List.hd hosts) in
  let csr = match X509.Signing_request.create dn key with Ok c -> c | Error (`Msg m) -> failwith ("dev TLS CSR — " ^ m) in
  (* the SAN must be supplied to [sign] — extensions carried on the CSR are ignored (x509 docs) *)
  let san = X509.General_name.(singleton DNS hosts) in
  let exts = X509.Extension.(singleton Subject_alt_name (false, san)) in
  let valid_until = match Ptime.of_float_s 4070908800.0 (* 2099-01-01: a dev cert never needs renewing *) with Some t -> t | None -> Ptime.epoch in
  match X509.Signing_request.sign csr ~valid_from:Ptime.epoch ~valid_until ~extensions:exts key dn with
  | Ok cert -> cert
  | Error e -> failwith (Format.asprintf "dev TLS self-sign — %a" X509.Validation.pp_signature_error e)

let self_signed ?(hosts = [ "localhost" ]) () : t =
  ensure_rng ();
  let key = X509.Private_key.generate `P256 in
  server_of_chains [ ([ sign_itself ~hosts:(match hosts with [] -> [ "localhost" ] | hs -> hs) key ], key) ]
