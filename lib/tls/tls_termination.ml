(* Certificates that somebody has, as the TLS library wants them. *)

type t = Paw_tls.Config.server

let config t = t
type chain = X509.Certificate.t list * X509.Private_key.t

let random = lazy (Mirage_crypto_rng_unix.use_default ())
let ok what = function Ok it -> it | Error (`Msg why) -> failwith (Printf.sprintf "TLS: %s: %s" what why)

let chain_of_pem ~cert ~key =
  Lazy.force random;
  (ok "the certificate" (X509.Certificate.decode_pem_multiple cert), ok "the private key" (X509.Private_key.decode_pem key))

(* No version is named: the library allows 1.2 and 1.3 today, and will know when one of them is not good any more. *)
let server_of_chains chains =
  Lazy.force random;
  let certificates = match chains with [] -> failwith "TLS: there is no certificate" | [ one ] -> `Single one | several -> `Multiple several in
  ok "the certificate and its key" (Paw_tls.Config.server ~ciphers:Tls_ciphers.ours ~alpn_protocols:[ "h2"; "http/1.1" ] ~certificates ())

let of_pem ~cert ~key = server_of_chains [ chain_of_pem ~cert ~key ]
let of_file path = In_channel.with_open_bin path In_channel.input_all
let of_file_pairs pairs = server_of_chains (List.map (fun (cert, key) -> chain_of_pem ~cert:(of_file cert) ~key:(of_file key)) pairs)
let of_files ~cert ~key = of_file_pairs [ (cert, key) ]

let sign_itself ~hosts key =
  let name = Common_name.subject (List.hd hosts) in
  let request = ok "its own certificate" (X509.Signing_request.create name key) in
  let extensions = X509.Extension.(singleton Subject_alt_name (false, X509.General_name.(singleton DNS hosts))) in
  let valid_until = Option.get (Ptime.of_date (2099, 1, 1)) in
  match X509.Signing_request.sign request ~valid_from:Ptime.epoch ~valid_until ~extensions key name with
  | Ok certificate -> certificate
  | Error why -> failwith (Format.asprintf "TLS: its own certificate: %a" X509.Validation.pp_signature_error why)

let self_signed ?(hosts = []) () =
  Lazy.force random;
  let key = X509.Private_key.generate `P256 in
  server_of_chains [ ([ sign_itself ~hosts:(if hosts = [] then [ "localhost" ] else hosts) key ], key) ]
