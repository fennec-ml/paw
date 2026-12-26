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

let%test "a certificate and its key come from files; of several pairs each host gets its own" =
  Lazy.force random;
  let dir = Filename.temp_dir "paw_tls_" "" in
  let file name text =
    let path = Filename.concat dir name in
    Out_channel.with_open_bin path (fun out -> output_string out text);
    path
  in
  let secret = X509.Private_key.generate `P256 in
  let key = file "key.pem" (X509.Private_key.encode_pem secret) in
  let of_host host = file (host ^ ".pem") (X509.Certificate.encode_pem (sign_itself ~hosts:[ host ] secret)) in
  let mine = of_host "localhost" and other = of_host "other.test" in
  let hosts (chain, _) = List.concat_map (fun one -> List.map (fun (_, d) -> Domain_name.to_string d) (X509.Host.Set.elements (X509.Certificate.hostnames one))) chain in
  Fun.protect
    ~finally:(fun () -> List.iter Sys.remove [ key; mine; other ]; Sys.rmdir dir)
    (fun () ->
      (match (Paw_tls.Config.of_server (of_files ~cert:mine ~key)).own_certificates with `Single one -> hosts one = [ "localhost" ] | _ -> false)
      && match (Paw_tls.Config.of_server (of_file_pairs [ (mine, key); (other, key) ])).own_certificates with
         | `Multiple both -> List.map hosts both = [ [ "localhost" ]; [ "other.test" ] ]
         | _ -> false)

(* what both sides agree on, without a network *)
let%fixture agreed server client =
  let after state words = match Paw_tls.Engine.handle_tls state words with Ok (state, _, `Response said, _) -> (state, said) | Error (why, _) -> failwith (Paw_tls.Engine.string_of_failure why) in
  let rec talk speaker listener = function
    | None -> (speaker, listener)
    | Some words ->
      let listener, said = after listener words in
      talk listener speaker said
  in
  let client, hello = Paw_tls.Engine.client client in
  let one, _ = talk client (Paw_tls.Engine.server server) (Some hello) in
  match Paw_tls.Engine.epoch one with Ok epoch -> epoch.ciphersuite | Error () -> failwith "they did not come to an end"

let%test "a server decides what a connection is encrypted with, for each kind of key and each version" =
  Lazy.force random;
  let pair key = server_of_chains [ ([ sign_itself ~hosts:[ "localhost" ] key ], key) ] in
  let rsa = pair (X509.Private_key.generate ~bits:1024 `RSA) and curve = pair (X509.Private_key.generate `P256) in
  let client version = Result.get_ok (Paw_tls.Config.client ~authenticator:(fun ?ip:_ ~host:_ _ -> Ok None) ~version ~ciphers:(List.rev Tls_ciphers.ours) ()) in
  let first what = List.find what Tls_ciphers.ours in
  let newest = first Paw_tls.Ciphersuite.ciphersuite_tls13 in
  let older kind = first (fun one -> (not (Paw_tls.Ciphersuite.ciphersuite_tls13 one)) && Paw_tls.Ciphersuite.ciphersuite_keytype one = kind) in
  List.for_all (fun server -> agreed server (client (`TLS_1_2, `TLS_1_3)) = newest) [ rsa; curve ]
  && agreed rsa (client (`TLS_1_2, `TLS_1_2)) = older `RSA
  && agreed curve (client (`TLS_1_2, `TLS_1_2)) = older `EC

let self_signed ?(hosts = []) () =
  Lazy.force random;
  let key = X509.Private_key.generate `P256 in
  server_of_chains [ ([ sign_itself ~hosts:(if hosts = [] then [ "localhost" ] else hosts) key ], key) ]

(* its names are what a client looks for, so https://localhost works in development without any file *)
let%test "self_signed builds a config whose certificate covers the requested hosts" =
  ignore (self_signed ());
  let key = X509.Private_key.generate `P256 in
  let long = String.concat "." (List.init 8 (fun _ -> "a-long-name")) ^ ".test" in
  let covers hosts =
    let names = X509.Certificate.hostnames (sign_itself ~hosts key) in
    List.for_all (fun h -> X509.Host.Set.exists (fun (_, d) -> Domain_name.to_string d = h) names) hosts
  in
  covers [ "localhost"; "app.test" ] && covers [ long ]
