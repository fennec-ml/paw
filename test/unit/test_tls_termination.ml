(* Tls_termination. *)
open Tls_termination

(* the dev self-signed cert builds a valid config AND actually covers the requested hosts (its SAN is
   what mirage-tls matches SNI against), so https://localhost works locally with no openssl, no files. *)
(* a FIXED 2048-bit RSA key (throwaway): to make one takes up to 200 ms *)
let test_key_pem = {|-----BEGIN PRIVATE KEY-----
MIIEvgIBADANBgkqhkiG9w0BAQEFAASCBKgwggSkAgEAAoIBAQCmkek23p1esd5j
HntoJDPspKtos8vffZ02W9LXa9qOVAvIyTNrG21ldgdIL/cFwp7AbAjhx+rX8G6d
1En/rgCyEgXuL7XcEl8nmsfjEz5rl64LCpAMx6w7qSTnq4H7g0oPq4a6LnTBUmNJ
h1RmBsZSdHbngZ92xakG5GJhZJJ3Lmyh+sK17EGuPOTl8JNUnGsTyAf1o39OftiK
lfn/cj8GnYfW2Ia6u+AaNi1X7FgHoSR1twe6DjsSHvmDCnACj3mS1Wsia4ks20C6
K1rYboGn1nhZ0GvKG5bQ61ZuAy2eOBNHnlI/ZxSXj5cvYYOwB0w9DPQdJLCmUEwn
8A12vZKVAgMBAAECggEAGR+bN5RGfoYWdF3LIESMSQ5MmkC60y088qTRPX5o2xx7
IIrpr1HWOL5KJThdf6gV+LudcAHkKTN8WQra1G54Grj+3aj4OvF8b6/3+THUXDcR
tbGfU4YkXg/03zUuUvNqTshrduvTNBDLT/JSUlyFj4yTHfeeR979T8BPxGp+cEI5
GemsdoMSYKwL2MtFXIyl6kUFZqp5cICb1mhTyTkBVMeO+6piDUG3fu2J/rPTOuUf
DOqGScSeXguV5rhxnMKFjTxn07ax/EBP0EihZRGcD7CDC9Reu2Wwi5GJ14X6PN0o
7pQdnJYIHUkbSDVYSUUdH8EQmiKAOVQYSltiCaQNqwKBgQDZPYxxamzymtAZr9ab
C865bqhB6d26a62USdKltBFx5HstAaFTVPjI5Lqr60DF3bg4XV6iuF3FI0JAkw8D
+8/9nrPHPsll+V/BagazropQmBLKfSpr1U5uA4UNT4K4O58nRmzF7TECV8O2FYBx
+LGAKLSFqcHFtrkvfWfx/+h7jwKBgQDESf2FWZSrT396mTchr/pECGKank7hYQbt
eeLP7nOybvkOu9E1MZ4bEGL4Dcm2xhoPsPhukGmn1+ivOe4TZJY8yixKl9zznUuF
/yS8FHgVqX+2MTriDdnzRuLZljDjU87KjzxTVMNGv+04uD5nATm4zlMYhy/wzmgG
noyadcONmwKBgQDIyuHn5qWiq8NTKrrifkxqCsTMf7wo1eQPnxhrfn9tVPEhDVOu
sWhuTzPXOc+Z07C1sF+LaXuKfmd7RjHnzbVWR30F2ZvPfGqsXDKrm9VOXvFnZb9z
AirG9svhHK/HV5xoceiSHQVik/pab49USLjPq1AIB3sKIzURlwkfnhilMwKBgEpK
Rq2FrgL4X6MjAf65/9pn4gnrCKe8dUbD7tgLw7Yw0gqFgzTCxrgvh4WikkmeyJZP
wHb4KUThLqvDHRwx4bq4OfMxbuq1CbR5UInupVRthmyKTWLpIyg0F/+KHI6tVYLM
m2RenFnWog3pjZSmnhYX4NNTtw1I0Y5Py59aGt0pAoGBAKZCfp0cyf5GwGrvnCic
/W7IBHvyTA+mo1+dDglp8vAj8teQ1svnfDAFhrKag7zyILEC6106Q5RV0ZGjRa1Q
iUBe8nvo1Wxi/kB5kGU/uzPaPFGZWKBeKLFuNEkIuXKgd4i0RrQvsF/NjeuF4glE
R3Ya8OtCk/wbe5qcqjjntJrN
-----END PRIVATE KEY-----
|}

let%test "a certificate and its key come from files; of several pairs each host gets its own" =
  Lazy.force random;
  let dir = Filename.temp_dir "paw_tls_" "" in
  let file name text =
    let path = Filename.concat dir name in
    Out_channel.with_open_bin path (fun out -> output_string out text);
    path
  in
  let key = file "key.pem" test_key_pem in
  let of_host host = file (host ^ ".pem") (X509.Certificate.encode_pem (sign_itself ~hosts:[ host ] (X509.Private_key.decode_pem test_key_pem |> Result.get_ok))) in
  let mine = of_host "localhost" and other = of_host "other.test" in
  let hosts (chain, _) = List.concat_map (fun one -> List.map (fun (_, d) -> Domain_name.to_string d) (X509.Host.Set.elements (X509.Certificate.hostnames one))) chain in
  Fun.protect
    ~finally:(fun () -> List.iter Sys.remove [ key; mine; other ]; Sys.rmdir dir)
    (fun () ->
      (match (Paw_tls.Config.of_server (of_files ~cert:mine ~key)).own_certificates with `Single one -> hosts one = [ "localhost" ] | _ -> false)
      && match (Paw_tls.Config.of_server (of_file_pairs [ (mine, key); (other, key) ])).own_certificates with
         | `Multiple both -> List.map hosts both = [ [ "localhost" ]; [ "other.test" ] ]
         | _ -> false)

let%test "self_signed builds a config whose certificate covers the requested hosts" =
  ignore (self_signed ());
  let key = X509.Private_key.generate `P256 in
  let long = String.concat "." (List.init 8 (fun _ -> "a-long-name")) ^ ".test" in
  let covers hosts =
    let names = X509.Certificate.hostnames (sign_itself ~hosts key) in
    List.for_all (fun h -> X509.Host.Set.exists (fun (_, d) -> Domain_name.to_string d = h) names) hosts
  in
  covers [ "localhost"; "app.test" ] && covers [ long ]

(* what both sides agree on, without a network *)
let agreed_ server client =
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
  let rsa = pair (Result.get_ok (X509.Private_key.decode_pem test_key_pem)) and curve = pair (X509.Private_key.generate `P256) in
  let client version = Result.get_ok (Paw_tls.Config.client ~authenticator:(fun ?ip:_ ~host:_ _ -> Ok None) ~version ~ciphers:(List.rev Tls_ciphers.ours) ()) in
  let first what = List.find what Tls_ciphers.ours in
  let newest = first Paw_tls.Ciphersuite.ciphersuite_tls13 in
  let older kind = first (fun one -> (not (Paw_tls.Ciphersuite.ciphersuite_tls13 one)) && Paw_tls.Ciphersuite.ciphersuite_keytype one = kind) in
  List.for_all (fun server -> agreed_ server (client (`TLS_1_2, `TLS_1_3)) = newest) [ rsa; curve ]
  && agreed_ rsa (client (`TLS_1_2, `TLS_1_2)) = older `RSA
  && agreed_ curve (client (`TLS_1_2, `TLS_1_2)) = older `EC
