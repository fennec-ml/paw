(* Tls_ciphers. *)
open Tls_ciphers

let%test "the same ciphers, and first what is cheap with or without help from the processor" =
  let default = Paw_tls.Config.Ciphers.default in
  let first ~aes_in_hardware =
    let all = in_order ~aes_in_hardware default in
    assert (List.sort compare all = List.sort compare default);
    let where what = List.find what all in
    ( where Paw_tls.Ciphersuite.ciphersuite_tls13,
      where (fun one -> not (Paw_tls.Ciphersuite.ciphersuite_tls13 one)),
      where (fun one -> Paw_tls.Ciphersuite.ciphersuite_keytype one = `EC) )
  in
  first ~aes_in_hardware:false = (`CHACHA20_POLY1305_SHA256, `ECDHE_RSA_WITH_CHACHA20_POLY1305_SHA256, `ECDHE_ECDSA_WITH_CHACHA20_POLY1305_SHA256)
  && first ~aes_in_hardware:true = (`AES_128_GCM_SHA256, `ECDHE_RSA_WITH_AES_128_GCM_SHA256, `ECDHE_ECDSA_WITH_AES_128_GCM_SHA256)
