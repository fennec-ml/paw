(* Without help from the processor (there is none on ARM, as far as our library is concerned), each key of AES-GCM begins with a table
   of 64 KB, which takes a millisecond, and a connection has several such keys. ChaCha20 has no table, and goes through the data faster
   as well. With that help AES-GCM is the fastest of all.

   And up to TLS 1.2 the name of a cipher says how both sides agree on a key: on a curve that takes a tenth of what it does with large
   numbers. *)
let in_order ~aes_in_hardware ciphers =
  let agreeing = function #Tls.Ciphersuite.ciphersuite13 -> 0 | one -> if Tls.Ciphersuite.ecdhe one then 1 else 2 in
  let encrypting one =
    match Tls.Ciphersuite.ciphersuite_privprot one with
    | `AEAD CHACHA20_POLY1305 -> if aes_in_hardware then 1 else 0
    | _ -> if aes_in_hardware then 0 else 1
  in
  List.stable_sort (fun a b -> compare (agreeing a, encrypting a) (agreeing b, encrypting b)) ciphers

let ours = in_order ~aes_in_hardware:(List.mem `GHASH Mirage_crypto.accelerated) Tls.Config.Ciphers.default
