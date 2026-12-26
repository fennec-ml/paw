(* Gcm beside the one of mirage-crypto. Where the processor cannot do it there is nothing to test. *)

module Theirs = Mirage_crypto.AES.GCM

let some n = String.init n (fun _ -> Char.chr (Random.int 256))

(* each length has another way through the code: whole rows of blocks, blocks, and a part of one *)
let%test_unit "every length, with every length of a key, is as the library has it" =
  if Gcm.is_here then
    List.iter
      (fun size ->
        let secret = some size in
        let key = Gcm.of_secret secret and theirs = Theirs.of_secret secret in
        for n = 0 to 420 do
          let nonce = some 12 and adata = some (n mod 37) and text = some n in
          let sealed = Gcm.authenticate_encrypt ~key ~nonce ~adata text in
          if sealed <> Theirs.authenticate_encrypt ~key:theirs ~nonce ~adata text then failwith (Printf.sprintf "%d bytes, a key of %d" n size);
          if Gcm.authenticate_decrypt ~key ~nonce ~adata sealed <> Some text then failwith (Printf.sprintf "%d bytes do not come back" n)
        done;
        let nonce = some 12 and text = some 16_401 in
        Hunt_unit.check "a record of TLS" (Gcm.authenticate_encrypt ~key ~nonce text = Theirs.authenticate_encrypt ~key:theirs ~nonce text))
      [ 16; 24; 32 ]
