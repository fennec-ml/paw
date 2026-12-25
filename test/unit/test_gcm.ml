(* Gcm. Where the processor cannot do it there is nothing to test. *)

module Theirs = Mirage_crypto.AES.GCM

let bytes_of_hex text =
  let digits = String.concat "" (String.split_on_char ' ' text) in
  String.init (String.length digits / 2) (fun i -> Char.chr (int_of_string ("0x" ^ String.sub digits (2 * i) 2)))

let vector ~key ~nonce ~adata ~text ~sealed =
  let key = Gcm.of_secret (bytes_of_hex key) and nonce = bytes_of_hex nonce and adata = bytes_of_hex adata in
  let text = bytes_of_hex text and sealed = bytes_of_hex sealed in
  Gcm.authenticate_encrypt ~key ~nonce ~adata text = sealed && Gcm.authenticate_decrypt ~key ~nonce ~adata sealed = Some text

(* the test cases 1, 2 and 4 of the ones who have made it, McGrew and Viega *)
let%test "what was published with it" =
  (not Gcm.is_here)
  || vector ~key:"00000000000000000000000000000000" ~nonce:"000000000000000000000000" ~adata:"" ~text:"" ~sealed:"58e2fccefa7e3061367f1d57a4e7455a"
     && vector ~key:"00000000000000000000000000000000" ~nonce:"000000000000000000000000" ~adata:"" ~text:"00000000000000000000000000000000"
          ~sealed:"0388dace60b6a392f328c2b971b2fe78 ab6e47d42cec13bdf53a67b21257bddf"
     && vector ~key:"feffe9928665731c6d6a8f9467308308" ~nonce:"cafebabefacedbaddecaf888" ~adata:"feedfacedeadbeeffeedfacedeadbeef abaddad2"
          ~text:
            "d9313225f88406e5a55909c5aff5269a 86a7a9531534f7da2e4c303d8a318a72 1c3c0c95956809532fcf0e2449a6b525 b16aedf5aa0de657ba637b39"
          ~sealed:
            "42831ec2217774244b7221b784d0d49c e3aa212f2c02a4e035c17e2329aca12e 21d514b25466931c7d8f6a5aac84aa05 1ba30b396a0aac973d58e091 \
             5bc94fbc3221a5db94fae95ae7121a47"

let random = Random.State.make [| 7 |]
let some n = String.init n (fun _ -> Char.chr (Random.State.int random 256))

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

let%test_unit "one bit that is not as it was, anywhere, and nothing is said" =
  if Gcm.is_here then begin
    let key = Gcm.of_secret (some 16) and nonce = some 12 and adata = some 21 in
    let turned text bit = String.mapi (fun i c -> if i = bit / 8 then Char.chr (Char.code c lxor (1 lsl (bit mod 8))) else c) text in
    let sealed = Gcm.authenticate_encrypt ~key ~nonce ~adata (some 150) in
    let refused ?(nonce = nonce) ?(adata = adata) sealed = Gcm.authenticate_decrypt ~key ~nonce ~adata sealed = None in
    let all text f = List.for_all (fun bit -> f (turned text bit)) (List.init (8 * String.length text) Fun.id) in
    Hunt_unit.check "of the text or the tag" (all sealed refused);
    Hunt_unit.check "of the nonce" (all nonce (fun nonce -> refused ~nonce sealed));
    Hunt_unit.check "of what is not encrypted" (all adata (fun adata -> refused ~adata sealed));
    Hunt_unit.check "or too short" (List.for_all (fun n -> refused (String.sub sealed 0 n)) (List.init 166 Fun.id))
  end

let%test "keys and nonces of a wrong length do not get as far as C" =
  let refuses f = match f () with exception Invalid_argument _ -> true | _ -> false in
  (not Gcm.is_here)
  || List.for_all (fun n -> refuses (fun () -> Gcm.of_secret (String.make n 'k'))) [ 0; 15; 17; 31; 33 ]
     && List.for_all
          (fun n ->
            let key = Gcm.of_secret (String.make 16 'k') and nonce = String.make n 'n' in
            refuses (fun () -> Gcm.authenticate_encrypt ~key ~nonce "") && refuses (fun () -> Gcm.authenticate_decrypt ~key ~nonce (String.make 16 't')))
          [ 0; 8; 11; 13; 16 ]

let%test "nothing is written where there is no room" =
  let refused src_off dst_off tag_off n =
    let key = Gcm.of_secret (String.make 16 'k') and out = Bytes.make 64 '.' in
    match Gcm.authenticate_encrypt_into ~key ~nonce:(String.make 12 'n') (String.make 32 't') ~src_off out ~dst_off ~tag_off n with
    | exception Invalid_argument _ -> Bytes.for_all (( = ) '.') out
    | () -> false
  in
  (not Gcm.is_here)
  || refused (-1) 0 32 8 && refused 25 0 32 8 && refused 0 (-1) 32 8 && refused 0 57 32 8 && refused 0 0 49 8 && refused 0 0 (-1) 8 && refused 0 0 32 (-1)
     && refused 0 0 max_int 8 && refused max_int 0 32 8
