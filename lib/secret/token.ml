(* What is random, signed or sealed. *)

let random = Mirage_crypto_rng_unix.getrandom

let to_url text = Base64.encode_string ~alphabet:Base64.uri_safe_alphabet ~pad:false text

(* [decode] overlooks a letter too many, and bits that mean nothing. There is one way to write something. *)
let of_url text =
  match Base64.decode ~alphabet:Base64.uri_safe_alphabet ~pad:false text with Ok bytes when to_url bytes = text -> Some bytes | _ -> None

let fresh () = to_url (random 18)

let same a b =
  String.length a = String.length b
  && begin
    let differ = ref 0 in
    String.iteri (fun i c -> differ := !differ lor (Char.code c lxor Char.code (String.unsafe_get b i))) a;
    !differ = 0
  end

let mac ~secret text = Digestif.SHA256.(to_raw_string (hmac_string ~key:secret text))

(* "text.mac", or "text.until.mac" *)
let sign ~secret ?valid_for text =
  let what = to_url text in
  let what = match valid_for with None -> what | Some seconds -> Printf.sprintf "%s.%.0f" what (Unix.time () +. seconds) in
  what ^ "." ^ to_url (mac ~secret what)

let verify ~secret token =
  match String.rindex_opt token '.' with
  | None -> None
  | Some at -> (
    let what = String.sub token 0 at in
    if not (same (String.sub token (at + 1) (String.length token - at - 1)) (to_url (mac ~secret what))) then None
    else
      match String.split_on_char '.' what with
      | [ text ] -> of_url text
      | [ text; until ] -> ( match float_of_string_opt until with Some until when Unix.time () <= until -> of_url text | _ -> None)
      | _ -> None)

(* Each has a key of its own, made of 16 random bytes that stand before it, and a key that is used once needs no nonce. *)
let salt = 16
let nonce = String.make 12 '\000'
let key ~secret salt = Mirage_crypto.Chacha20.of_secret (mac ~secret ("paw seal\000" ^ salt))

let seal ~secret text =
  let salt = random salt in
  to_url (salt ^ Mirage_crypto.Chacha20.authenticate_encrypt ~key:(key ~secret salt) ~nonce text)

let unseal ~secret token =
  match of_url token with
  | Some sealed when String.length sealed > salt ->
    Mirage_crypto.Chacha20.authenticate_decrypt ~key:(key ~secret (String.sub sealed 0 salt)) ~nonce (String.sub sealed salt (String.length sealed - salt))
  | _ -> None
