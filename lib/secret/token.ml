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

let%test "the same, or not" = same "" "" && same "ada" "ada" && not (same "ada" "adb" || same "ada" "ad" || same "" "a")

let mac ~secret text = Sha256.hmac ~key:secret text
(* RFC 4231, test case 2 *)
let%test "HMAC-SHA256" = Digestif.SHA256.(to_hex (of_raw_string (mac ~secret:"Jefe" "what do ya want for nothing?"))) = "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"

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

let%fixture secret = "a-stable-server-secret"

let%test "one is good for as long as it says" =
  verify ~secret (sign ~secret ~valid_for:60. "ada") = Some "ada" && verify ~secret (sign ~secret ~valid_for:(-60.) "ada") = None

let%test "its time cannot be taken off" =
  match String.split_on_char '.' (sign ~secret ~valid_for:(-60.) "ada") with [ text; _; mac ] -> verify ~secret (text ^ "." ^ mac) = None | _ -> false

(* Each has a key of its own, made of 16 random bytes that stand before it, and a key that is used once needs no nonce. *)
let salt = 16
let nonce = String.make 12 '\000'
let key ~secret salt = Mirage_crypto.Chacha20.of_secret (mac ~secret ("paw seal\000" ^ salt))

let seal ~secret text =
  let salt = random salt in
  to_url (salt ^ Mirage_crypto.Chacha20.authenticate_encrypt ~key:(key ~secret salt) ~nonce text)

let%test "nobody sees whether two sealed ones are the same" = seal ~secret "ada" <> seal ~secret "ada" && not (Hunt_unit.contains (seal ~secret "ada") (to_url "ada"))

let%test "a token can stand in a URL, a header and a cookie" =
  let fits token = String.for_all (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' -> true | _ -> false) token in
  let text = String.init 256 Char.chr in
  fits (sign ~secret ~valid_for:1. text) && fits (seal ~secret text) && fits (fresh ()) && String.length (fresh ()) = 24 && fresh () <> fresh ()

let unseal ~secret token =
  match of_url token with
  | Some sealed when String.length sealed > salt ->
    Mirage_crypto.Chacha20.authenticate_decrypt ~key:(key ~secret (String.sub sealed 0 salt)) ~nonce (String.sub sealed salt (String.length sealed - salt))
  | _ -> None

let%prop "what is signed or sealed comes back, and says so only to who has the secret" = fun (text : string) ->
  verify ~secret (sign ~secret text) = Some text && unseal ~secret (seal ~secret text) = Some text
  && verify ~secret:"another" (sign ~secret text) = None && unseal ~secret:"another" (seal ~secret text) = None

let%prop "one byte that is changed, added or missing, and it is worth nothing" = fun (text : string) (at : int) ->
  List.for_all (fun (token, opened) ->
      let at = abs at mod String.length token in
      let changed = String.mapi (fun i c -> if i = at then if c = 'A' then 'B' else 'A' else c) token in
      opened changed = None && opened (token ^ "A") = None && opened (String.sub token 0 at) = None)
    [ (sign ~secret text, verify ~secret); (seal ~secret text, unseal ~secret) ]

let%test "what is no token" = List.for_all (fun token -> verify ~secret token = None && unseal ~secret token = None) [ ""; "."; ".."; "..."; "a"; "a.b"; "a.b.c.d"; "\000" ]
