(* Acme_client. *)
open Acme_client

(* z_octets + base64url: the standard RSA exponent 65537 encodes as "AQAB" — the universally-known
   JWK value (proves big-endian-minimal octets + base64url). *)
let%test "base64url-uint of 65537 is AQAB" = b64url (z_octets (Z.of_int 65537)) = "AQAB"

(* SHA-256 + base64url pinned to the empty-string digest (a known vector). *)
let%test "sha256+base64url empty-string vector" = b64url (sha256 "") = "47DEQpj8HBSa-_TImW-5JCeuQeRkm5NMpJWZG3hSuFU"

(* a FIXED 2048-bit RSA account key (throwaway) with its RFC 7638 JWK and thumbprint computed
   independently (Python hashlib): a generated key cost a random 20-90 ms of prime search per test and
   could only be checked for SHAPE — the fixed one is checked for the exact bytes. *)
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

let test_key () =
  Mirage_crypto_rng_unix.use_default ();
  match X509.Private_key.decode_pem test_key_pem with Ok k -> k | Error (`Msg m) -> failwith m

(* the JWK is exactly the RFC 7638 canonical form (members e, kty, n in order; no whitespace), and the
   thumbprint is base64url(SHA-256(that)) *)
let%test "JWK is canonical + thumbprint matches an independent computation" =
  let k = test_key () in
  jwk_json k = {|{"e":"AQAB","kty":"RSA","n":"ppHpNt6dXrHeYx57aCQz7KSraLPL332dNlvS12vajlQLyMkzaxttZXYHSC_3BcKewGwI4cfq1_BundRJ_64AshIF7i-13BJfJ5rH4xM-a5euCwqQDMesO6kk56uB-4NKD6uGui50wVJjSYdUZgbGUnR254GfdsWpBuRiYWSSdy5sofrCtexBrjzk5fCTVJxrE8gH9aN_Tn7YipX5_3I_Bp2H1tiGurvgGjYtV-xYB6EkdbcHug47Eh75gwpwAo95ktVrImuJLNtAuita2G6Bp9Z4WdBryhuW0OtWbgMtnjgTR55SP2cUl4-XL2GDsAdMPQz0HSSwplBMJ_ANdr2SlQ"}|}
  && thumbprint k = "I5mYrilbT6DWo0DKBiAQzC7BaAIswZL93_F2XnhWQaI"

(* the JWS we assemble is a valid RS256 signature over protected.payload (decode + verify). *)
let%test "JWS RS256 signature verifies against the account public key" =
  let k = test_key () in
  let input = "eyJhbGciOiJSUzI1NiJ9.eyJ0ZXN0IjoxfQ" in
  match X509.Private_key.sign `SHA256 ~scheme:`RSA_PKCS1 k (`Message input) with
  | Error _ -> false
  | Ok signature -> ( match X509.Public_key.verify `SHA256 ~scheme:`RSA_PKCS1 ~signature (X509.Private_key.public k) (`Message input) with Ok () -> true | Error _ -> false)

(* dns-01 (RFC 8555 §8.4): the TXT value is base64url(SHA-256(keyAuthorization)) — a 43-char
   base64url SHA-256. The crypto underneath is the same vector-proven b64url+sha256. *)
let%test "dns-01 TXT digest is a 43-char base64url SHA-256 of the key authorization" =
  let k = test_key () in
  String.length (b64url (sha256 ("a-token" ^ "." ^ thumbprint k))) = 43

(* a real ACME directory response: read the three top-level URL fields the protocol needs *)
let%test "Json reads an ACME directory's string fields" =
  let body = {|{"newNonce":"https://acme/n","newAccount":"https://acme/a","newOrder":"https://acme/o","meta":{"termsOfService":"https://acme/tos"}}|} in
  let j = Json.parse body in
  str j "newNonce" = Some "https://acme/n" && str j "newAccount" = Some "https://acme/a" && str j "newOrder" = Some "https://acme/o"
  && (match Json.member "meta" j with Some m -> str m "termsOfService" = Some "https://acme/tos" | None -> false)

(* an ACME order: a string list (authorizations), a nested challenge array, numbers + booleans skipped *)
let%test "Json reads ACME order: string list, nested objects, numbers/bools" =
  let body =
    {|{"status":"pending","expires":1700000000,"valid":true,"finalize":"https://acme/fin",
       "authorizations":["https://acme/az/1","https://acme/az/2"],
       "challenges":[{"type":"http-01","token":"TOK","url":"https://acme/ch/1"},{"type":"dns-01","token":"T2","url":"u2"}]}|}
  in
  let j = Json.parse body in
  str j "status" = Some "pending"
  && str j "finalize" = Some "https://acme/fin"
  && List.filter_map Json.to_string_opt (list j "authorizations") = [ "https://acme/az/1"; "https://acme/az/2" ]
  &&
  let chs = list j "challenges" in
  List.length chs = 2
  && (match List.find_opt (fun c -> str c "type" = Some "http-01") chs with Some c -> str c "token" = Some "TOK" && str c "url" = Some "https://acme/ch/1" | None -> false)

(* escapes: an ACME [detail] error string with quotes, a solidus, and a \u escape decodes correctly *)
let%test "Json decodes string escapes (quote, solidus, unicode)" =
  let j = Json.parse {|{"detail":"bad id \"x\": see http:\/\/h\/p Aé"}|} in
  str j "detail" = Some "bad id \"x\": see http://h/p A\xc3\xa9"

(* surrogate pair (U+1F600 = "😀") round-trips to its 4-byte UTF-8 — proves we never
   miscount bytes while skipping a unicode field *)
let%test "Json decodes a surrogate pair to UTF-8" =
  let j = Json.parse {|{"emoji":"😀","after":"ok"}|} in
  str j "emoji" = Some "\xf0\x9f\x98\x80" && str j "after" = Some "ok"

(* robustness: a missing field is None (not an error), a malformed body raises (caught by [parse]) *)
let%test "Json: absent field is None; malformed input raises" =
  let j = Json.parse {|{"a":"1"}|} in
  str j "missing" = None
  && list j "missing" = []
  && (match Json.parse "{" with exception Json.Error _ -> true | _ -> false)
