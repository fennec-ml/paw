(* Token. *)
open Token

let secret = "a-stable-server-secret"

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

let%test "one is good for as long as it says" =
  verify ~secret (sign ~secret ~valid_for:60. "ada") = Some "ada" && verify ~secret (sign ~secret ~valid_for:(-60.) "ada") = None

let%test "its time cannot be taken off" =
  match String.split_on_char '.' (sign ~secret ~valid_for:(-60.) "ada") with [ text; _; mac ] -> verify ~secret (text ^ "." ^ mac) = None | _ -> false

let%test "nobody sees whether two sealed ones are the same" = seal ~secret "ada" <> seal ~secret "ada" && not (Hunt_unit.contains (seal ~secret "ada") (to_url "ada"))

let%test "a token can stand in a URL, a header and a cookie" =
  let fits token = String.for_all (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' -> true | _ -> false) token in
  let text = String.init 256 Char.chr in
  fits (sign ~secret ~valid_for:1. text) && fits (seal ~secret text) && fits (fresh ()) && String.length (fresh ()) = 24 && fresh () <> fresh ()

let%test "the same, or not" = same "" "" && same "ada" "ada" && not (same "ada" "adb" || same "ada" "ad" || same "" "a")

(* RFC 4231, test case 2 *)
let%test "HMAC-SHA256" = Digestif.SHA256.(to_hex (of_raw_string (mac ~secret:"Jefe" "what do ya want for nothing?"))) = "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
