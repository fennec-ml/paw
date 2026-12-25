(* Accepts. *)
open Accepts

module H = Http

let req_ ?accept () = H.make_request ~meth:H.GET ~path:"/" ~headers:(match accept with Some a -> [ ("accept", a) ] | None -> []) ()
let conn_ ?accept () = Conn.make (req_ ?accept ())
let declined c = Conn.resp c = None
let status_ c = (Option.value (Conn.resp c) ~default:(H.text ~status:200 "")).H.status

let%test "no Accept header passes" = declined (make [ "application/json" ] (conn_ ()))
let%test "*/* passes" = declined (make [ "application/json" ] (conn_ ~accept:"*/*" ()))
let%test "exact match passes" = declined (make [ "application/json" ] (conn_ ~accept:"application/json" ()))
let%test "type/* match passes" = declined (make [ "application/json" ] (conn_ ~accept:"application/*" ()))
let%test "no match is 406" = status_ (make [ "application/json" ] (conn_ ~accept:"text/html" ())) = 406
let%test "q=0 refusal is 406" = status_ (make [ "application/json" ] (conn_ ~accept:"application/json;q=0" ())) = 406
let%test "one of many matches passes" = declined (make [ "application/json" ] (conn_ ~accept:"text/html, application/json;q=0.9, */*;q=0.1" ()))
let%test "first wins on offered list" = declined (make [ "text/html"; "application/json" ] (conn_ ~accept:"application/json" ()))
let%test "the more exact range has the last word" =
  status_ (make [ "text/html" ] (conn_ ~accept:"*/*, text/html;q=0" ())) = 406 && declined (make [ "text/plain" ] (conn_ ~accept:"text/html;q=0, */*" ()))
let%test "large and small letters are the same" = declined (make [ "application/json" ] (conn_ ~accept:"Application/JSON" ()))
