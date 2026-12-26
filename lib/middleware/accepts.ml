(* What a client can read (RFC 9110 §12.5.1). *)

(* "text/*;q=0.5" is ("text", "*", 0.5) *)
let range entry =
  match String.split_on_char ';' (String.lowercase_ascii entry) with
  | [] -> None
  | media :: parameters ->
    let quality parameter = match String.split_on_char '=' (String.trim parameter) with [ "q"; q ] -> float_of_string_opt (String.trim q) | _ -> None in
    let q = Option.value (List.find_map quality parameters) ~default:1. in
    ( match String.split_on_char '/' (String.trim media) with [ kind; one ] -> Some (kind, one, q) | _ -> None)

(* the most exact range that a type is in says whether it is wanted: "text/html;q=0, */*" is everything but HTML *)
let is_wanted ranges offered =
  let its_kind, its_one = match String.split_on_char '/' offered with [ kind; one ] -> (kind, one) | _ -> (offered, "") in
  let find want = List.find_map (fun (kind, one, q) -> if (kind, one) = want then Some q else None) ranges in
  let ( ||| ) found next = match found with Some _ -> found | None -> next () in
  let q = find (its_kind, its_one) ||| (fun () -> find (its_kind, "*")) ||| fun () -> find ("*", "*") in
  Option.value q ~default:0. > 0.

let make offered : Pipeline.t =
  let offered = List.map String.lowercase_ascii offered in
  fun c ->
    match String.concat "," (Conn.req_headers c "accept") with
    | "" -> c
    | accept ->
      let ranges = List.filter_map range (String.split_on_char ',' accept) in
      if List.exists (is_wanted ranges) offered then c else Conn.text ~status:406 c "Not Acceptable"

let%fixture req ?accept () = Http.make_request ~meth:Http.GET ~path:"/" ~headers:(match accept with Some a -> [ ("accept", a) ] | None -> []) ()
let%fixture conn ?accept () = Conn.make (req ?accept ())
let%fixture declined c = Conn.resp c = None
let%fixture status c = (Option.value (Conn.resp c) ~default:(Http.text ~status:200 "")).Http.status
let%test "no Accept header passes" = declined (make [ "application/json" ] (conn ()))
let%test "*/* passes" = declined (make [ "application/json" ] (conn ~accept:"*/*" ()))
let%test "exact match passes" = declined (make [ "application/json" ] (conn ~accept:"application/json" ()))
let%test "type/* match passes" = declined (make [ "application/json" ] (conn ~accept:"application/*" ()))
let%test "no match is 406" = status (make [ "application/json" ] (conn ~accept:"text/html" ())) = 406
let%test "q=0 refusal is 406" = status (make [ "application/json" ] (conn ~accept:"application/json;q=0" ())) = 406
let%test "one of many matches passes" = declined (make [ "application/json" ] (conn ~accept:"text/html, application/json;q=0.9, */*;q=0.1" ()))
let%test "first wins on offered list" = declined (make [ "text/html"; "application/json" ] (conn ~accept:"application/json" ()))

let%test "the more exact range has the last word" =
  status (make [ "text/html" ] (conn ~accept:"*/*, text/html;q=0" ())) = 406 && declined (make [ "text/plain" ] (conn ~accept:"text/html;q=0, */*" ()))

let%test "large and small letters are the same" = declined (make [ "application/json" ] (conn ~accept:"Application/JSON" ()))
