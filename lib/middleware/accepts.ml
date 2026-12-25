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
