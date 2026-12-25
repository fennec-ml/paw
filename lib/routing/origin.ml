(* The page that a request comes from. A browser sends the cookies of a host along with it, whosoever page that is. *)

type rule = Exactly of string | Host of Host_pattern.t

(* "https://app.example.com:8443". A page without a place of its own has "null" *)
let host origin =
  let rec from i = if i + 3 > String.length origin then None else if String.sub origin i 3 = "://" then Some (i + 3) else from (i + 1) in
  match from 0 with
  | Some i when not (String.contains_from origin i '/') -> Some (Host_pattern.normalize (String.sub origin i (String.length origin - i)))
  | _ -> None

let rule text =
  if host text <> None then Exactly (String.lowercase_ascii text)
  else match Host_pattern.of_string text with Ok pattern -> Host pattern | Error why -> invalid_arg why

let to_string = function Exactly one -> one | Host pattern -> Host_pattern.to_string pattern

let is_among rules origin =
  let its_host = host origin in
  let is = function
    | Exactly one -> one = String.lowercase_ascii origin
    | Host Any -> true
    | Host pattern -> Option.fold its_host ~none:false ~some:(fun host -> Host_pattern.matches pattern ~host)
  in
  List.exists is rules

let of_request (req : Http.request) = Headers.get req.headers "origin"
