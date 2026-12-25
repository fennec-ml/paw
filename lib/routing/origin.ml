(* The page that a request comes from. A browser sends the cookies of a host along with it, whosoever page that is. *)

let pattern origin = match Host_pattern.of_string origin with Ok pattern -> pattern | Error why -> invalid_arg why

(* "https://app.example.com:8443". A page without a place of its own has "null" *)
let host origin =
  let rec from i = if i + 3 > String.length origin then None else if String.sub origin i 3 = "://" then Some (i + 3) else from (i + 1) in
  match from 0 with
  | Some i when not (String.contains_from origin i '/') -> Some (Host_pattern.normalize (String.sub origin i (String.length origin - i)))
  | _ -> None

let is_among origins origin =
  let its_host = host origin in
  List.exists (function Host_pattern.Any -> true | pattern -> Option.fold its_host ~none:false ~some:(fun host -> Host_pattern.matches pattern ~host)) origins

let of_request (req : Http.request) = Headers.get req.headers "origin"
