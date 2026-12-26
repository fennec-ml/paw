(* The page that a request comes from. A browser sends the cookies of a host along with it, whosoever page that is. *)

type rule = Exactly of string | Host of Host_pattern.t

(* "https://app.example.com:8443". A page without a place of its own has "null" *)
let host origin =
  let rec from i = if i + 3 > String.length origin then None else if String.sub origin i 3 = "://" then Some (i + 3) else from (i + 1) in
  match from 0 with
  | Some i when not (String.contains_from origin i '/') -> Some (Host_pattern.normalize (String.sub origin i (String.length origin - i)))
  | _ -> None

let%test "its host" =
  List.map host [ "https://App.example.com:8443"; "http://[::1]:3000"; "capacitor://localhost"; "null"; "" ]
  = [ Some "app.example.com"; Some "[::1]"; Some "localhost"; None; None ]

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

let%test "among those that are named" =
  let ours = List.map rule [ "*.example.com"; "localhost" ] in
  List.for_all (is_among ours) [ "https://a.example.com"; "https://a.b.example.com:1"; "http://localhost:3000" ]
  && not (List.exists (is_among ours) [ "https://example.com"; "https://a.example.com.evil.com"; "https://evil.com/a.example.com"; "null"; "" ])
  && List.for_all (is_among [ Host Any ]) [ "https://evil.com"; "null" ]

let%test "one place alone" =
  let ours = [ rule "https://App.example.com" ] in
  is_among ours "https://app.example.com" && not (List.exists (is_among ours) [ "http://app.example.com"; "https://app.example.com:8443"; "null" ])

let of_request (req : Http.request) = Headers.get req.headers "origin"
