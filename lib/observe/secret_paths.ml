type t = string list list

let none = []

let of_patterns patterns =
  List.map
    (fun pattern ->
      if not (String.starts_with ~prefix:"/" pattern) then invalid_arg (Printf.sprintf "a path begins with /, and %S does not" pattern);
      String.split_on_char '/' pattern)
    patterns

let is_secret part = String.length part > 1 && part.[0] = ':'

let rec fits pattern parts =
  match (pattern, parts) with
  | [], ([] | [ "" ]) | [ "*" ], _ :: _ -> true
  | asked :: pattern, part :: parts -> (asked = "*" || is_secret asked || asked = part) && fits pattern parts
  | _ -> false

let rec hidden pattern parts =
  match (pattern, parts) with
  | asked :: pattern, part :: parts -> (if is_secret asked && part <> "" then asked else part) :: hidden pattern parts
  | _, rest -> rest

let hide t path =
  if t = [] then path
  else
    let parts = String.split_on_char '/' path in
    match List.find_opt (fun pattern -> fits pattern parts) t with None -> path | Some pattern -> String.concat "/" (hidden pattern parts)

let hide_url t url =
  let until c url = match String.index_opt url c with Some i -> String.sub url 0 i | None -> url in
  let url = until '?' (until '#' url) in
  if t = [] then url
  else
    (* https://shop.example/invite/8f1c: the third stroke is the first of the path *)
    match String.split_on_char '/' url with
    | scheme :: "" :: host :: (_ :: _ as path) -> String.concat "/" [ scheme; ""; host ] ^ hide t ("/" ^ String.concat "/" path)
    | _ -> url

let%test "the parts with a name are hidden, and only where all others are the same" =
  let hide = hide (of_patterns [ "/invite/:token"; "/teams/*/join/:token"; "/shared/:token/*" ]) in
  hide "/invite/8f1c" = "/invite/:token" && hide "/invite/8f1c/" = "/invite/:token/" && hide "/teams/7/join/x" = "/teams/7/join/:token"
  && hide "/shared/8f1c/a/b.pdf" = "/shared/:token/a/b.pdf"
  && List.for_all (fun path -> hide path = path) [ "/"; "/invite"; "/invite/"; "/invite/a/b"; "/teams/7"; "/orders/8f1c" ]

let%test "an address that somebody came from has no query in a log" =
  let hide = hide_url (of_patterns [ "/invite/:token" ]) in
  hide "https://a.example/reset?token=8f1c#x" = "https://a.example/reset" && hide "http://localhost:4001/invite/8f1c" = "http://localhost:4001/invite/:token"
  && hide "https://a.example" = "https://a.example" && hide "about:client" = "about:client" && hide_url none "https://a.example/invite/8f1c?x" = "https://a.example/invite/8f1c"

let%test "a pattern is a path" = match of_patterns [ "invite/:token" ] with _ -> false | exception Invalid_argument _ -> true
