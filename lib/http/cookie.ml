(* Cookies: what a browser sends, and what it is told to keep (RFC 6265). *)

type same_site = Strict | Lax | None_

let same_site_to_string = function Strict -> "Strict" | Lax -> "Lax" | None_ -> "None"

let parse_header header =
  let without_quotes value =
    let n = String.length value in
    if n >= 2 && value.[0] = '"' && value.[n - 1] = '"' then String.sub value 1 (n - 2) else value
  in
  let cookie text =
    match (String.trim text, String.index_opt text '=') with
    | "", _ -> None
    | name, None -> Some (name, "")
    | _, Some i -> (
      let value = without_quotes (String.trim (String.sub text (i + 1) (String.length text - i - 1))) in
      match String.trim (String.sub text 0 i) with "" -> None | name -> Some (name, value))
  in
  List.filter_map cookie (String.split_on_char ';' header)

let to_set_cookie ~name ~value ?(path = "/") ?domain ?max_age ?expires ?(secure = false) ?(http_only = true) ?(same_site = Lax) () =
  let check what text fits =
    if not (String.for_all fits text) then
      invalid_arg (Printf.sprintf "Cookie: %S cannot be the %s of a cookie. Http.percent_encode makes of any text one that can." text what)
  in
  let is_plain c = c <> ';' && Char.code c >= 0x20 && Char.code c <> 0x7f in
  check "name" name (fun c -> is_plain c && not (String.contains " \",/:<=>?@[\\]{}()" c));
  if name = "" then invalid_arg "Cookie: it needs a name";
  check "value" value is_plain;
  check "path" path is_plain;
  Option.iter (fun domain -> check "domain" domain is_plain) domain;
  let its what = Option.fold ~none:"" ~some:(fun value -> "; " ^ what ^ "=" ^ value) in
  String.concat ""
    [ name; "="; value;
      its "Path" (if path = "" then None else Some path);
      its "Domain" domain;
      its "Max-Age" (Option.map string_of_int max_age);
      its "Expires" (Option.map Http_date.format expires);
      "; SameSite="; same_site_to_string same_site;
      (* browsers keep no other one that all pages send along *)
      (if secure || same_site = None_ then "; Secure" else "");
      (if http_only then "; HttpOnly" else "") ]
