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

let%test "parse single"       = parse_header "sid=abc" = [("sid", "abc")]
let%test "parse multi"        = parse_header "a=1; b=2" = [("a", "1"); ("b", "2")]
let%test "parse no space"     = parse_header "a=1;b=2" = [("a", "1"); ("b", "2")]
let%test "parse quoted"       = parse_header {|k="val"|} = [("k", "val")]
let%test "parse empty val"    = parse_header "k=" = [("k", "")]
let%test "parse val with ="   = parse_header "k=a=b" = [("k", "a=b")]
let%test "parse empty header" = parse_header "" = []
let%test "parse blank segs"   = parse_header ";; a=1;; " = [("a", "1")]

(* robustness: the Cookie request header is attacker-controlled — parsing must never raise. *)
let%prop "parse_header never raises on arbitrary input" = fun (s : string) ->
  ignore (parse_header s); true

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

let%test "set-cookie basic" =
  let s = to_set_cookie ~name:"sid" ~value:"abc" () in
  String.length s > 0 && String.sub s 0 7 = "sid=abc"

let%test "set-cookie default path /" =
  let s = to_set_cookie ~name:"k" ~value:"v" () in
  Hunt_unit.contains s "Path=/"

let%test "set-cookie default SameSite=Lax" =
  let s = to_set_cookie ~name:"k" ~value:"v" () in
  Hunt_unit.contains s "SameSite=Lax"

let%test "set-cookie default HttpOnly" =
  let s = to_set_cookie ~name:"k" ~value:"v" () in
  Hunt_unit.contains s "HttpOnly"

let%test "set-cookie no Secure by default" =
  let s = to_set_cookie ~name:"k" ~value:"v" () in
  not (Hunt_unit.contains s "Secure")

let%test_unit "set-cookie full options" =
  let s = to_set_cookie ~name:"s" ~value:"v" ~path:"/app" ~domain:"example.com"
      ~max_age:3600 ~secure:true ~http_only:false ~same_site:Strict () in
  Hunt_unit.check "custom path"     (Hunt_unit.contains s "Path=/app");
  Hunt_unit.check "domain"          (Hunt_unit.contains s "Domain=example.com");
  Hunt_unit.check "max-age"         (Hunt_unit.contains s "Max-Age=3600");
  Hunt_unit.check "secure"          (Hunt_unit.contains s "Secure");
  Hunt_unit.check "SameSite=Strict" (Hunt_unit.contains s "SameSite=Strict");
  Hunt_unit.check "no HttpOnly"     (not (Hunt_unit.contains s "HttpOnly"))

let%test "set-cookie None implies Secure" =
  let s = to_set_cookie ~name:"k" ~value:"v" ~same_site:None_ () in
  Hunt_unit.contains s "Secure" && Hunt_unit.contains s "SameSite=None"

let%test_unit "no value says more than the cookie's value" =
  let refused what make = Hunt_unit.check what (match make () with (_ : string) -> false | exception Invalid_argument _ -> true) in
  refused "another attribute" (fun () -> to_set_cookie ~name:"theme" ~value:"dark; Domain=example.com" ());
  refused "another header" (fun () -> to_set_cookie ~name:"theme" ~value:"dark\r\nX: y" ());
  refused "a name with a value in it" (fun () -> to_set_cookie ~name:"a=b" ~value:"c" ());
  refused "no name" (fun () -> to_set_cookie ~name:"" ~value:"c" ());
  refused "a path" (fun () -> to_set_cookie ~name:"a" ~value:"c" ~path:"/; Secure" ());
  Hunt_unit.check "what browsers take is taken" (Hunt_unit.contains (to_set_cookie ~name:"a" ~value:{|{"b": 1, "c": "d"}|} ()) {|a={"b": 1, "c": "d"}; Path=/|})
