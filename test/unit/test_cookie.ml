(* Cookie. *)
open Cookie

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
