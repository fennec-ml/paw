(* Http. *)
open Http

let%test "meth GET"           = meth_of_string "GET" = GET
let%test "meth POST"          = meth_of_string "POST" = POST
let%test "meth PATCH"         = meth_of_string "PATCH" = PATCH
let%test "meth unknown"       = meth_of_string "BREW" = Other "BREW"
let%test "meth empty"         = meth_of_string "" = Other ""
let%test "meth case-sensitive" = meth_of_string "get" = Other "get"
let%test "meth round-trips"   = string_of_meth (meth_of_string "DELETE") = "DELETE"

let%test "reason 200" = reason_phrase 200 = "OK"
let%test "reason 201" = reason_phrase 201 = "Created"
let%test "reason 404" = reason_phrase 404 = "Not Found"
let%test "reason 422" = reason_phrase 422 = "Unprocessable Entity"
let%test "reason 429" = reason_phrase 429 = "Too Many Requests"
let%test "reason unknown" = reason_phrase 999 = ""

let%test "json status"        = (json ~status:201 ~headers:[("x","y")] "{}").status = 201
let%test "json ct"            = List.assoc "content-type" (json ~status:201 ~headers:[("x","y")] "{}").headers = "application/json"
let%test "json extra header"  = List.mem ("x","y") (json ~status:201 ~headers:[("x","y")] "{}").headers
let%test "text default 200"   = (text "hi").status = 200
let%test "html ct"            = List.assoc "content-type" (html "x").headers = "text/html; charset=utf-8"

let%test "a text stays as it is" = utf_8 "Grüße 🦊" = "Grüße 🦊"
let%test "U+FFFD stands for bytes that are no letter" = utf_8 "a\xffb\xc3" = "a\u{FFFD}b\u{FFFD}"

let%test "decode %20"         = percent_decode "a%20b" = "a b"
let%test "decode +"           = percent_decode "a+b" = "a b"
let%test "decode utf-8"       = percent_decode "%C3%A9" = "\xc3\xa9"
let%test "decode no-op"       = percent_decode "plain" = "plain"
let%test "decode lone %"      = percent_decode "100%" = "100%"
let%test "decode bad hex"     = percent_decode "%ZZ" = "%ZZ"

let%test "query empty"        = parse_query "" = []
let%test "query single"       = parse_query "a=1" = [("a", "1")]
let%test "query multi"        = parse_query "a=1&b=2" = [("a", "1"); ("b", "2")]
let%test "query flag"         = parse_query "debug" = [("debug", "")]
let%test "query decode +"     = parse_query "q=hello+world" = [("q", "hello world")]
let%test "query decode %"     = parse_query "q=%C3%A9" = [("q", "\xc3\xa9")]
let%test "query empty val"    = parse_query "k=" = [("k", "")]
let%test "query trailing &"   = parse_query "a=1&" = [("a", "1")]
let%test "query leading &"    = parse_query "&a=1" = [("a", "1")]
let%test "query skip &&"      = parse_query "a=1&&b=2" = [("a", "1"); ("b", "2")]
let%test "query value with =" = parse_query "a=1=2" = [("a", "1=2")]
let%test "query only &"       = parse_query "&&&" = []
let%test "query %20 in value" = parse_query "q=John%20Doe" = [("q", "John Doe")]
let%test "query decoded key"  = parse_query "a%2Bb=1" = [("a+b", "1")]

let%test "split no query"     = split_target "/path" = (None, "/path", "")
let%test "split with query"   = split_target "/p?a=1" = (None, "/p", "a=1")
let%test "split empty query"  = split_target "/p?" = (None, "/p", "")
let%test "split root"         = split_target "/" = (None, "/", "")
let%test "split empty"        = split_target "" = (None, "", "")
let%test "split double ?"     = split_target "/p?a?b" = (None, "/p", "a?b")
let%test "split query only"   = split_target "?x=1" = (None, "", "x=1")
let%test "split an address"   =
  split_target "http://example.com:8080//p?a=http://b/" = (Some "example.com:8080", "//p", "a=http://b/")
  && split_target "HTTPS://me:pw@example.com?a=1" = (Some "example.com", "", "a=1") && split_target "http://example.com" = (Some "example.com", "", "")

let%test "a request has the one form of its path, and what the client wrote beside it" =
  let r = make_request ~meth:GET ~path:"//admin/./users/%35/" () in
  r.path = "/admin/users/5" && r.raw_path = "//admin/./users/%35/" && (make_request ~meth:GET ~path:"" ()).path = "/"

let%test "whatever a text has in it, it is JSON" = escape_json "a\"b\\c\nd\te\001f\127\xffg" = {|a\"b\\c\nd\te\u0001f\u007f|} ^ "\u{fffd}g"
let%test "a text in a page is a text" = escape_html {|<a href='x'>"R&D"</a>|} = "&lt;a href=&#39;x&#39;&gt;&quot;R&amp;D&quot;&lt;/a&gt;"
let%test "what has nothing to escape is not copied" = let text = "Grüße" in escape_html text == text
