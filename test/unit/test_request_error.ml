(* Request_error. *)
open Request_error
module CH = Http

let jreq_ = CH.make_request ~meth:CH.GET ~path:"/" ()
let%test "as_json: 404 is JSON" =
  let r = as_json (No_route jreq_) in
  r.CH.status = 404 && Support.contains r.CH.body {|"error":"Not Found"|} && Support.contains r.CH.body {|"status":404|} && Headers.get r.CH.headers "content-type" = Some "application/json; charset=utf-8"
let%test "as_json: 405 stays JSON and keeps Allow" =
  let r = as_json (Method_not_allowed (jreq_, [ CH.GET ])) in
  r.CH.status = 405 && Headers.get r.CH.headers "allow" = Some "GET, HEAD, OPTIONS" && Support.contains r.CH.body {|"status":405|}

let amiss_ ?(meth = CH.GET) allowed = no_answer ~on_error:as_text (CH.make_request ~meth ~path:"/x" ()) allowed
let%test "allow adds HEAD for GET and always OPTIONS, canonical order" = allow [ CH.POST; CH.GET ] = "GET, HEAD, POST, OPTIONS"
let%test "allow: a lone POST gains OPTIONS but not HEAD" = allow [ CH.POST ] = "POST, OPTIONS"
let%test "empty allowed → 404 (path absent)" = (amiss_ []).CH.status = 404
let%test "wrong method on an existing path → 405" = (amiss_ ~meth:CH.DELETE [ CH.GET; CH.POST ]).CH.status = 405
let%test "405 carries the Allow header" = Headers.get (amiss_ ~meth:CH.DELETE [ CH.GET ]).CH.headers "allow" = Some "GET, HEAD, OPTIONS"
let%test "OPTIONS on an existing path → automatic 204 + Allow" =
  let r = amiss_ ~meth:CH.OPTIONS [ CH.GET; CH.POST ] in
  r.CH.status = 204 && Headers.get r.CH.headers "allow" = Some "GET, HEAD, POST, OPTIONS"
let%test "OPTIONS on an absent path is still a 404" = (amiss_ ~meth:CH.OPTIONS []).CH.status = 404
let%test_unit "a custom on_error 405 is backstopped with Allow" =
  let on_error = function Method_not_allowed _ -> CH.text ~status:405 "nope" | e -> as_text e in
  let r = no_answer ~on_error (CH.make_request ~meth:CH.PUT ~path:"/x" ()) [ CH.GET ] in
  Hunt_unit.check "body is the custom one" (r.CH.body = "nope");
  Hunt_unit.check "Allow stamped by the server" (Headers.get r.CH.headers "allow" = Some "GET, HEAD, OPTIONS")
