(* Responder. *)
open Responder
module H = Http
module Sem = Http_semantics

let%test "content_type_of: explicit ct" =
  content_type_of { H.status = 200; headers = [("content-type", "text/html")]; body = "" } = "text/html"

let%test "content_type_of: missing ct" =
  content_type_of { H.status = 200; headers = []; body = "" } = "application/octet-stream"

let%test "body_etag: quoted" =
  let e = body_etag "hello" in
  String.length e > 2 && e.[0] = '"' && e.[String.length e - 1] = '"'

let%test "body_etag: deterministic" =
  body_etag "hello" = body_etag "hello"

let%test "body_etag: different bodies differ" =
  body_etag "hello" <> body_etag "world"

let%test "set_header: adds header"   = has_header (set_header [] "X-Foo" "bar") "X-Foo"
let%test "has_header: missing"       = not (has_header [] "X-Foo")
let%test "set_header: replaces ci"   =
  let h = set_header [("content-type", "text/plain")] "Content-Type" "text/html" in
  Sem.header h "content-type" = Some "text/html"

let%test_unit "finalize: adds ETag and Content-Length" =
  let req = H.make_request ~meth:H.GET ~path:"/" () in
  let resp = { H.status = 200; headers = [("content-type", "text/plain")]; body = "hi" } in
  let r = finalize ~now:0.0 ~req resp in
  Hunt_unit.check "has ETag" (has_header r.H.headers "etag");
  Hunt_unit.check "has Content-Length" (has_header r.H.headers "content-length");
  Hunt_unit.check_eq "Content-Length" ~expected:"2" ~got:(Option.get (Sem.header r.H.headers "content-length"))

let%test_unit "finalize: HEAD returns empty body with headers" =
  let req = H.make_request ~meth:H.HEAD ~path:"/" () in
  let resp = { H.status = 200; headers = [("content-type", "text/plain")]; body = "hi" } in
  let r = finalize ~now:0.0 ~req resp in
  Hunt_unit.check "body is empty" (r.H.body = "");
  Hunt_unit.check "has Content-Length" (has_header r.H.headers "content-length")

let%test "finalize: preserves existing ETag" =
  let req = H.make_request ~meth:H.GET ~path:"/" () in
  let resp = { H.status = 200; headers = [("ETag", "\"custom\"")]; body = "x" } in
  let r = finalize ~now:0.0 ~req resp in
  Sem.header r.H.headers "etag" = Some "\"custom\""

let%test "finalize: small body not compressed" =
  let req = H.make_request ~meth:H.GET ~path:"/" ~headers:[("accept-encoding", "gzip")] () in
  let resp = { H.status = 200; headers = [("content-type", "text/html")]; body = "tiny" } in
  let r = finalize ~now:0.0 ~req resp in
  Sem.header r.H.headers "content-encoding" = None

let%test "finalize: Date header present" =
  let req = H.make_request ~meth:H.GET ~path:"/" () in
  let resp = { H.status = 200; headers = []; body = "" } in
  let r = finalize ~now:0.0 ~req resp in
  has_header r.H.headers "date"

let%test "an error status with no body says what it is; a body or a success is left alone" =
  let req = H.make_request ~meth:H.GET ~path:"/" () in
  let fin r = finalize ~req r in
  let r = fin (H.text ~status:403 "") in
  r.H.body = "403 Forbidden" && Sem.header r.H.headers "content-type" = Some "text/plain; charset=utf-8"
  && (fin (H.text ~status:403 "nope")).H.body = "nope"
  && (fin (H.text ~status:204 "")).H.body = ""
  && (finalize ~req:(H.make_request ~meth:H.HEAD ~path:"/" ()) (H.text ~status:401 "")).H.body = ""

let%test_unit "an answer without a body has nothing that speaks of one, and keeps all else" =
  let req headers = H.make_request ~meth:H.GET ~path:"/" ~headers () in
  let page = H.html ~headers:[ ("Set-Cookie", "flash=; Max-Age=0"); ("Access-Control-Allow-Origin", "https://a.com") ] "<p>Saved</p>" in
  let etag = Option.get (Headers.get (finalize ~req:(req []) page).headers "etag") in
  let again (resp : H.response) = finalize ~req:(req [ ("If-None-Match", etag) ]) resp in
  let speaks_of_a_body (r : H.response) = r.body <> "" || List.exists (Headers.mem r.headers) [ "content-length"; "content-type"; "content-encoding" ] in
  let r = again page in
  Hunt_unit.check "not modified" (r.status = 304 && not (speaks_of_a_body r) && Headers.get r.headers "etag" = Some etag && Headers.mem r.headers "date");
  Hunt_unit.check "its cookie goes along" (Headers.get r.headers "set-cookie" = Some "flash=; Max-Age=0" && Headers.mem r.headers "access-control-allow-origin");
  Hunt_unit.check "what is not there stays a 404" ((again { page with status = 404 }).status = 404);
  let r = finalize ~req:(req []) (H.json ~status:204 {|{"ok":true}|}) in
  Hunt_unit.check "a 204 has none, whatever the app says" (r.status = 204 && not (speaks_of_a_body r))

let%test_unit "a cache is told all that an answer depends on" =
  let req = H.make_request ~meth:H.GET ~path:"/" ~headers:[ ("accept-encoding", "gzip") ] () in
  let vary headers = Headers.get_all (finalize ~req (H.json ~headers (String.make 5000 'x'))).headers "vary" in
  Hunt_unit.check "the encoding" (vary [] = [ "Accept-Encoding" ]);
  Hunt_unit.check "and what the paws have said" (vary [ ("Vary", "Origin"); ("vary", "Cookie") ] = [ "Origin, Cookie, Accept-Encoding" ])
