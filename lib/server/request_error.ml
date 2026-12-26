(* What goes wrong with a request, and the answers to it. *)

type t =
  | Handler_exception of exn * Http.request
  | Handler_timeout of Http.request
  | No_route of Http.request
  | Method_not_allowed of Http.request * Http.meth list
  | Refused of int * Http.request

(* HEAD where GET is, and OPTIONS everywhere: the server answers these by itself *)
let allow declared =
  let has m = List.mem m declared in
  let known = List.filter (fun (m : Http.meth) -> has m || (m = HEAD && has GET) || m = OPTIONS) [ Http.GET; HEAD; POST; PUT; PATCH; DELETE; OPTIONS ] in
  let others = List.filter (function Http.Other _ -> true | _ -> false) declared in
  String.concat ", " (List.map Http.string_of_meth (known @ others))

let%test "allow adds HEAD for GET and always OPTIONS, canonical order" = allow [ Http.POST; Http.GET ] = "GET, HEAD, POST, OPTIONS"
let%test "allow: a lone POST gains OPTIONS but not HEAD" = allow [ Http.POST ] = "POST, OPTIONS"

let status = function Handler_exception _ -> 500 | Handler_timeout _ -> 503 | No_route _ -> 404 | Method_not_allowed _ -> 405 | Refused (status, _) -> status
let headers = function Method_not_allowed (_, declared) -> [ ("allow", allow declared) ] | _ -> []

let as_text what =
  let status = status what in
  Http.text ~status ~headers:(headers what) (Http.reason_phrase status)

let as_json what =
  let status = status what in
  Http.respond ~status ~headers:(headers what) ~content_type:"application/json; charset=utf-8"
    (Printf.sprintf {|{"error":"%s","status":%d}|} (Http.escape_json (Http.reason_phrase status)) status)

let%fixture jreq () = Http.make_request ~meth:Http.GET ~path:"/" ()

let%test "as_json: 404 is JSON" =
  let r = as_json (No_route (jreq ())) in
  r.Http.status = 404 && Hunt_unit.contains r.Http.body {|"error":"Not Found"|} && Hunt_unit.contains r.Http.body {|"status":404|} && Headers.get r.Http.headers "content-type" = Some "application/json; charset=utf-8"

let%test "as_json: 405 stays JSON and keeps Allow" =
  let r = as_json (Method_not_allowed ((jreq ()), [ Http.GET ])) in
  r.Http.status = 405 && Headers.get r.Http.headers "allow" = Some "GET, HEAD, OPTIONS" && Hunt_unit.contains r.Http.body {|"status":405|}

let no_answer ~on_error (req : Http.request) = function
  | [] -> on_error (No_route req)
  | declared when req.meth = OPTIONS -> { Http.status = 204; headers = [ ("allow", allow declared) ]; body = "" }
  | declared ->
    let (resp : Http.response) = on_error (Method_not_allowed (req, declared)) in
    if Headers.mem resp.headers "allow" then resp else { resp with headers = ("allow", allow declared) :: resp.headers }

let%fixture amiss ?(meth = Http.GET) allowed = no_answer ~on_error:as_text (Http.make_request ~meth ~path:"/x" ()) allowed
let%test "empty allowed → 404 (path absent)" = (amiss []).Http.status = 404
let%test "wrong method on an existing path → 405" = (amiss ~meth:Http.DELETE [ Http.GET; Http.POST ]).Http.status = 405
let%test "405 carries the Allow header" = Headers.get (amiss ~meth:Http.DELETE [ Http.GET ]).Http.headers "allow" = Some "GET, HEAD, OPTIONS"

let%test "OPTIONS on an existing path → automatic 204 + Allow" =
  let r = amiss ~meth:Http.OPTIONS [ Http.GET; Http.POST ] in
  r.Http.status = 204 && Headers.get r.Http.headers "allow" = Some "GET, HEAD, POST, OPTIONS"

let%test "OPTIONS on an absent path is still a 404" = (amiss ~meth:Http.OPTIONS []).Http.status = 404

let%test_unit "a custom on_error 405 is backstopped with Allow" =
  let on_error = function Method_not_allowed _ -> Http.text ~status:405 "nope" | e -> as_text e in
  let r = no_answer ~on_error (Http.make_request ~meth:Http.PUT ~path:"/x" ()) [ Http.GET ] in
  Hunt_unit.check "body is the custom one" (r.Http.body = "nope");
  Hunt_unit.check "Allow stamped by the server" (Headers.get r.Http.headers "allow" = Some "GET, HEAD, OPTIONS")
