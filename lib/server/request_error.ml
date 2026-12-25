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

let status = function Handler_exception _ -> 500 | Handler_timeout _ -> 503 | No_route _ -> 404 | Method_not_allowed _ -> 405 | Refused (status, _) -> status
let headers = function Method_not_allowed (_, declared) -> [ ("allow", allow declared) ] | _ -> []

let as_text what =
  let status = status what in
  Http.text ~status ~headers:(headers what) (Http.reason_phrase status)

let as_json what =
  let status = status what in
  Http.respond ~status ~headers:(headers what) ~content_type:"application/json; charset=utf-8"
    (Printf.sprintf {|{"error":"%s","status":%d}|} (Access.json_escape (Http.reason_phrase status)) status)

let no_answer ~on_error (req : Http.request) = function
  | [] -> on_error (No_route req)
  | declared when req.meth = OPTIONS -> { Http.status = 204; headers = [ ("allow", allow declared) ]; body = "" }
  | declared ->
    let (resp : Http.response) = on_error (Method_not_allowed (req, declared)) in
    if Headers.mem resp.headers "allow" then resp else { resp with headers = ("allow", allow declared) :: resp.headers }
