(* Host_router. *)
open Host_router

let build' pairs = build (List.map (fun (n, ps) -> (n, ps, n)) pairs)

let has_err k = function Error es -> List.exists k es | Ok _ -> false

(* build validation *)
let%test "valid table"                  = Result.is_ok (build' [ ("web", [ "*" ]); ("admin", [ "admin.acme.com" ]) ])
let%test "empty list is ok"             = Result.is_ok (build' [])
let%test "two catch-alls allowed (overlap)" = Result.is_ok (build' [ ("web", [ "*" ]); ("other", [ "*" ]) ])
let%test "same exact allowed (overlap)"     = Result.is_ok (build' [ ("a", [ "x.com" ]); ("b", [ "x.com" ]) ])
let%test "duplicate name"               = has_err (function Duplicate_name _ -> true | _ -> false) (build' [ ("web", [ "a.com" ]); ("web", [ "b.com" ]) ])
let%test "empty name"                   = has_err (function Bad_name _ -> true | _ -> false) (build' [ ("", [ "*" ]) ])
let%test "name with space"              = has_err (function Bad_name _ -> true | _ -> false) (build' [ ("we b", [ "*" ]) ])
let%test "no patterns"                  = has_err (function No_patterns _ -> true | _ -> false) (build' [ ("web", []) ])
let%test "bad pattern"                  = has_err (function Bad_pattern _ -> true | _ -> false) (build' [ ("web", [ "a*b" ]) ])
let%test "exact + wildcard no conflict" = Result.is_ok (build' [ ("api", [ "api.acme.com" ]); ("rest", [ "*.acme.com" ]) ])

let%test_unit "multi-error: both reported" =
  match build' [ ("", [ "*" ]); ("web", [ "a*b" ]) ] with
  | Error es ->
    Hunt_unit.check "bad name present" (List.exists (function Bad_name _ -> true | _ -> false) es);
    Hunt_unit.check "bad pattern present" (List.exists (function Bad_pattern _ -> true | _ -> false) es);
    Hunt_unit.check "at least 2 errors" (List.length es >= 2)
  | Ok _ -> Hunt_unit.check "should have failed" false

(* route precedence *)
let%test "exact beats wildcard + default" =
  let t = Result.get_ok (build' [ ("web", [ "*" ]); ("admin", [ "admin.acme.com" ]); ("api", [ "*.acme.com" ]) ]) in
  route t ~host:"admin.acme.com" = Some "admin"
let%test "wildcard beats default" =
  let t = Result.get_ok (build' [ ("web", [ "*" ]); ("admin", [ "admin.acme.com" ]); ("api", [ "*.acme.com" ]) ]) in
  route t ~host:"x.acme.com" = Some "api"
let%test "unknown falls to '*'" =
  let t = Result.get_ok (build' [ ("web", [ "*" ]); ("admin", [ "admin.acme.com" ]); ("api", [ "*.acme.com" ]) ]) in
  route t ~host:"totally.else.com" = Some "web"
let%test "specificity not decl order" =
  let t2 = Result.get_ok (build' [ ("api", [ "*.acme.com" ]); ("admin", [ "admin.acme.com" ]); ("web", [ "*" ]) ]) in
  route t2 ~host:"admin.acme.com" = Some "admin" && route t2 ~host:"x.acme.com" = Some "api"
let%test "longer suffix wins" =
  let tn = Result.get_ok (build' [ ("broad", [ "*.acme.com" ]); ("narrow", [ "*.api.acme.com" ]) ]) in
  route tn ~host:"x.api.acme.com" = Some "narrow"
let%test "shorter suffix at its level" =
  let tn = Result.get_ok (build' [ ("broad", [ "*.acme.com" ]); ("narrow", [ "*.api.acme.com" ]) ]) in
  route tn ~host:"x.acme.com" = Some "broad"
let%test "no '*' -> unknown is None" =
  let t3 = Result.get_ok (build' [ ("admin", [ "admin.acme.com" ]) ]) in
  route t3 ~host:"nope.com" = None
let%test "no '*' -> match still routes" =
  let t3 = Result.get_ok (build' [ ("admin", [ "admin.acme.com" ]) ]) in
  route t3 ~host:"admin.acme.com" = Some "admin"

(* route_all — overlap + ordering (the dispatch's source of truth) *)
let%test "route_all: same-host overlap in declaration order" =
  let t = Result.get_ok (build' [ ("auth", [ "app.com" ]); ("public", [ "app.com" ]) ]) in
  route_all t ~host:"app.com" = [ "auth"; "public" ]
let%test "route_all: specific tiers first, catch-all last" =
  let t = Result.get_ok (build' [ ("web", [ "*" ]); ("api", [ "api.acme.com" ]); ("sub", [ "*.acme.com" ]) ]) in
  route_all t ~host:"api.acme.com" = [ "api"; "sub"; "web" ]
let%test "route_all: two catch-alls, declaration order" =
  let t = Result.get_ok (build' [ ("a", [ "*" ]); ("b", [ "*" ]) ]) in
  route_all t ~host:"whatever.com" = [ "a"; "b" ]
let%test "route_all: no specific match falls to catch-all" =
  let t = Result.get_ok (build' [ ("web", [ "*" ]); ("api", [ "api.acme.com" ]) ]) in
  route_all t ~host:"random.org" = [ "web" ]
let%test "route_all: no match, no default → empty" =
  let t = Result.get_ok (build' [ ("api", [ "api.acme.com" ]) ]) in
  route_all t ~host:"other.com" = []

let%test "entries keep decl order" =
  let te = Result.get_ok (build' [ ("web", [ "*" ]); ("admin", [ "admin.acme.com" ]) ]) in
  List.map (fun e -> e.name) (entries te) = [ "web"; "admin" ]

let%test "describe_errors lists all problems" =
  let msg = describe_errors [ Bad_name ""; Bad_pattern ("api", "bad host x.com") ] in
  Hunt_unit.contains msg "empty" && Hunt_unit.contains msg "x.com"
