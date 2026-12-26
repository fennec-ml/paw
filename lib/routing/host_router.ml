(* Which endpoints a host is for. A pattern is looked up as it is, so how many there are makes no difference: "admin.example.com" under that
   name, and "*.example.com" under ".example.com". *)

type 'ep entry = { name : string; patterns : Host_pattern.t list; ep : 'ep }

type 'ep t = {
  entries : 'ep entry list;
  by_name : (string, 'ep list) Hashtbl.t;  (* in the order of declaration *)
  for_all : 'ep list;
}

type error = Bad_name of string | Duplicate_name of string | No_patterns of string | Bad_pattern of string * string

let of_entries entries =
  let by_name = Hashtbl.create 16 and for_all = ref [] in
  let add ep = function
    | Host_pattern.Any -> for_all := ep :: !for_all
    | Exact name | Suffix name -> Hashtbl.replace by_name name (Option.value (Hashtbl.find_opt by_name name) ~default:[] @ [ ep ])
  in
  List.iter (fun entry -> List.iter (add entry.ep) entry.patterns) entries;
  { entries; by_name; for_all = List.rev !for_all }

let map f t = of_entries (List.map (fun entry -> { entry with ep = f entry.ep }) t.entries)
let entries t = t.entries

let build inputs =
  let parse (name, patterns, ep) =
    let is_name = name <> "" && not (String.exists (function ' ' | '=' | '\t' | '\n' -> true | _ -> false) name) in
    let patterns, wrong = List.partition_map (fun text -> match Host_pattern.of_string text with Ok it -> Either.Left it | Error why -> Right (Bad_pattern (name, why))) patterns in
    ({ name; patterns; ep }, (if is_name then [] else [ Bad_name name ]) @ (if patterns = [] && wrong = [] then [ No_patterns name ] else []) @ wrong)
  in
  let entries, wrong = List.split (List.map parse inputs) in
  let names = List.map (fun entry -> entry.name) entries in
  let twice = List.filter (fun name -> List.length (List.filter (String.equal name) names) > 1) (List.sort_uniq compare names) in
  match List.concat wrong @ List.map (fun name -> Duplicate_name name) twice with [] -> Ok (of_entries entries) | several -> Error several

let%fixture build' pairs = build (List.map (fun (n, ps) -> (n, ps, n)) pairs)
let%fixture has_err k = function Error es -> List.exists k es | Ok _ -> false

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

let%test "entries keep decl order" =
  let te = Result.get_ok (build' [ ("web", [ "*" ]); ("admin", [ "admin.acme.com" ]) ]) in
  List.map (fun e -> e.name) (entries te) = [ "web"; "admin" ]

(* the longest one first: for "a.b.c" those of "a.b.c" itself, of ".b.c", and of ".c" *)
let route_all t ~host =
  if Hashtbl.length t.by_name = 0 then t.for_all
  else begin
    let host = Host_pattern.normalize host in
    let rec below from =
      match String.index_from_opt host from '.' with
      | None -> t.for_all
      | Some at -> (
        let shorter = below (at + 1) in
        match Hashtbl.find_opt t.by_name (String.sub host at (String.length host - at)) with Some found -> found @ shorter | None -> shorter)
    in
    (* a name has to stand before the dot *)
    let suffixes = if String.length host > 1 then below 1 else t.for_all in
    match Hashtbl.find_opt t.by_name host with Some found when host <> "" && host.[0] <> '.' -> found @ suffixes | _ -> suffixes
  end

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

(* the way to a host *)
(* each pattern is an endpoint of its own *)
let%fixture table patterns = Result.get_ok (build (List.mapi (fun i (pattern, ep) -> (string_of_int i, [ pattern ], ep)) patterns))

(* route_all — overlap + ordering *)
let%test "all: two exacts at same host, declaration order" =
  let t = table [ ("app.com", "auth"); ("app.com", "public") ] in
  route_all t ~host:"app.com" = [ "auth"; "public" ]

let%test "all: exact before wildcard" =
  let t = table [ ("*.acme.com", "wild"); ("api.acme.com", "exact") ] in
  route_all t ~host:"api.acme.com" = [ "exact"; "wild" ]

let%test "all: deeper wildcard before shallower" =
  let t = table [ ("*.acme.com", "shallow"); ("*.api.acme.com", "deep") ] in
  route_all t ~host:"x.api.acme.com" = [ "deep"; "shallow" ]

let%test "all: shallow only at its level" =
  let t = table [ ("*.acme.com", "shallow"); ("*.api.acme.com", "deep") ] in
  route_all t ~host:"x.acme.com" = [ "shallow" ]

let%test "all: two wildcards at the same node, declaration order" =
  let t = table [ ("*.acme.com", "a"); ("*.acme.com", "b") ] in
  route_all t ~host:"x.acme.com" = [ "a"; "b" ]

let%test "all: exact + same-level wildcards, exact first then decl order" =
  let t = table [ ("*.acme.com", "w1"); ("api.acme.com", "e"); ("*.acme.com", "w2") ] in
  route_all t ~host:"api.acme.com" = [ "e"; "w1"; "w2" ]

let%test "all: no match is empty" =
  let t = table [ ("acme.com", "a") ] in
  route_all t ~host:"other.org" = []

let%test "all: full chain exact→deep→shallow" =
  let t = table [ ("*.acme.com", "shallow"); ("*.api.acme.com", "deep"); ("x.api.acme.com", "exact") ] in
  route_all t ~host:"x.api.acme.com" = [ "exact"; "deep"; "shallow" ]

let%test "what is no name has none" = let t = table [ ("*.a.com", "a"); ("*", "all") ] in List.for_all (fun host -> route_all t ~host = [ "all" ]) [ ""; "."; ".a.com"; "a.com"; "a" ]

let route t ~host = match route_all t ~host with first :: _ -> Some first | [] -> None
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

(* exact matching *)
let%test "exact match" =
  let t = table [ ("acme.com", "acme"); ("admin.acme.com", "admin") ] in
  route t ~host:"acme.com" = Some "acme"

let%test "exact match (subdomain)" =
  let t = table [ ("acme.com", "acme"); ("admin.acme.com", "admin") ] in
  route t ~host:"admin.acme.com" = Some "admin"

let%test "exact miss" =
  let t = table [ ("acme.com", "acme"); ("admin.acme.com", "admin") ] in
  route t ~host:"other.com" = None

let%test "partial match not a hit" =
  let t = table [ ("acme.com", "acme"); ("admin.acme.com", "admin") ] in
  route t ~host:"x.admin.acme.com" = None

let%test "case-insensitive" =
  let t = table [ ("acme.com", "acme") ] in
  route t ~host:"ACME.COM" = Some "acme"

let%test "host with :port" =
  let t = table [ ("acme.com", "acme") ] in
  route t ~host:"acme.com:4000" = Some "acme"

let%test "empty host" =
  let t = table [ ("acme.com", "acme") ] in
  route t ~host:"" = None

(* wildcard / suffix matching *)
let%test "wildcard matches subdomain" =
  let tw = table [ ("*.acme.com", "wild") ] in
  route tw ~host:"api.acme.com" = Some "wild"

let%test "wildcard matches deep" =
  let tw = table [ ("*.acme.com", "wild") ] in
  route tw ~host:"a.b.acme.com" = Some "wild"

let%test "wildcard needs >=1 label" =
  let tw = table [ ("*.acme.com", "wild") ] in
  route tw ~host:"acme.com" = None

let%test "wildcard rejects other base" =
  let tw = table [ ("*.acme.com", "wild") ] in
  route tw ~host:"api.other.com" = None

(* precedence *)
let%test "exact beats wildcard" =
  let tp = table [ ("admin.acme.com", "exact"); ("*.acme.com", "wild") ] in
  route tp ~host:"admin.acme.com" = Some "exact"

let%test "non-exact falls to wildcard" =
  let tp = table [ ("admin.acme.com", "exact"); ("*.acme.com", "wild") ] in
  route tp ~host:"api.acme.com" = Some "wild"

let%test "deeper wildcard wins" =
  let td = table [ ("*.acme.com", "shallow"); ("*.api.acme.com", "deep") ] in
  route td ~host:"x.api.acme.com" = Some "deep"

let%test "shallower catches its level" =
  let td = table [ ("*.acme.com", "shallow"); ("*.api.acme.com", "deep") ] in
  route td ~host:"x.acme.com" = Some "shallow"

let%test "deep base matches shallow" =
  let td = table [ ("*.acme.com", "shallow"); ("*.api.acme.com", "deep") ] in
  route td ~host:"api.acme.com" = Some "shallow"

(* mixed exact + wildcards *)
let%test "mixed: root exact" =
  let tm = table [ ("acme.com", "root"); ("admin.acme.com", "admin"); ("*.acme.com", "catch"); ("*.api.acme.com", "api_catch") ] in
  route tm ~host:"acme.com" = Some "root"

let%test "mixed: admin exact" =
  let tm = table [ ("acme.com", "root"); ("admin.acme.com", "admin"); ("*.acme.com", "catch"); ("*.api.acme.com", "api_catch") ] in
  route tm ~host:"admin.acme.com" = Some "admin"

let%test "mixed: random -> catch" =
  let tm = table [ ("acme.com", "root"); ("admin.acme.com", "admin"); ("*.acme.com", "catch"); ("*.api.acme.com", "api_catch") ] in
  route tm ~host:"random.acme.com" = Some "catch"

let%test "mixed: api sub -> api_catch" =
  let tm = table [ ("acme.com", "root"); ("admin.acme.com", "admin"); ("*.acme.com", "catch"); ("*.api.acme.com", "api_catch") ] in
  route tm ~host:"x.api.acme.com" = Some "api_catch"

let%test "mixed: api base -> catch" =
  let tm = table [ ("acme.com", "root"); ("admin.acme.com", "admin"); ("*.acme.com", "catch"); ("*.api.acme.com", "api_catch") ] in
  route tm ~host:"api.acme.com" = Some "catch"

let%test "mixed: unrelated -> None" =
  let tm = table [ ("acme.com", "root"); ("admin.acme.com", "admin"); ("*.acme.com", "catch"); ("*.api.acme.com", "api_catch") ] in
  route tm ~host:"example.org" = None

(* edge cases *)
let%test "empty table -> None" =
  let te = table [] in route te ~host:"anything.com" = None

let%test "single-label TLD mismatch" =
  let ts = table [ ("a.com", "a") ] in route ts ~host:"b.com" = None

let%test "trailing dot in host" =
  let ts = table [ ("a.com", "a") ] in route ts ~host:"a.com." = Some "a"

let describe_error = function
  | Bad_name name -> Printf.sprintf "endpoint name %S is empty or contains whitespace/'='" name
  | Duplicate_name name -> Printf.sprintf "two endpoints share the name %S" name
  | No_patterns name -> Printf.sprintf "endpoint %S declares no host patterns" name
  | Bad_pattern (name, why) -> Printf.sprintf "endpoint %S: %s" name why

let describe_errors several = String.concat "\n" (List.map describe_error several)
let%test "describe_errors lists all problems" =
  let msg = describe_errors [ Bad_name ""; Bad_pattern ("api", "bad host x.com") ] in
  Hunt_unit.contains msg "empty" && Hunt_unit.contains msg "x.com"
