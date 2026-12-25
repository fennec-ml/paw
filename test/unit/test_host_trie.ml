(* Host_trie. *)
open Host_trie

let pat s = Result.get_ok (Host_pattern.of_string s)

(* exact matching *)
let%test "exact match" =
  let t = build [ (pat "acme.com", "acme"); (pat "admin.acme.com", "admin") ] in
  lookup t ~host:"acme.com" = Some "acme"
let%test "exact match (subdomain)" =
  let t = build [ (pat "acme.com", "acme"); (pat "admin.acme.com", "admin") ] in
  lookup t ~host:"admin.acme.com" = Some "admin"
let%test "exact miss" =
  let t = build [ (pat "acme.com", "acme"); (pat "admin.acme.com", "admin") ] in
  lookup t ~host:"other.com" = None
let%test "partial match not a hit" =
  let t = build [ (pat "acme.com", "acme"); (pat "admin.acme.com", "admin") ] in
  lookup t ~host:"x.admin.acme.com" = None
let%test "case-insensitive" =
  let t = build [ (pat "acme.com", "acme") ] in
  lookup t ~host:"ACME.COM" = Some "acme"
let%test "host with :port" =
  let t = build [ (pat "acme.com", "acme") ] in
  lookup t ~host:"acme.com:4000" = Some "acme"
let%test "empty host" =
  let t = build [ (pat "acme.com", "acme") ] in
  lookup t ~host:"" = None

(* wildcard / suffix matching *)
let%test "wildcard matches subdomain" =
  let tw = build [ (pat "*.acme.com", "wild") ] in
  lookup tw ~host:"api.acme.com" = Some "wild"
let%test "wildcard matches deep" =
  let tw = build [ (pat "*.acme.com", "wild") ] in
  lookup tw ~host:"a.b.acme.com" = Some "wild"
let%test "wildcard needs >=1 label" =
  let tw = build [ (pat "*.acme.com", "wild") ] in
  lookup tw ~host:"acme.com" = None
let%test "wildcard rejects other base" =
  let tw = build [ (pat "*.acme.com", "wild") ] in
  lookup tw ~host:"api.other.com" = None

(* precedence *)
let%test "exact beats wildcard" =
  let tp = build [ (pat "admin.acme.com", "exact"); (pat "*.acme.com", "wild") ] in
  lookup tp ~host:"admin.acme.com" = Some "exact"
let%test "non-exact falls to wildcard" =
  let tp = build [ (pat "admin.acme.com", "exact"); (pat "*.acme.com", "wild") ] in
  lookup tp ~host:"api.acme.com" = Some "wild"
let%test "deeper wildcard wins" =
  let td = build [ (pat "*.acme.com", "shallow"); (pat "*.api.acme.com", "deep") ] in
  lookup td ~host:"x.api.acme.com" = Some "deep"
let%test "shallower catches its level" =
  let td = build [ (pat "*.acme.com", "shallow"); (pat "*.api.acme.com", "deep") ] in
  lookup td ~host:"x.acme.com" = Some "shallow"
let%test "deep base matches shallow" =
  let td = build [ (pat "*.acme.com", "shallow"); (pat "*.api.acme.com", "deep") ] in
  lookup td ~host:"api.acme.com" = Some "shallow"

(* mixed exact + wildcards *)
let%test "mixed: root exact" =
  let tm = build [ (pat "acme.com", "root"); (pat "admin.acme.com", "admin"); (pat "*.acme.com", "catch"); (pat "*.api.acme.com", "api_catch") ] in
  lookup tm ~host:"acme.com" = Some "root"
let%test "mixed: admin exact" =
  let tm = build [ (pat "acme.com", "root"); (pat "admin.acme.com", "admin"); (pat "*.acme.com", "catch"); (pat "*.api.acme.com", "api_catch") ] in
  lookup tm ~host:"admin.acme.com" = Some "admin"
let%test "mixed: random -> catch" =
  let tm = build [ (pat "acme.com", "root"); (pat "admin.acme.com", "admin"); (pat "*.acme.com", "catch"); (pat "*.api.acme.com", "api_catch") ] in
  lookup tm ~host:"random.acme.com" = Some "catch"
let%test "mixed: api sub -> api_catch" =
  let tm = build [ (pat "acme.com", "root"); (pat "admin.acme.com", "admin"); (pat "*.acme.com", "catch"); (pat "*.api.acme.com", "api_catch") ] in
  lookup tm ~host:"x.api.acme.com" = Some "api_catch"
let%test "mixed: api base -> catch" =
  let tm = build [ (pat "acme.com", "root"); (pat "admin.acme.com", "admin"); (pat "*.acme.com", "catch"); (pat "*.api.acme.com", "api_catch") ] in
  lookup tm ~host:"api.acme.com" = Some "catch"
let%test "mixed: unrelated -> None" =
  let tm = build [ (pat "acme.com", "root"); (pat "admin.acme.com", "admin"); (pat "*.acme.com", "catch"); (pat "*.api.acme.com", "api_catch") ] in
  lookup tm ~host:"example.org" = None

(* edge cases *)
let%test "empty trie -> None" =
  let te = build [] in lookup te ~host:"anything.com" = None
let%test "single-label TLD mismatch" =
  let ts = build [ (pat "a.com", "a") ] in lookup ts ~host:"b.com" = None
let%test "trailing dot in host" =
  let ts = build [ (pat "a.com", "a") ] in lookup ts ~host:"a.com." = Some "a"

(* lookup_all — overlap + ordering *)
let%test "all: two exacts at same host, declaration order" =
  let t = build [ (pat "app.com", "auth"); (pat "app.com", "public") ] in
  lookup_all t ~host:"app.com" = [ "auth"; "public" ]
let%test "all: exact before wildcard" =
  let t = build [ (pat "*.acme.com", "wild"); (pat "api.acme.com", "exact") ] in
  lookup_all t ~host:"api.acme.com" = [ "exact"; "wild" ]
let%test "all: deeper wildcard before shallower" =
  let t = build [ (pat "*.acme.com", "shallow"); (pat "*.api.acme.com", "deep") ] in
  lookup_all t ~host:"x.api.acme.com" = [ "deep"; "shallow" ]
let%test "all: shallow only at its level" =
  let t = build [ (pat "*.acme.com", "shallow"); (pat "*.api.acme.com", "deep") ] in
  lookup_all t ~host:"x.acme.com" = [ "shallow" ]
let%test "all: two wildcards at the same node, declaration order" =
  let t = build [ (pat "*.acme.com", "a"); (pat "*.acme.com", "b") ] in
  lookup_all t ~host:"x.acme.com" = [ "a"; "b" ]
let%test "all: exact + same-level wildcards, exact first then decl order" =
  let t = build [ (pat "*.acme.com", "w1"); (pat "api.acme.com", "e"); (pat "*.acme.com", "w2") ] in
  lookup_all t ~host:"api.acme.com" = [ "e"; "w1"; "w2" ]
let%test "all: no match is empty" =
  let t = build [ (pat "acme.com", "a") ] in
  lookup_all t ~host:"other.org" = []
let%test "all: full chain exact→deep→shallow" =
  let t = build [ (pat "*.acme.com", "shallow"); (pat "*.api.acme.com", "deep"); (pat "x.api.acme.com", "exact") ] in
  lookup_all t ~host:"x.api.acme.com" = [ "exact"; "deep"; "shallow" ]
