(* Route_table. *)
open Route_table
module H = Http

let req_ ?(meth = H.GET) path = H.make_request ~meth ~path ()
let run_ table req = Conn.resp (dispatch table (Conn.make req))
let body_ table req = match run_ table req with Some r -> r.H.body | None -> "<decline>"

let routes_ =
  [
    { meth = H.GET; path = "/"; handler = (fun c -> Conn.text c "home") };
    { meth = H.GET; path = "/users/me"; handler = (fun c -> Conn.text c "me") };
    { meth = H.GET; path = "/users/:id"; handler = (fun c -> Conn.text c ("user:" ^ Option.value (Conn.path_param c "id") ~default:"?")) };
    { meth = H.POST; path = "/users/:id"; handler = (fun c -> Conn.text c "updated") };
    { meth = H.GET; path = "/files/*rest"; handler = (fun c -> Conn.text c ("file:" ^ Option.value (Conn.path_param c "rest") ~default:"?")) };
  ]

let table_ = build routes_

let%test "static O(1) hit" = body_ table_ (req_ "/") = "home"
let%test "static beats param (most-specific) regardless of declaration" = body_ table_ (req_ "/users/me") = "me"
let%test "param capture" = body_ table_ (req_ "/users/42") = "user:42"
let%test "param + method" = body_ table_ (req_ ~meth:H.POST "/users/42") = "updated"
let%test "splat captures the rest" = body_ table_ (req_ "/files/a/b/c.txt") = "file:a/b/c.txt"
let%test "HEAD answered by GET" = run_ table_ (req_ ~meth:H.HEAD "/") <> None
let%test "no match declines" = body_ table_ (req_ "/nope") = "<decline>"
let%test "wrong method on static path declines (no param fallback here)" = body_ table_ (req_ ~meth:H.DELETE "/") = "<decline>"

let%test "static-only table takes the zero-alloc fast path" = (build [ { meth = H.GET; path = "/a"; handler = Fun.id } ]).dynamic = []

let%test "conflicts: clean run has none" = conflicts routes_ = []
let%test "conflicts: duplicate method+path reported" =
  match conflicts [ { meth = H.GET; path = "/x"; handler = Fun.id }; { meth = H.GET; path = "/x"; handler = Fun.id } ] with
  | [ msg ] -> Hunt_unit.contains msg "/x"
  | _ -> false
let%test "conflicts: same path different methods is NOT a conflict" =
  conflicts [ { meth = H.GET; path = "/x"; handler = Fun.id }; { meth = H.POST; path = "/x"; handler = Fun.id } ] = []
