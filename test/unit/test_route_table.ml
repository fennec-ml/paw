(* Route_table. *)
open Route_table
module H = Http

let req_ ?(meth = H.GET) path = H.make_request ~meth ~path ()
let run_ table req = Conn.resp (dispatch table (Conn.make req))
let body_ table req = match run_ table req with Some r -> r.H.body | None -> "<decline>"

let routes_ =
  [
    (H.GET, "/", (fun c -> Conn.text c "home"));
    (H.GET, "/users/me", (fun c -> Conn.text c "me"));
    (H.GET, "/users/:id", (fun c -> Conn.text c ("user:" ^ Option.value (Conn.path_param c "id") ~default:"?")));
    (H.POST, "/users/:id", (fun c -> Conn.text c "updated"));
    (H.GET, "/files/*rest", (fun c -> Conn.text c ("file:" ^ Option.value (Conn.path_param c "rest") ~default:"?")));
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

let%test "conflicts" =
  conflicts [ (GET, "/x"); (POST, "/x"); (GET, "/users/me"); (GET, "/users/:id"); (GET, "/users/*rest") ] = []
  && List.length (conflicts [ (GET, "/x"); (GET, "/x/"); (GET, "/users/:id"); (GET, "/users/:name") ]) = 2

let%test "for which methods a path is there" =
  methods table_ "/users/me" = [ H.GET; POST ] && methods table_ "/files" = [ GET ] && methods table_ "/nope" = []

(* the plain way to do it, which was here before: one after the other *)
let by_hand_ routes meth path =
  let routes = List.map (fun (its, pattern, value) -> (its, Paw_pattern.of_string pattern, value)) routes in
  let fixed, others = List.partition (fun (_, pattern, _) -> Paw_pattern.path pattern <> None) routes in
  let fits (its, pattern, _) = Route_match.meth_matches its meth && Paw_pattern.read pattern (Paw_path.split path) <> None in
  Option.map (fun (_, _, value) -> value) (List.find_opt fits (fixed @ others))

let%prop "the route is the one that is found by trying all of them" [@count 500] = fun (routes : (bool * int list) list) (path : int list) ->
  let step n = match abs n mod 6 with 0 -> "a" | 1 -> "b" | 2 -> "%2F" | 3 -> ":one" | 4 -> ":two" | _ -> "c" in
  let name n = match abs n mod 4 with 0 -> "a" | 1 -> "b" | 2 -> "%2F" | _ -> "d" in
  let few list = List.filteri (fun i _ -> i < 4) list in
  let written (_, steps) = "/" ^ String.concat "/" (List.map step (few steps)) ^ if List.length steps > 3 then "/*rest" else "" in
  let routes = List.mapi (fun i route -> ((if fst route then H.GET else POST), written route, i)) routes in
  let path = Paw_path.plain ("/" ^ String.concat "/" (List.map name (few path))) in
  let table = build routes in
  List.for_all (fun meth -> Option.map value (find table meth path) = by_hand_ routes meth path) [ H.GET; HEAD; POST ]
