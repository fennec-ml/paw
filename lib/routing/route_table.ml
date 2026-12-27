(* The routes of an endpoint, made into tables once, when the server starts.

   A path without holes is looked up as it is. The others are in a tree with one step for each name in a path, where a name that is said stands
   beside a hole that takes any. So a request goes only where its own names lead, however many routes there are. *)

type 'a route = { order : int; meth : Http.meth; declared : string; pattern : Pattern.t; value : 'a }

type 'a node = {
  names : (string, 'a node) Hashtbl.t;
  mutable any : 'a node option;
  mutable ends : 'a route list;  (* the routes that end here, in the order of declaration *)
  mutable rests : 'a route list;  (* those that take whatever follows *)
}

type 'a t = { fixed : (string, 'a route list) Hashtbl.t; tree : 'a node; has_tree : bool }

let node () = { names = Hashtbl.create 1; any = None; ends = []; rests = [] }

let rec plant at route = function
  | [] -> at.ends <- at.ends @ [ route ]
  | Pattern.Rest _ :: _ -> at.rests <- at.rests @ [ route ]
  | One _ :: steps ->
    let next = match at.any with Some next -> next | None -> node () in
    at.any <- Some next;
    plant next route steps
  | Name name :: steps ->
    let next = match Hashtbl.find_opt at.names name with Some next -> next | None -> node () in
    Hashtbl.replace at.names name next;
    plant next route steps

let build routes =
  let fixed = Hashtbl.create 16 and tree = node () and has_tree = ref false in
  List.iteri
    (fun order (meth, declared, pattern, value) ->
      match Pattern.path pattern with
      | Some path ->
        let route = { order; meth; declared = path; pattern; value } in
        Hashtbl.replace fixed path (Option.value (Hashtbl.find_opt fixed path) ~default:[] @ [ route ])
      | None ->
        has_tree := true;
        plant tree { order; meth; declared; pattern; value } (Pattern.steps pattern))
    routes;
  { fixed; tree; has_tree = !has_tree }

let%fixture built routes = build (List.map (fun (meth, declared, value) -> (meth, declared, Pattern.of_string declared, value)) routes)

let rec first meth = function [] -> None | route :: others -> if Route_match.meth_matches route.meth meth then Some route else first meth others

(* the one that was declared first, of all that a path leads to *)
let earlier found other =
  match (found, other) with Some one, Some two -> if two.order < one.order then other else found | None, _ -> other | _, None -> found

let rec along node meth names found =
  let found = if node.rests = [] then found else earlier found (first meth node.rests) in
  match names with
  | [] -> earlier found (first meth node.ends)
  | name :: names ->
    let found = match Hashtbl.find_opt node.names name with Some next -> along next meth names found | None -> found in
    (match node.any with Some next -> along next meth names found | None -> found)

let at t meth path = match Hashtbl.find_opt t.fixed path with None -> None | Some routes -> first meth routes

let find t meth path =
  match at t meth path with
  | Some _ as found -> found
  | None -> if t.has_tree then along t.tree meth (Path.split path) None else None

let value route = route.value
(* the plain way to do it, which was here before: one after the other *)
let%fixture by_hand routes meth path =
  let routes = List.map (fun (its, pattern, value) -> (its, Pattern.of_string pattern, value)) routes in
  let fixed, others = List.partition (fun (_, pattern, _) -> Pattern.path pattern <> None) routes in
  let fits (its, pattern, _) = Route_match.meth_matches its meth && Pattern.read pattern (Path.split path) <> None in
  Option.map (fun (_, _, value) -> value) (List.find_opt fits (fixed @ others))

let%prop "the route is the one that is found by trying all of them" [@count 500] =
  let open Hunt_prop in
  forall ~print:Print.(pair (list (pair bool (list int))) (list int))
    Gen.(pair (list_size (int_range 0 30) (pair bool (list_size (int_range 0 6) int))) (list_size (int_range 0 5) int)) @@ fun (routes, path) ->
  let step n = match abs n mod 6 with 0 -> "a" | 1 -> "b" | 2 -> "%2F" | 3 -> ":one" | 4 -> ":two" | _ -> "c" in
  let name n = match abs n mod 4 with 0 -> "a" | 1 -> "b" | 2 -> "%2F" | _ -> "d" in
  let few list = List.filteri (fun i _ -> i < 4) list in
  let written (_, steps) = "/" ^ String.concat "/" (List.map step (few steps)) ^ if List.length steps > 3 then "/*rest" else "" in
  let routes = List.mapi (fun i route -> ((if fst route then Http.GET else POST), written route, i)) routes in
  let path = Path.plain ("/" ^ String.concat "/" (List.map name (few path))) in
  let table = built routes in
  List.for_all (fun meth -> Option.map value (find table meth path) = by_hand routes meth path) [ Http.GET; HEAD; POST ]

let dispatch t conn =
  let meth = Conn.meth conn and path = Conn.path conn in
  match at t meth path with
  | Some route ->
    Conn.set_route conn route.declared;
    Conn.enter conn route.value
  | None when not t.has_tree -> conn
  | None -> (
    let names = Path.split path in
    match along t.tree meth names None with
    | None -> conn
    | Some route ->
      Conn.set_route conn route.declared;
      let conn = Conn.set_path_params conn (Option.value (Pattern.read route.pattern names) ~default:[]) in
      Conn.enter conn route.value)

let%fixture req_ ?(meth = Http.GET) path = Http.make_request ~meth ~path ()
let%fixture run table req = Conn.resp (dispatch table (Conn.make req))
let%fixture body table req = match run table req with Some r -> r.Http.body | None -> "<decline>"

let%fixture routes_ =
  [
    (Http.GET, "/", (fun c -> Conn.text c "home"));
    (Http.GET, "/users/me", (fun c -> Conn.text c "me"));
    (Http.GET, "/users/:id", (fun c -> Conn.text c ("user:" ^ Option.value (Conn.path_param c "id") ~default:"?")));
    (Http.POST, "/users/:id", (fun c -> Conn.text c "updated"));
    (Http.GET, "/files/*rest", (fun c -> Conn.text c ("file:" ^ Option.value (Conn.path_param c "rest") ~default:"?")));
  ]

let%fixture table_ () = built routes_
let%test "static O(1) hit" = body (table_ ()) (req_ "/") = "home"
let%test "static beats param (most-specific) regardless of declaration" = body (table_ ()) (req_ "/users/me") = "me"
let%test "param capture" = body (table_ ()) (req_ "/users/42") = "user:42"
let%test "param + method" = body (table_ ()) (req_ ~meth:Http.POST "/users/42") = "updated"
let%test "splat captures the rest" = body (table_ ()) (req_ "/files/a/b/c.txt") = "file:a/b/c.txt"
let%test "HEAD answered by GET" = run (table_ ()) (req_ ~meth:Http.HEAD "/") <> None
let%test "no match declines" = body (table_ ()) (req_ "/nope") = "<decline>"
let%test "wrong method on static path declines (no param fallback here)" = body (table_ ()) (req_ ~meth:Http.DELETE "/") = "<decline>"

let methods t path =
  let rec all node names =
    let below names = Option.fold ~none:[] ~some:(fun next -> all next names) in
    node.rests @ match names with [] -> node.ends | name :: names -> below names (Hashtbl.find_opt node.names name) @ below names node.any
  in
  let routes = Option.value (Hashtbl.find_opt t.fixed path) ~default:[] @ if t.has_tree then all t.tree (Path.split path) else [] in
  List.sort_uniq compare (List.map (fun route -> route.meth) routes)

let%test "for which methods a path is there" =
  methods (table_ ()) "/users/me" = [ Http.GET; POST ] && methods (table_ ()) "/files" = [ GET ] && methods (table_ ()) "/nope" = []

let conflicts routes =
  let seen = Hashtbl.create 16 in
  (* how a hole is called makes no difference to what it takes *)
  let same = function Pattern.Name name -> Pattern.Name name | One _ -> One "" | Rest _ -> Rest "" in
  List.filter_map
    (fun (meth, declared, pattern) ->
      let key = (meth, List.map same (Pattern.steps pattern)) in
      match Hashtbl.find_opt seen key with
      | None -> Hashtbl.replace seen key declared; None
      | Some first when first = declared -> Some (Printf.sprintf "route %s %s is declared more than once" (Http.string_of_meth meth) declared)
      | Some first -> Some (Printf.sprintf "route %s %s takes the same paths as %s, which comes first" (Http.string_of_meth meth) declared first))
    routes

let%fixture found routes = conflicts (List.map (fun (meth, declared) -> (meth, declared, Pattern.of_string declared)) routes)

let%test "conflicts" =
  found [ (GET, "/x"); (POST, "/x"); (GET, "/users/me"); (GET, "/users/:id"); (GET, "/users/*rest") ] = []
  && List.length (found [ (GET, "/x"); (GET, "/x/"); (GET, "/users/:id"); (GET, "/users/:name") ]) = 2
