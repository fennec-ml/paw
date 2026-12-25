(* The routes of an endpoint, made into tables once, when the server starts.

   A path without holes is looked up as it is. The others are in a tree with one step for each name in a path, where a name that is said stands
   beside a hole that takes any. So a request goes only where its own names lead, however many routes there are. *)

type 'a route = { order : int; meth : Http.meth; declared : string; pattern : Paw_pattern.t; value : 'a }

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
  | Paw_pattern.Rest _ :: _ -> at.rests <- at.rests @ [ route ]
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
    (fun order (meth, declared, value) ->
      let pattern = Paw_pattern.of_string declared in
      match Paw_pattern.path pattern with
      | Some path ->
        let route = { order; meth; declared = path; pattern; value } in
        Hashtbl.replace fixed path (Option.value (Hashtbl.find_opt fixed path) ~default:[] @ [ route ])
      | None ->
        has_tree := true;
        plant tree { order; meth; declared; pattern; value } (Paw_pattern.steps pattern))
    routes;
  { fixed; tree; has_tree = !has_tree }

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
  | None -> if t.has_tree then along t.tree meth (Paw_path.split path) None else None

let value route = route.value

let dispatch t conn =
  let meth = Conn.meth conn and path = Conn.path conn in
  match at t meth path with
  | Some route ->
    Conn.set_route conn route.declared;
    Conn.enter conn route.value
  | None when not t.has_tree -> conn
  | None -> (
    let names = Paw_path.split path in
    match along t.tree meth names None with
    | None -> conn
    | Some route ->
      Conn.set_route conn route.declared;
      let conn = Conn.set_path_params conn (Option.value (Paw_pattern.read route.pattern names) ~default:[]) in
      Conn.enter conn route.value)

let methods t path =
  let rec all node names =
    let below names = Option.fold ~none:[] ~some:(fun next -> all next names) in
    node.rests @ match names with [] -> node.ends | name :: names -> below names (Hashtbl.find_opt node.names name) @ below names node.any
  in
  let routes = Option.value (Hashtbl.find_opt t.fixed path) ~default:[] @ if t.has_tree then all t.tree (Paw_path.split path) else [] in
  List.sort_uniq compare (List.map (fun route -> route.meth) routes)

let conflicts routes =
  let seen = Hashtbl.create 16 in
  (* how a hole is called makes no difference to what it takes *)
  let same = function Paw_pattern.Name name -> Paw_pattern.Name name | One _ -> One "" | Rest _ -> Rest "" in
  List.filter_map
    (fun (meth, declared) ->
      let key = (meth, List.map same (Paw_pattern.steps (Paw_pattern.of_string declared))) in
      match Hashtbl.find_opt seen key with
      | None -> Hashtbl.replace seen key declared; None
      | Some first when first = declared -> Some (Printf.sprintf "route %s %s is declared more than once" (Http.string_of_meth meth) declared)
      | Some first -> Some (Printf.sprintf "route %s %s takes the same paths as %s, which comes first" (Http.string_of_meth meth) declared first))
    routes
