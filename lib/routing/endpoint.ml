(* An app: a name, the hosts that it is for, its routes, and the paws around them. *)

type route_info = { meth : Http.meth; path : string; doc : string }

(* what [describe] answers depends on all routes, also on those that come later *)
type handler = Is of Pipeline.t | Of_all of (route_info list -> Pipeline.t)
type route = { info : route_info; handler : handler; body : Body.policy option }
type item = Paw of Pipeline.t | Route of route

type t = {
  name : string;
  hosts : string list;
  items : item list;  (* the last one first *)
  matched : Pipeline.t list;  (* the last one first *)
  max_body : int option;
}

type page = unit -> [ `Html of int * string | `Json of int * string | `Text of int * string ]

let make ~name ?(hosts = [ "*" ]) () = { name; hosts; items = []; matched = []; max_body = None }
let name t = t.name
let hosts t = t.hosts
let use paw t = { t with items = Paw paw :: t.items }
let pipe paws t = List.fold_left (Fun.flip use) t paws
let prepend paw t = { t with items = t.items @ [ Paw paw ] }
let use_matched paw t = { t with matched = paw :: t.matched }
let pipe_matched paws t = List.fold_left (Fun.flip use_matched) t paws
let max_body n t = { t with max_body = Some n }

let add meth ?(doc = "") ?body path handler t = { t with items = Route { info = { meth; path; doc }; handler; body } :: t.items }
let get ?doc path handler = add GET ?doc path (Is handler)
let post ?doc ?body path handler = add POST ?doc ?body path (Is handler)
let put ?doc ?body path handler = add PUT ?doc ?body path (Is handler)
let delete ?doc ?body path handler = add DELETE ?doc ?body path (Is handler)
let patch ?doc ?body path handler = add PATCH ?doc ?body path (Is handler)
let describe ?(doc = "this description") path f = add GET ~doc path (Of_all f)

(* what it renders can ask for the connection *)
let form ?body path handler t =
  let handler c = Conn.with_current c (fun () -> handler c) in
  t |> get path handler |> post ?body path handler

let app ?(at = "/") pages =
  let at = Paw_path.plain at in
  let headers = [ ("cache-control", "no-store") ] in
  let render page c =
    match Conn.with_current c page with
    | `Html (status, html) -> Conn.html ~status c html
    | `Json (status, json) -> Conn.json ~status ~headers c json
    | `Text (status, text) -> Conn.text ~status ~headers c text
  in
  use (fun c ->
      if (Conn.meth c = GET || Conn.meth c = HEAD) && Paw_path.covers at (Conn.path c) then
        let target = match Conn.query_string c with "" -> Conn.path c | query -> Conn.path c ^ "?" ^ query in
        match pages target with Some page -> Conn.enter c (render page) | None -> c
      else c)

(* for the server *)

let declared t = List.filter_map (function Route route -> Some route | Paw _ -> None) (List.rev t.items)
let routes t = List.map (fun route -> route.info) (declared t)
let table_of routes = Route_table.build (List.map (fun (route, value) -> (route.info.meth, route.info.path, value)) routes)
let conflicts t = Route_table.conflicts (List.map (fun { meth; path; _ } -> (meth, path)) (routes t))

(* Routes that stand together become one table. A paw between two of them is asked where it stands. *)
let handler t =
  let all = lazy (routes t) in
  let handler_of route = match route.handler with Is handler -> handler | Of_all f -> f (Lazy.force all) in
  let close together paws = if together = [] then paws else Route_table.dispatch (table_of together) :: paws in
  (* from the last one to the first *)
  let add (together, paws) = function
    | Route route -> ((route, handler_of route) :: together, paws)
    | Paw paw -> ([], paw :: close together paws)
  in
  let together, paws = List.fold_left add ([], []) t.items in
  let asked = Pipeline.seq (close together paws) in
  match t.matched with
  | [] -> asked
  | guards ->
    let guard = Pipeline.seq (List.rev guards) in
    fun c -> Conn.check_answer (asked (Conn.guard c guard))

let allowed_methods t =
  let table = table_of (List.map (fun route -> (route, ())) (declared t)) in
  fun ~path -> Route_table.methods table path

let body t =
  let otherwise = Option.map (fun n -> `Whole n) t.max_body in
  let routes = declared t in
  if List.for_all (fun route -> route.body = None) routes then fun _ _ -> otherwise
  else
    let table = table_of (List.map (fun route -> (route, route.body)) routes) in
    fun meth path -> match Option.bind (Route_table.find table meth path) Route_table.value with Some _ as policy -> policy | None -> otherwise
