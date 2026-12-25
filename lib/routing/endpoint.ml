(* An Endpoint is an app's IDENTITY — a [name] plus the host pattern(s) it answers — and its
   BEHAVIOR (a two-phase paw pipeline). Ports live nowhere here: the runtime routes by Host in
   prod (see {!Host_router}) and assigns localhost ports in dev (see {!Port_plan}).

   Two pipeline phases prevent the "404 becomes 401" bug class:
   - ALWAYS paws: run on every request, matched or not. Logger, CORS, security headers, static
     file serving, route verbs, and SSR app mounts belong here.
   - MATCHED paws: run once a route has matched, BETWEEN the route and its handler (see
     {!Conn.enter}): if one of them answers, the handler never runs. Auth, rate limiting, and other
     business middleware belong here — they never fire on a request that didn't match any route.

   For simple apps (no pipe_matched), the matched list is empty and behavior is identical to a
   flat pipeline — zero DX cost for the common case. *)

module H = Http

(* An endpoint's always-phase is a sequence of ITEMS in declaration order: opaque middleware paws
   (use / app / static / a guard) and DESCRIBED routes (the verbs). Keeping routes described — not
   pre-wrapped into opaque paws — lets {!handler} compile each contiguous run of them into one O(1)
   {!Route_table} at serve, instead of a per-request linear scan, with no change to the verb DX. *)
type route_info = { meth : H.meth; path : string; doc : string }

(* a route's [describe] builds its handler from the endpoint's whole route list, once, at compile *)
type described = { route : Route_table.route; doc : string; describe : (route_info list -> Pipeline.t) option; body : Body.policy option }

type item = Mw of Pipeline.t | Route of described

type t = {
  name : string;
  hosts : string list;
  items : item list; (* always-phase, declaration order *)
  matched : Pipeline.t list; (* matched-phase: runs between a route that matches and its handler *)
  max_body : int option; (* of the routes that say nothing about it themselves *)
}

let make ~name ?(hosts = [ "*" ]) () : t = { name; hosts; items = []; matched = []; max_body = None }

(* ---- always-phase (runs on every request) ---- *)

let use (p : Pipeline.t) (t : t) : t = { t with items = t.items @ [ Mw p ] }
let pipe (paws : Pipeline.t list) (t : t) : t = List.fold_left (Fun.flip use) t paws
let prepend (p : Pipeline.t) (t : t) : t = { t with items = Mw p :: t.items }

(* a described route — recorded, not wrapped — so {!handler} can compile a run of them into a table *)
let route ?(doc = "") ?describe ?body meth path (h : Pipeline.t) (t : t) : t =
  { t with items = t.items @ [ Route { route = { Route_table.meth; path; handler = h }; doc; describe; body } ] }
let get ?doc path h t = route ?doc H.GET path h t
let post ?doc ?body path h t = route ?doc ?body H.POST path h t
let put ?doc ?body path h t = route ?doc ?body H.PUT path h t
let delete ?doc ?body path h t = route ?doc ?body H.DELETE path h t
let patch ?doc ?body path h t = route ?doc ?body H.PATCH path h t

let routes_of items =
  List.filter_map (function Route r -> Some { meth = r.route.Route_table.meth; path = r.route.path; doc = r.doc } | Mw _ -> None) items

let routes (t : t) : route_info list = routes_of t.items

(* the handler is a placeholder until compile: [describe] replaces it with [f (routes t)] *)
let describe ?(doc = "this description") path (f : route_info list -> Pipeline.t) (t : t) : t =
  route ~doc ~describe:f H.GET path (fun c -> c) t

(* mount a server-rendered FORM handler at [path] in one call: its [serve] dispatches GET (render the
   form) vs POST (validate -> redirect or re-render) internally, so a single registration covers both
   verbs. Pair with Session + Csrf paws for flash + token. *)
(* a form handler renders too (its view reads the cart / user the same way a page does), so it runs
   with the conn as the ambient {!Conn.current} *)
let form ?body path h t = let h c = Conn.with_current c (fun () -> h c) in t |> get path h |> post ?body path h

type page = unit -> [ `Html of int * string | `Json of int * string | `Text of int * string ]

(* [render] says whose a path is before anything is rendered: [None] declines the request, so it falls through (to a
   deeper paw or the endpoint's own 404), [Some page] claims it, and [page ()] is what is there, with the HTTP status it
   should carry (200 for a matched page, 404 when an SSR router fell to its not_found page, etc.). The status is what
   lets an SSR app return a REAL 404 for an unmatched URL instead of a soft-404. *)
let app ?(at = "/") (render : string -> page option) (t : t) : t =
  let at = Paw_path.plain at in
  (* the renderer gets the request TARGET — the path, plus [?query] when there is one — so an isomorphic
     app can read its search params during SSR exactly as the browser reads [location.search] *)
  let target c = match Conn.query_string c with "" -> Conn.path c | q -> Conn.path c ^ "?" ^ q in
  (* the render runs with [c] as the ambient {!Conn.current}: a page's server-only fetcher reads the
     session / cookies / signed-in user from it *)
  let headers = [ ("cache-control", "no-store") ] in
  let answer page c =
    match Conn.with_current c page with
    | `Html (status, html) -> Conn.html ~status c html
    | `Json (status, json) -> Conn.json ~status ~headers c json
    | `Text (status, text) -> Conn.text ~status ~headers c text
  in
  use
    (fun c ->
      if (Conn.meth c = H.GET || Conn.meth c = H.HEAD) && Paw_path.covers at (Conn.path c) then
        match render (target c) with Some page -> Conn.enter c (answer page) | None -> c
      else c)
    t

(* ---- matched-phase (runs between a route that matches and its handler) ---- *)

let use_matched (p : Pipeline.t) (t : t) : t = { t with matched = t.matched @ [ p ] }
let pipe_matched (paws : Pipeline.t list) (t : t) : t = List.fold_left (Fun.flip use_matched) t paws

(* ---- composition (compiled ONCE at serve, not per request) ---- *)

(* Fold the items into a paw list, collapsing each MAXIMAL RUN of described routes into one compiled
   {!Route_table} dispatch paw and leaving middleware paws in place. Ordering is preserved exactly —
   middleware declared after a route still only runs on fall-through — while a run of routes
   dispatches in O(1). The common shape (all middleware, then all routes) becomes [mw; …; one table]. *)
let compile_items (items : item list) : Pipeline.t =
  let paws = ref [] and run = ref [] in
  let infos = lazy (routes_of items) in
  let flush () = match !run with [] -> () | rs -> paws := Route_table.dispatch (Route_table.build (List.rev rs)) :: !paws; run := [] in
  let resolve r = match r.describe with None -> r.route | Some f -> { r.route with handler = f (Lazy.force infos) } in
  List.iter (function Route r -> run := resolve r :: !run | Mw p -> flush (); paws := p :: !paws) items;
  flush ();
  Pipeline.seq (List.rev !paws)

(* the matched phase travels with the request, and whoever answers a path asks it first *)
let handler (t : t) : Pipeline.t =
  let always = compile_items t.items in
  match t.matched with
  | [] -> always
  | paws ->
    let guard = Pipeline.seq paws in
    fun c -> Conn.check_answer (always (Conn.guard c guard))

(* duplicate (method, exact path) route declarations anywhere in the endpoint — for fail-at-boot
   validation by {!Paw.serve}; [] when the endpoint is clean *)
let conflicts (t : t) : string list = Route_table.conflicts (List.filter_map (function Route r -> Some r.route | Mw _ -> None) t.items)

(* the methods this endpoint DECLARES for [path] — a static exact route OR a [:param]/[*splat] pattern
   that matches — mirroring {!Route_table} matching exactly. The server unions this across every
   endpoint on the host AFTER they all decline, to answer [405] (with [Allow]) and automatic [OPTIONS]
   instead of a blanket [404]. Middleware items contribute nothing (they carry no method). *)
let allowed_methods (t : t) ~(path : string) : H.meth list =
  let names = Paw_path.split path in
  List.filter_map
    (function
      | Route { route = r; _ } ->
        if Option.is_some (Paw_pattern.read (Paw_pattern.of_string r.Route_table.path) names) then Some r.meth else None
      | Mw _ -> None)
    t.items
  |> List.sort_uniq compare

let max_body n t = { t with max_body = Some n }

(* what the route says that would match, a fixed path before one with parameters as in {!Route_table} *)
let body (t : t) : H.meth -> string -> Body.policy option =
  let otherwise = Option.map (fun n -> `Whole n) t.max_body in
  let routes = List.filter_map (function Route r -> Some (Paw_pattern.of_string r.route.Route_table.path, r) | Mw _ -> None) t.items in
  if List.for_all (fun (_, r) -> r.body = None) routes then fun _ _ -> otherwise
  else
    let fixed, others = List.partition (fun (pattern, _) -> Option.is_some (Paw_pattern.path pattern)) routes in
    let routes = fixed @ others in
    fun meth path ->
      let names = Paw_path.split path in
      let is_it (pattern, r) = Route_match.meth_matches r.route.Route_table.meth meth && Option.is_some (Paw_pattern.read pattern names) in
      match List.find_opt is_it routes with Some (_, { body = Some _ as body; _ }) -> body | _ -> otherwise

let name (t : t) : string = t.name
let hosts (t : t) : string list = t.hosts
