(* The compiled within-endpoint route dispatcher. An endpoint's declared routes are compiled ONCE (at
   serve, see {!Endpoint.handler}) into this table; the per-request hot path is then:

     - a single O(1) hash lookup keyed on the request path STRING itself — zero allocation, and
       independent of how many routes the endpoint has, then
     - only when there are parameterised routes AND the static lookup didn't answer, an ordered
       match of names over the (few) [:param]/[*splat] routes.

   So a static-only endpoint dispatches in O(1) with no allocation on the routing step. Every helper
   is top-level (no per-request closures). The table DECLINES (returns the conn untouched) when no
   route matches, so the endpoint falls through to the next paw / endpoint exactly as before.

   Precedence: a static (exact) route beats a parameterised one for the same path — most-specific
   wins, as every mainstream router does — and among parameterised routes, declaration order. A
   duplicate (method, exact path) keeps the first declared (the old first-match-wins behaviour);
   {!conflicts} surfaces such duplicates for fail-at-boot. *)

module H = Http

type handler = Conn.t -> Conn.t

(* a route as DECLARED by a verb: its method, its literal pattern, and the userland handler (which may
   read captured path params off the conn) *)
type route = { meth : H.meth; path : string; handler : handler }

type t = {
  static : (string, (H.meth * handler) list) Hashtbl.t; (* exact path -> handlers by method, decl order *)
  dynamic : (H.meth * Paw_pattern.t * string * handler) list; (* in the order of declaration *)
}

(* compile a run of declared routes into the table. A duplicate (method, exact path) keeps the FIRST
   declared (matching the old scan); use {!conflicts} to reject the ambiguity at boot instead. *)
let build (routes : route list) : t =
  let static = Hashtbl.create (max 1 (List.length routes)) in
  let dynamic = ref [] in
  List.iter
    (fun r ->
      let pattern = Paw_pattern.of_string r.path in
      match Paw_pattern.path pattern with
      | None -> dynamic := (r.meth, pattern, r.path, r.handler) :: !dynamic
      | Some path ->
        let cur = match Hashtbl.find_opt static path with Some l -> l | None -> [] in
        if not (List.exists (fun (m, _) -> m = r.meth) cur) then Hashtbl.replace static path (cur @ [ (r.meth, r.handler) ]))
    routes;
  { static; dynamic = List.rev !dynamic }

(* duplicate (method, exact path) declarations — for fail-at-boot validation; [] if the run is clean *)
let conflicts (routes : route list) : string list =
  let seen = Hashtbl.create 16 in
  List.filter_map
    (fun r ->
      match Paw_pattern.(path (of_string r.path)) with
      | None -> None
      | Some path when Hashtbl.mem seen (r.meth, path) -> Some (Printf.sprintf "route %s %s is declared more than once" (H.string_of_meth r.meth) path)
      | Some path -> Hashtbl.replace seen (r.meth, path) (); None)
    routes

(* run the handler whose method satisfies [m] among a path's routes; decline (return the conn) if none
   does. Top-level + option-free, for the static fast path. *)
let rec run_meth m conn = function [] -> conn | (rm, h) :: rest -> if Route_match.meth_matches rm m then begin Conn.set_route conn (Conn.path conn); Conn.enter conn h end else run_meth m conn rest

(* like {!run_meth} but reports "no method matched" so the caller can fall through to dynamic routes *)
let rec find_meth m = function [] -> None | (rm, h) :: rest -> if Route_match.meth_matches rm m then Some h else find_meth m rest

(* the first parameterised route matching the method and the path's names; declines (returns conn) if none *)
let rec match_dynamic m names conn = function
  | [] -> conn
  | (rm, pattern, route, h) :: rest ->
    if Route_match.meth_matches rm m then (match Paw_pattern.read pattern names with Some ps -> Conn.set_route conn route; Conn.enter (Conn.set_path_params conn ps) h | None -> match_dynamic m names conn rest)
    else match_dynamic m names conn rest

(* the dispatch paw — built once, run per request *)
let dispatch (t : t) : handler =
  if t.dynamic = [] then
    (* the common case: no parameterised routes — pure O(1) static dispatch, option-free on a hit *)
    fun conn -> ( match Hashtbl.find_opt t.static (Conn.path conn) with Some hs -> run_meth (Conn.meth conn) conn hs | None -> conn)
  else fun conn ->
    let p = Conn.path conn and m = Conn.meth conn in
    match Hashtbl.find_opt t.static p with
    | Some hs -> ( match find_meth m hs with Some h -> Conn.set_route conn p; Conn.enter conn h | None -> match_dynamic m (Paw_path.split p) conn t.dynamic)
    | None -> match_dynamic m (Paw_path.split p) conn t.dynamic
