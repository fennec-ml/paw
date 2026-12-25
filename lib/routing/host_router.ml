(* See host_router.mli. The validated, sorted host->endpoint table. The ONLY way to obtain one is
   [build], which enforces every routing invariant once — names non-empty/clean/unique, every
   pattern parses, AT MOST ONE catch-all, no two endpoints claiming the same pattern — and sorts the
   specific patterns most-specific-first. So the server holds a table whose illegal states are
   unrepresentable, and [route] is a total walk: most-specific match, else the single default, else
   None (an unknown host with no "*" → the caller 404s, never a misroute to the wrong tenant).

   [build] reports ALL errors at once so the developer fixes everything in one pass — not a
   fix-run-fix-run cycle. *)

module P = Host_pattern

type 'ep entry = { name : string; patterns : P.t list; ep : 'ep }

type 'ep t = {
  trie : 'ep Host_trie.t; (* O(1) exact / O(depth) suffix matching — replaces the linear scan *)
  default : 'ep list; (* the "*" catch-all owners' payloads, in declaration order (tried last) *)
  entries : 'ep entry list; (* as DECLARED (declaration order) — for dev port allocation + banner *)
  has_specific : bool; (* any non-catch-all pattern? if not, [route_all] skips the Host parse entirely *)
}

type error =
  | Bad_name of string
  | Duplicate_name of string
  | No_patterns of string
  | Bad_pattern of string * string

let name_ok n = n <> "" && not (String.exists (fun c -> c = ' ' || c = '=' || c = '\t' || c = '\n') n)

let parse_entry (name, raws, ep) =
  let errs = ref [] in
  if not (name_ok name) then errs := Bad_name name :: !errs;
  if raws = [] then errs := No_patterns name :: !errs;
  let patterns =
    List.filter_map
      (fun r -> match P.of_string r with Ok p -> Some p | Error msg -> errs := Bad_pattern (name, msg) :: !errs; None)
      raws
  in
  match !errs with [] -> Ok { name; patterns; ep } | es -> Error es

let build (inputs : (string * string list * 'ep) list) : ('ep t, error list) result =
  let errs = ref [] in
  let entries =
    List.filter_map
      (fun x -> match parse_entry x with Ok e -> Some e | Error es -> errs := es @ !errs; None)
      inputs
  in
  (* duplicate names *)
  let seen_names = Hashtbl.create 8 in
  List.iter
    (fun e ->
      if Hashtbl.mem seen_names e.name then errs := Duplicate_name e.name :: !errs
      else Hashtbl.replace seen_names e.name ())
    entries;
  match List.rev !errs with
  | _ :: _ as all_errs -> Error all_errs
  | [] ->
    (* Overlap is first-class: several endpoints may share a pattern (even "*"). They're tried in
       declaration order, most-specific tier first (see {!route_all}). build only guarantees names
       are clean/unique and patterns parse — NOT that patterns are disjoint. *)
    let all_patterns = List.concat_map (fun e -> List.filter_map (fun p -> if p = P.Any then None else Some (p, e.ep)) e.patterns) entries in
    let trie = Host_trie.build all_patterns in
    let default = List.filter_map (fun e -> if List.mem P.Any e.patterns then Some e.ep else None) entries in
    Ok { trie; default; entries; has_specific = all_patterns <> [] }

(* Every endpoint that answers [host], most-specific-first, with the catch-all(s) appended last —
   the exact order the server tries them: it runs each on a fresh conn and the first to ANSWER
   wins; a declining endpoint (no route matched) falls through to the next, having left no trace. *)
let route_all (t : 'ep t) ~(host : string) : 'ep list =
  (* no specific patterns ⇒ every host resolves to the catch-all owners; skip parsing the Host header *)
  if t.has_specific then Host_trie.lookup_all t.trie ~host @ t.default else t.default

(* The single most-specific endpoint — the head of {!route_all}. *)
let route (t : 'ep t) ~(host : string) : 'ep option =
  match route_all t ~host with x :: _ -> Some x | [] -> None

let entries (t : 'ep t) = t.entries

let describe_error = function
  | Bad_name n -> Printf.sprintf "endpoint name %S is empty or contains whitespace/'='" n
  | Duplicate_name n -> Printf.sprintf "two endpoints share the name %S" n
  | No_patterns n -> Printf.sprintf "endpoint %S declares no host patterns" n
  | Bad_pattern (n, msg) -> Printf.sprintf "endpoint %S: %s" n msg

let describe_errors errs = String.concat "\n" (List.map describe_error errs)
