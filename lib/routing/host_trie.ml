(* See host_trie.mli. A reversed-label trie for O(1) exact and O(depth) suffix host matching.

   Hosts are split on '.', reversed, and walked from the TLD down. Each node uses a Hashtbl for
   O(1) child lookup. Two kinds of match terminate at a node:

     - EXACT: all labels consumed and the node carries payload(s). "admin.acme.com" = the path
       com → acme → admin, payload on the "admin" node.
     - WILDCARD (suffix): the node carries wildcard payload(s) AND there are remaining labels to
       consume. "*.acme.com" = the path com → acme, wildcard on the "acme" node. Matches
       "x.acme.com" (1 remaining label) and "a.b.acme.com" (2 remaining) but NOT "acme.com"
       (0 remaining — the "one or more leading labels" requirement).

   {!lookup_all} returns EVERY matching endpoint, most-specific-first: the node's exact payloads,
   then wildcards from the DEEPEST node up (a deeper "*.api.acme.com" before a shallower
   "*.acme.com"), each level in declaration (insertion) order. {!lookup} keeps the old single-best
   shape (the head of {!lookup_all}). Overlap is first-class — a node may carry several endpoints
   (the router validated names, not pattern uniqueness), so each marker is a list.

   Built once at startup from a pattern list (in declaration order), so construction is imperative
   and lookup is pure and allocation-light. *)

type 'ep node = {
  children : (string, 'ep node) Hashtbl.t;
  mutable payload : 'ep list; (* exact matchers terminating here, in declaration order *)
  mutable wildcard : 'ep list; (* "*."-suffix matchers anchored here, in declaration order *)
}

type 'ep t = { root : 'ep node }

let make_node () = { children = Hashtbl.create 4; payload = []; wildcard = [] }

let split_labels (s : string) : string list =
  String.split_on_char '.' s |> List.filter (fun l -> l <> "")

let build (patterns : (Host_pattern.t * 'ep) list) : 'ep t =
  let root = make_node () in
  List.iter
    (fun (pat, ep) ->
      match pat with
      | Host_pattern.Any -> () (* held outside the trie by Host_router *)
      | Host_pattern.Exact host ->
        let labels = List.rev (split_labels host) in
        let node =
          List.fold_left
            (fun n label ->
              match Hashtbl.find_opt n.children label with
              | Some child -> child
              | None ->
                let child = make_node () in
                Hashtbl.replace n.children label child;
                child)
            root labels
        in
        node.payload <- node.payload @ [ ep ]
      | Host_pattern.Suffix suf ->
        (* suf is ".acme.com" (leading dot); strip it to get the label path *)
        let host = if String.length suf > 0 && suf.[0] = '.' then String.sub suf 1 (String.length suf - 1) else suf in
        let labels = List.rev (split_labels host) in
        let node =
          List.fold_left
            (fun n label ->
              match Hashtbl.find_opt n.children label with
              | Some child -> child
              | None ->
                let child = make_node () in
                Hashtbl.replace n.children label child;
                child)
            root labels
        in
        node.wildcard <- node.wildcard @ [ ep ])
    patterns;
  { root }

(* Every endpoint matching [host], most-specific-first: the exact payloads at the fully-consumed
   node, then the wildcard payloads from the deepest matching node up to the shallowest. We prepend
   each node's wildcards as we descend, so the deepest (visited last) ends up at the FRONT — i.e.
   "*.api.acme.com" before "*.acme.com". Each list is already in declaration order. *)
let lookup_all (t : 'ep t) ~(host : string) : 'ep list =
  let host = Host_pattern.normalize host in
  let labels = List.rev (split_labels host) in
  let rec walk node labels wilds =
    (* a wildcard here matches only with ≥1 remaining label (the "*." requires a leading label) *)
    let wilds = if labels <> [] then node.wildcard @ wilds else wilds in
    match labels with
    | [] -> node.payload @ wilds (* exact (most specific) first, then suffixes deepest-first *)
    | label :: rest -> (
      match Hashtbl.find_opt node.children label with
      | Some child -> walk child rest wilds
      | None -> wilds (* dead end: the suffixes collected so far, deepest-first *))
  in
  walk t.root labels []

(* the single most-specific match (the head of {!lookup_all}); kept for callers that want one *)
let lookup (t : 'ep t) ~(host : string) : 'ep option =
  match lookup_all t ~host with x :: _ -> Some x | [] -> None
