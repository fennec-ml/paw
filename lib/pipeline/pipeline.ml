(* A paw is a function that touches a connection, and everything is one: a route, a file, a login, a whole app. *)

type t = Conn.t -> Conn.t

(* not a fold, which would make a function for each request *)
let rec one_by_one c = function [] -> c | paw :: others -> if Conn.answered c then c else one_by_one (paw c) others
let seq paws c = one_by_one c paws
let pass c = c
let run_conn paw req = paw (Conn.make req)
let run paw req = match Conn.resp (run_conn paw req) with Some answer -> answer | None -> Http.text ~status:404 "404 Not Found"

let on meth path handler =
  let pattern = Paw_pattern.of_string path in
  let is_it c = Route_match.meth_matches meth (Conn.meth c) in
  match Paw_pattern.path pattern with
  | Some path -> fun c -> if is_it c && Conn.path c = path then Conn.enter c handler else c
  | None ->
    fun c ->
      if not (is_it c) then c
      else match Paw_pattern.read pattern (Paw_path.split (Conn.path c)) with Some params -> Conn.enter (Conn.set_path_params c params) handler | None -> c

let get path = on GET path
let post path = on POST path
let put path = on PUT path
let delete path = on DELETE path
let patch path = on PATCH path
let fallthrough answer c = match answer (Conn.req c) with Some resp -> Conn.enter c (fun c -> Conn.respond c resp) | None -> c
