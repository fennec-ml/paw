(* A paw is a function that touches a connection, and everything is one: a route, a file, a login, a whole app. *)

type t = Conn.t -> Conn.t

(* not a fold, which would make a function for each request *)
let rec one_by_one c = function [] -> c | paw :: others -> if Conn.answered c then c else one_by_one (paw c) others
let seq paws c = one_by_one c paws
let pass c = c
let run_conn paw req = paw (Conn.make req)
let run paw req = match Conn.resp (run_conn paw req) with Some answer -> answer | None -> Http.text ~status:404 "404 Not Found"
let%fixture req ?(meth = Http.GET) path = Http.make_request ~meth ~path ()

let%test_unit "answered body" =
  let hits = ref [] in
  let tap name : t = fun c -> hits := name :: !hits; c in
  let answer : t = fun c -> Conn.text c "answered" in
  let p = seq [ tap "a"; answer; tap "b" ] in
  let r = run p (req "/") in
  Hunt_unit.check_eq "answered body" ~expected:"answered" ~got:r.Http.body

let%test "downstream skipped after answer" =
  let hits = ref [] in
  let tap name : t = fun c -> hits := name :: !hits; c in
  let answer : t = fun c -> Conn.text c "answered" in
  let _ = run (seq [ tap "a"; answer; tap "b" ]) (req "/") in
  List.rev !hits = [ "a" ]

let%test "empty pipeline 404" =
  (run (seq []) (req "/")).Http.status = 404

let%test "all-decline 404" =
  let tap _name : t = fun c -> c in
  (run (seq [ tap "x"; tap "y" ]) (req "/")).Http.status = 404

let on meth path handler =
  let pattern = Pattern.of_string path in
  let is_it c = Route_match.meth_matches meth (Conn.meth c) in
  match Pattern.path pattern with
  | Some path -> fun c -> if is_it c && Conn.path c = path then Conn.enter c handler else c
  | None ->
    fun c ->
      if not (is_it c) then c
      else match Pattern.read pattern (Path.split (Conn.path c)) with Some params -> Conn.enter (Conn.set_path_params c params) handler | None -> c

let get path = on GET path
let%test_unit "HEAD matches GET" =
  let app = seq
    [ get "/" (fun c -> Conn.html c "<h1>home</h1>") ] in
  Hunt_unit.check_eq "HEAD matches GET"
    ~expected:"<h1>home</h1>" ~got:(run app (req ~meth:Http.HEAD "/")).Http.body

let%test "no match -> 404" =
  let app = seq
    [ get "/api/ping" (fun c -> Conn.json c {|{"pong":true}|}) ] in
  (run app (req "/nope")).Http.status = 404

let%test "wrong method -> 404" =
  let app = seq
    [ get "/api/ping" (fun c -> Conn.json c {|{"pong":true}|}) ] in
  (run app (req ~meth:Http.DELETE "/api/ping")).Http.status = 404

let%test_unit "captures :id" =
  let app = seq
    [ get "/users/:id" (fun c -> Conn.text c (Option.value (Conn.path_param c "id") ~default:"?")) ] in
  Hunt_unit.check_eq "captures :id"
    ~expected:"42" ~got:(run app (req "/users/42")).Http.body

let%test_unit "splat captures the rest" =
  let app = seq
    [ get "/files/*rest" (fun c -> Conn.text c (Option.value (Conn.path_param c "rest") ~default:"?")) ] in
  Hunt_unit.check_eq "splat captures the rest"
    ~expected:"a/b/c.txt" ~got:(run app (req "/files/a/b/c.txt")).Http.body

let%test_unit "two params" =
  let app = seq
    [ get "/a/:x/b/:y" (fun c ->
        Conn.text c (Option.value (Conn.param c "x") ~default:"?" ^ "-"
                    ^ Option.value (Conn.param c "y") ~default:"?")) ] in
  Hunt_unit.check_eq "two params"
    ~expected:"1-2" ~got:(run app (req "/a/1/b/2")).Http.body

let%test "param count mismatch -> 404" =
  let app = seq
    [ get "/users/:id" (fun c -> Conn.text c (Option.value (Conn.path_param c "id") ~default:"?")) ] in
  (run app (req "/users/42/extra")).Http.status = 404

let%test "path param no match -> 404" =
  let app = seq
    [ get "/users/:id" (fun c -> Conn.text c (Option.value (Conn.path_param c "id") ~default:"?")) ] in
  (run app (req "/nope")).Http.status = 404

let%test_unit "path param beats query in param" =
  let app = seq
    [ get "/p/:id" (fun c -> Conn.text c (Option.value (Conn.param c "id") ~default:"?")) ] in
  Hunt_unit.check_eq "path param beats query in param"
    ~expected:"path"
    ~got:(run app (Http.make_request ~meth:Http.GET ~path:"/p/path" ~query_string:"id=query" ())).Http.body

let post path = on POST path
let%test_unit "GET route" =
  let app = seq
    [ get "/api/ping" (fun c -> Conn.json c {|{"pong":true}|});
      post "/api/ping" (fun c -> Conn.text c "posted");
      get "/" (fun c -> Conn.html c "<h1>home</h1>") ] in
  Hunt_unit.check_eq "GET route"
    ~expected:{|{"pong":true}|} ~got:(run app (req "/api/ping")).Http.body

let%test_unit "POST route (same path, diff method)" =
  let app = seq
    [ get "/api/ping" (fun c -> Conn.json c {|{"pong":true}|});
      post "/api/ping" (fun c -> Conn.text c "posted");
      get "/" (fun c -> Conn.html c "<h1>home</h1>") ] in
  Hunt_unit.check_eq "POST route"
    ~expected:"posted" ~got:(run app (req ~meth:Http.POST "/api/ping")).Http.body

let put path = on PUT path
let delete path = on DELETE path
let patch path = on PATCH path
let fallthrough answer c = match answer (Conn.req c) with Some resp -> Conn.enter c (fun c -> Conn.respond c resp) | None -> c
let%test_unit "fallthrough hit" =
  let ft = fallthrough (fun r -> if r.Http.path = "/f" then Some (Http.text "F") else None) in
  Hunt_unit.check_eq "fallthrough hit"
    ~expected:"F" ~got:(run (seq [ ft ]) (req "/f")).Http.body

let%test "fallthrough miss -> 404" =
  let ft = fallthrough (fun r -> if r.Http.path = "/f" then Some (Http.text "F") else None) in
  (run (seq [ ft ]) (req "/g")).Http.status = 404
