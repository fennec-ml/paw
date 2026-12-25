(* Endpoint. *)
open Endpoint
module H = Http

let req_ ?(meth = H.GET) path = H.make_request ~meth ~path ()

let%test "describe: the endpoint's own routes and docs, itself included, computed once" =
  let e = make ~name:"api" ()
          |> describe "/v1" (fun rs c -> Conn.text c (String.concat ";" (List.map (fun r -> H.string_of_meth r.meth ^ " " ^ r.path ^ " " ^ r.doc) rs)))
          |> get "/v1/things/:id" (fun c -> c) ~doc:"one thing"
          |> use (fun c -> c)
          |> post "/v1/things" (fun c -> c) in
  (Pipeline.run (handler e) (req_ "/v1")).H.body = "GET /v1 this description;GET /v1/things/:id one thing;POST /v1/things "
  && List.length (routes e) = 3 && conflicts e = []

let%test "api route" =
  let e = make ~name:"app" ~hosts:[ "app.example.com" ] ()
          |> get "/api/health" (fun c -> Conn.json c {|{"ok":true}|})
          |> get "/" (fun c -> Conn.html c "<h1>home</h1>") in
  (Pipeline.run (handler e) (req_ "/api/health")).H.body = {|{"ok":true}|}

let%test "home route" =
  let e = make ~name:"app" ~hosts:[ "app.example.com" ] ()
          |> get "/api/health" (fun c -> Conn.json c {|{"ok":true}|})
          |> get "/" (fun c -> Conn.html c "<h1>home</h1>") in
  (Pipeline.run (handler e) (req_ "/")).H.body = "<h1>home</h1>"

let%test "unmatched 404" =
  let e = make ~name:"app" ~hosts:[ "app.example.com" ] ()
          |> get "/api/health" (fun c -> Conn.json c {|{"ok":true}|})
          |> get "/" (fun c -> Conn.html c "<h1>home</h1>") in
  (Pipeline.run (handler e) (req_ "/nope")).H.status = 404

(* [app] carries the render's HTTP status: a matched SSR page is 200; an unmatched one returns its own
   not_found body WITH a real 404 (not a soft-404); [None] declines so the request falls through to the
   endpoint's own 404. This status channel is what lets an SSR app avoid soft-404s. *)
let%test "app render carries a 200 status" =
  let e = make ~name:"ssr" ~hosts:[ "*" ] ()
          |> app (fun path -> if path = "/" then Some (fun () -> `Html (200, "<h1>home</h1>")) else None) in
  let r = Pipeline.run (handler e) (req_ "/") in
  r.H.status = 200 && r.H.body = "<h1>home</h1>"

(* the renderer sees the query too (an isomorphic app reads its search params during SSR); a request
   without one hands over the bare path, so a path-keyed renderer is untouched *)
let%test "app renderer gets the request target: path + ?query when present" =
  let seen = ref [] in
  let e = make ~name:"ssr" ~hosts:[ "*" ] () |> app (fun t -> Some (fun () -> seen := t :: !seen; `Html (200, ""))) in
  ignore (Pipeline.run (handler e) (H.make_request ~meth:H.GET ~path:"/den" ~query_string:"slow=1&x=a%20b" ()));
  ignore (Pipeline.run (handler e) (req_ "/den"));
  List.rev !seen = [ "/den?slow=1&x=a%20b"; "/den" ]

(* a page's server-only fetcher reads per-request state (session, cookies, user) through the ambient
   conn the render runs under — and nothing outside a render sees it *)
let%test "app render sees its request as Conn.current (cookies readable), and only during the render" =
  let seen = ref None in
  let e = make ~name:"ssr" ~hosts:[ "*" ] ()
          |> app (fun _ -> Some (fun () -> seen := Option.bind (Conn.current ()) (fun c -> Conn.cookie c "cart"); `Html (200, ""))) in
  ignore (Pipeline.run (handler e) (H.make_request ~meth:H.GET ~path:"/" ~headers:[ ("cookie", "cart=goggles:2") ] ()));
  !seen = Some "goggles:2" && Conn.current () = None

let%test "a form handler runs with its conn as Conn.current" =
  let seen = ref None in
  let e = make ~name:"f" ~hosts:[ "*" ] ()
          |> form "/checkout" (fun c -> seen := Option.map Conn.path (Conn.current ()); Conn.text c "ok") in
  ignore (Pipeline.run (handler e) (req_ "/checkout"));
  !seen = Some "/checkout"

let%test "app render carries a custom-body 404 (no soft-404)" =
  let e = make ~name:"ssr" ~hosts:[ "*" ] () |> app (fun _ -> Some (fun () -> `Html (404, "<h1>lost</h1>"))) in
  let r = Pipeline.run (handler e) (req_ "/anything") in
  r.H.status = 404 && r.H.body = "<h1>lost</h1>"

let%test "app None declines to the endpoint's own 404" =
  let e = make ~name:"ssr" ~hosts:[ "*" ] () |> app (fun _ -> None) in
  (Pipeline.run (handler e) (req_ "/anything")).H.status = 404

let%test "name is carried" =
  let e = make ~name:"app" ~hosts:[ "app.example.com" ] () in
  name e = "app"

let%test "hosts are carried" =
  let e = make ~name:"app" ~hosts:[ "app.example.com" ] () in
  hosts e = [ "app.example.com" ]

let%test "guard halts" =
  let guard : Pipeline.t = fun c -> if Conn.path c = "/blocked" then Conn.text ~status:403 c "no" else c in
  let e2 = make ~name:"guarded" () |> use guard
           |> get "/blocked" (fun c -> Conn.text c "should-not-reach")
           |> get "/ok" (fun c -> Conn.text c "ok") in
  (Pipeline.run (handler e2) (req_ "/blocked")).H.status = 403

let%test "guard passes others" =
  let guard : Pipeline.t = fun c -> if Conn.path c = "/blocked" then Conn.text ~status:403 c "no" else c in
  let e2 = make ~name:"guarded" () |> use guard
           |> get "/blocked" (fun c -> Conn.text c "should-not-reach")
           |> get "/ok" (fun c -> Conn.text c "ok") in
  (Pipeline.run (handler e2) (req_ "/ok")).H.body = "ok"

let%test "hosts default to the catch-all" =
  let e2 = make ~name:"guarded" () in
  hosts e2 = [ "*" ]

let%test "matched route -> auth runs, gets 401" =
  let auth_paw : Pipeline.t = fun c -> Conn.text ~status:401 c "unauthorized" in
  let e3 = make ~name:"secured" ()
           |> get "/api/secret" (fun c -> Conn.text c "top secret")
           |> pipe_matched [ auth_paw ] in
  (Pipeline.run (handler e3) (req_ "/api/secret")).H.status = 401

let%test_unit "auth DID run on a matched route" =
  let auth_ran = ref false in
  let auth_paw : Pipeline.t = fun c -> auth_ran := true; Conn.text ~status:401 c "unauthorized" in
  let e3 = make ~name:"secured" ()
           |> get "/api/secret" (fun c -> Conn.text c "top secret")
           |> pipe_matched [ auth_paw ] in
  let _ = Pipeline.run (handler e3) (req_ "/api/secret") in
  Hunt_unit.check "auth ran" !auth_ran

let%test "unmatched -> 404 (not 401 from auth)" =
  let auth_paw : Pipeline.t = fun c -> Conn.text ~status:401 c "unauthorized" in
  let e3 = make ~name:"secured" ()
           |> get "/api/secret" (fun c -> Conn.text c "top secret")
           |> pipe_matched [ auth_paw ] in
  (Pipeline.run (handler e3) (req_ "/nonexistent")).H.status = 404

let%test_unit "auth did NOT run on an unmatched route" =
  let auth_ran = ref false in
  let auth_paw : Pipeline.t = fun c -> auth_ran := true; Conn.text ~status:401 c "unauthorized" in
  let e3 = make ~name:"secured" ()
           |> get "/api/secret" (fun c -> Conn.text c "top secret")
           |> pipe_matched [ auth_paw ] in
  auth_ran := false;
  let _ = Pipeline.run (handler e3) (req_ "/nonexistent") in
  Hunt_unit.check "auth did not run" (not !auth_ran)

let%test_unit "matched route gets the header stamp" =
  let stamp : Pipeline.t = fun c -> Conn.before_send c (fun r -> { r with H.headers = ("X-Auth", "ok") :: r.H.headers }) in
  let e4 = make ~name:"stamped" ()
           |> get "/api/data" (fun c -> Conn.text c "data")
           |> pipe_matched [ stamp ] in
  let conn4 = Pipeline.run_conn (handler e4) (req_ "/api/data") in
  let resp4 = Conn.apply_before_send conn4 (Option.get (Conn.resp conn4)) in
  Hunt_unit.check "X-Auth header stamp" (List.assoc_opt "X-Auth" resp4.H.headers = Some "ok")

let%test "flat (no pipe_matched) still works" =
  let e5 = make ~name:"flat" () |> get "/ok" (fun c -> Conn.text c "ok") in
  (Pipeline.run (handler e5) (req_ "/ok")).H.body = "ok"

let%test "flat unmatched -> 404" =
  let e5 = make ~name:"flat" () |> get "/ok" (fun c -> Conn.text c "ok") in
  (Pipeline.run (handler e5) (req_ "/nope")).H.status = 404

let guarded_by_ guard routes = handler (make ~name:"guarded" () |> routes |> use_matched guard)
let no_ c = Conn.text ~status:401 c "no"

let%test_unit "whoever is not let in has done nothing, by whatever kind of route" =
  let done_ = ref 0 in
  let handle c = incr done_; Conn.text c "done" in
  let page _ = Some (fun () -> incr done_; `Html (200, "<h1>done</h1>")) in
  let ways =
    [ ("a route", H.DELETE, "/v1/trails", delete "/v1/trails" handle); ("one with names in it", H.POST, "/v1/trails/7", post "/v1/trails/:id" handle);
      ("a form", H.POST, "/checkout", form "/checkout" handle); ("a page", H.GET, "/", app page); ("a page below", H.GET, "/tool/x", app ~at:"/tool" page);
      ("a route that is a paw", H.POST, "/hook", use (Pipeline.post "/hook" handle));
      ("a paw that says whose it is", H.POST, "/own", use (fun c -> if Conn.path c = "/own" then Conn.enter c handle else c));
      ("several of them", H.PUT, "/a/7", use (Pipeline.seq [ Pipeline.get "/a" handle; Pipeline.put "/a/:id" handle ])) ]
  in
  List.iter
    (fun (what, meth, path, routes) ->
      let status guard = (Pipeline.run (guarded_by_ guard routes) (H.make_request ~meth ~path ())).H.status in
      Hunt_unit.check_eq what ~show:string_of_int ~expected:401 ~got:(status no_);
      Hunt_unit.check_eq (what ^ ": nothing was done") ~show:string_of_int ~expected:0 ~got:!done_;
      Hunt_unit.check_eq (what ^ ", let in") ~show:string_of_int ~expected:200 ~got:(status Fun.id);
      Hunt_unit.check_eq (what ^ ": it was done once") ~show:string_of_int ~expected:1 ~got:!done_;
      done_ := 0)
    ways

let%test "the guard knows what the route has matched, and the handler what the guard has found out" =
  let who = Assigns.key "who" in
  let guard c = if Conn.path_param c "org" = Some "den" then Conn.assign c who "ada" else no_ c in
  let e = guarded_by_ guard (get "/orgs/:org" (fun c -> Conn.text c (Conn.get_exn c who))) in
  (Pipeline.run e (req_ "/orgs/den")).H.body = "ada" && (Pipeline.run e (req_ "/orgs/other")).H.status = 401

let%test_unit "one after the other, up to the first that answers, and once for a request" =
  let asked = ref [] in
  let paw name answer c = asked := name :: !asked; answer c in
  let run guards routes path =
    asked := [];
    let r = Pipeline.run (handler (make ~name:"g" () |> routes |> pipe_matched guards)) (req_ path) in
    (r.H.status, List.rev !asked)
  in
  let twice t = t |> app (fun _ -> None) |> get "/a" (fun c -> Conn.text c "a") in
  Hunt_unit.check "all of them, once" (run [ paw "1" Fun.id; paw "2" Fun.id ] twice "/a" = (200, [ "1"; "2" ]));
  Hunt_unit.check "none behind the one that answers" (run [ paw "1" no_; paw "2" Fun.id ] twice "/a" = (401, [ "1" ]));
  Hunt_unit.check "nobody asks for what there is not" (run [ paw "1" no_ ] (get "/a" (fun c -> Conn.text c "a")) "/b" = (404, []))

let%test_unit "what no route has answered" =
  let ask ?(meth = H.GET) guard first = Pipeline.run (guarded_by_ guard (use first)) (H.make_request ~meth ~path:"/" ~host:"example.com" ()) in
  let status ?meth first = (ask ?meth no_ first).H.status in
  let secret c = Conn.text c "secret" ~headers:[ ("set-cookie", "key=1"); ("x-of", "it") ] in
  let kept = ask no_ secret and given = ask (fun c -> Conn.set_header c "x-guard" "1") secret in
  Hunt_unit.check "a paw that answers by itself is checked afterwards" (kept.H.status = 401 && kept.H.body = "no");
  Hunt_unit.check "with all that it has said" (List.for_all (fun (name, _) -> name = "content-type") kept.H.headers);
  Hunt_unit.check "and whoever is let in gets all of it"
    (given.H.status = 200 && given.H.body = "secret" && List.for_all (fun name -> List.mem_assoc name given.H.headers) [ "set-cookie"; "x-of"; "x-guard" ]);
  Hunt_unit.check "a stream, too" (status (fun c -> Conn.send_chunked c (fun emit -> emit "secret")) = 401);
  Hunt_unit.check "but nobody is asked for a password before they are sent to https" (status (Force_https.make ()) / 100 = 3);
  Hunt_unit.check "what was refused stays refused" (status (fun c -> Conn.text ~status:413 c "too large") = 413);
  let tries = ref 0 in
  let guess c = incr tries; no_ c in
  let limited = handler (make ~name:"g" () |> use (Rate_limit.make ~capacity:2 ~per_second:0.001 ()) |> get "/" (fun c -> Conn.text c "in") |> use_matched guess) in
  Hunt_unit.check "so that a limit in front of a password counts" (List.init 5 (fun _ -> (Pipeline.run limited (req_ "/")).H.status) = [ 401; 401; 429; 429; 429 ] && !tries = 2);
  Hunt_unit.check "and a browser that asks beforehand has no password yet" (status ~meth:H.OPTIONS (fun c -> Conn.text ~status:204 c "") = 204)

(* mirror the server's [handle_conn] loop: a fresh conn per attempt, first answered wins *)
let first_answer req endpoints =
  let rec go = function
    | [] -> None
    | e :: rest ->
      let c = Pipeline.run_conn (handler e) req in
      if Conn.answered c then Some c else go rest
  in
  go endpoints

let%test_unit "overlap: request for B's route falls through A; A's matched auth never fires" =
  let auth_ran = ref false in
  let a = make ~name:"auth" ~hosts:[ "app.com" ] ()
          |> get "/admin" (fun c -> Conn.text c "admin")
          |> use_matched (fun c -> auth_ran := true; Conn.text ~status:401 c "no") in
  let b = make ~name:"public" ~hosts:[ "app.com" ] () |> get "/public" (fun c -> Conn.text c "public") in
  let body = match first_answer (req_ "/public") [ a; b ] with Some c -> (Option.get (Conn.resp c)).H.body | None -> "none" in
  Hunt_unit.check "B answered /public" (body = "public");
  Hunt_unit.check "A's matched auth did NOT fire on the fall-through" (not !auth_ran)

let%test "overlap: request for A's own route is answered by A (auth fires)" =
  let a = make ~name:"auth" ~hosts:[ "app.com" ] ()
          |> get "/admin" (fun c -> Conn.text c "admin")
          |> use_matched (fun c -> Conn.text ~status:401 c "no") in
  let b = make ~name:"public" ~hosts:[ "app.com" ] () |> get "/public" (fun c -> Conn.text c "public") in
  (match first_answer (req_ "/admin") [ a; b ] with Some c -> (Option.get (Conn.resp c)).H.status | None -> 0) = 401

let%test "overlap: a declining endpoint's before_send leaves no trace on the next" =
  let a = make ~name:"a" ~hosts:[ "app.com" ] ()
          |> use (fun c -> Conn.before_send c (fun r -> { r with H.headers = ("X-From-A", "1") :: r.H.headers }))
          |> get "/a" (fun c -> Conn.text c "a") in
  let b = make ~name:"b" ~hosts:[ "app.com" ] () |> get "/b" (fun c -> Conn.text c "b") in
  match first_answer (req_ "/b") [ a; b ] with
  | Some c -> List.assoc_opt "X-From-A" (Conn.apply_before_send c (Option.get (Conn.resp c))).H.headers = None
  | None -> false

let%test "overlap: all decline -> no answer (the server then 404s)" =
  let a = make ~name:"a" ~hosts:[ "app.com" ] () |> get "/a" (fun c -> Conn.text c "a") in
  let b = make ~name:"b" ~hosts:[ "app.com" ] () |> get "/b" (fun c -> Conn.text c "b") in
  first_answer (req_ "/neither") [ a; b ] = None

let%test "conflicts: duplicate GET path is flagged" =
  let e = make ~name:"x" () |> get "/a" (fun c -> c) |> get "/a" (fun c -> c) in
  List.length (conflicts e) = 1
let%test "conflicts: same path, different methods is clean (incl. form = GET+POST)" =
  let e = make ~name:"x" () |> get "/a" (fun c -> c) |> post "/a" (fun c -> c) |> form "/f" (fun c -> c) in
  conflicts e = []
let%test "conflicts: distinct routes + middleware are clean" =
  let e = make ~name:"x" () |> use (fun c -> c) |> get "/a" (fun c -> c) |> get "/b" (fun c -> c) in
  conflicts e = []
let%test "conflicts: a duplicate split across middleware is still flagged" =
  let e = make ~name:"x" () |> get "/a" (fun c -> c) |> use (fun c -> c) |> get "/a" (fun c -> c) in
  List.length (conflicts e) = 1

let%test "allowed_methods: a static path lists its declared methods" =
  let e = make ~name:"x" () |> get "/a" (fun c -> c) |> post "/a" (fun c -> c) |> get "/b" (fun c -> c) in
  let a = allowed_methods e ~path:"/a" in
  List.mem H.GET a && List.mem H.POST a && not (List.mem H.PUT a)
let%test "allowed_methods: a :param route matches a concrete path" =
  let e = make ~name:"x" () |> get "/u/:id" (fun c -> c) |> delete "/u/:id" (fun c -> c) in
  let a = allowed_methods e ~path:"/u/42" in
  List.mem H.GET a && List.mem H.DELETE a
let%test "allowed_methods: an unknown path is empty (→ a 404, not a 405)" = allowed_methods (make ~name:"x" () |> get "/a" (fun c -> c)) ~path:"/nope" = []
let%test "allowed_methods: middleware contributes nothing" = allowed_methods (make ~name:"x" () |> use (fun c -> c)) ~path:"/x" = []
