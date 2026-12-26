(* What Paw itself takes for a request, without sockets: the time, and how much memory it asks for. The second one matters as much, as
   all domains stop for the collection of what is thrown away.

   dune exec --release --workspace release.workspace bench/bench.exe *)

module H = Paw.Http

(* after some that do not count, so that all is in the caches *)
let bench name ~iters (f : unit -> unit) =
  for _ = 1 to max 1 (iters / 10) do f () done;
  Gc.full_major ();
  let a0 = Gc.allocated_bytes () in
  let t0 = Unix.gettimeofday () in
  for _ = 1 to iters do f () done;
  let t1 = Unix.gettimeofday () in
  let a1 = Gc.allocated_bytes () in
  let ns = (t1 -. t0) *. 1e9 /. float_of_int iters in
  let bytes = (a1 -. a0) /. float_of_int iters in
  Printf.printf "  %-40s %9.1f ns/op  %9.0f B/op\n%!" name ns bytes

let keep x = ignore (Sys.opaque_identity x)
let section s = Printf.printf "\n%s\n%!" s

let raw_small = "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"

(* a realistic browser GET: ~9 headers, query string *)
let raw_real =
  "GET /api/users/42?q=hello&page=2 HTTP/1.1\r\n\
   Host: app.example.com\r\n\
   User-Agent: Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36\r\n\
   Accept: text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8\r\n\
   Accept-Encoding: gzip, deflate, br\r\n\
   Accept-Language: en-US,en;q=0.9\r\n\
   Cookie: session=abc123def456; theme=dark; lang=en\r\n\
   Referer: https://app.example.com/dashboard\r\n\
   Connection: keep-alive\r\n\r\n"

let req_get = H.make_request ~meth:H.GET ~path:"/" ~headers:[ ("accept-encoding", "gzip") ] ()

let resp_small = { H.status = 200; headers = [ ("content-type", "text/plain; charset=utf-8") ]; body = String.make 200 'x' }
let resp_html = { H.status = 200; headers = [ ("content-type", "text/html; charset=utf-8") ]; body = String.make 8192 'h' }

(* an endpoint with [n] static routes; the request hits the LAST one (worst-case linear scan) *)
let endpoint_n n =
  let e = ref (Paw.endpoint ()) in
  for i = 1 to n do
    e := Paw.get (Printf.sprintf "/route/%d" i) (fun c -> Paw.text "ok" c) !e
  done;
  Paw.Endpoint.handler !e

let h1 = endpoint_n 1
let h10 = endpoint_n 10
let h50 = endpoint_n 50
let req_root = H.make_request ~meth:H.GET ~path:"/route/1" ~headers:[ ("host", "localhost"); ("accept-encoding", "gzip") ] ()
let req_last10 = H.make_request ~meth:H.GET ~path:"/route/10" ()
let req_last50 = H.make_request ~meth:H.GET ~path:"/route/50" ()

let router =
  match Paw.Host_router.build [ ("web", [ "*" ], ()); ("api", [ "api.example.com" ], ()); ("sub", [ "*.example.com" ], ()) ] with
  | Ok r -> r
  | Error _ -> failwith "bench: router build failed"

(* the most common app shape: a single catch-all endpoint *)
let router_single = match Paw.Host_router.build [ ("web", [ "*" ], ()) ] with Ok r -> r | Error _ -> failwith "bench: single router"

(* one full logical request: route → handler → materialize response → finalize *)
let full_request handler req () =
  let c = Paw.run_conn handler req in
  let resp = match Paw.Conn.resp c with Some r -> r | None -> H.text ~status:404 "" in
  keep (Paw.Parts.Responder.finalize ~now:1_700_000_000.0 ~req resp)

(* a realistic always-on production battery on a single route, vs the bare endpoint — the delta is
   exactly what the prebuilt paws add per request. The request flows THROUGH all of them: the guards
   pass (small body, no trailing slash, not /healthz) and the header paws register before_send hooks
   that run at finalize. *)
let h_bare = Paw.endpoint () |> Paw.get "/route/1" (fun c -> Paw.text "ok" c) |> Paw.Endpoint.handler

let h_battery =
  Paw.endpoint ()
  |> Paw.use (Paw.Request_id.make ())
  |> Paw.use (Paw.Security_headers.make ())
  |> Paw.use (Paw.Body_limit.make ~max_bytes:1_048_576 ())
  |> Paw.use (Paw.Normalize_path.make ())
  |> Paw.use (Paw.Health.make ())
  |> Paw.use (Paw.Cache_control.make "no-store")
  |> Paw.use (Paw.Set_header.make [ ("x-powered-by", "paw") ])
  |> Paw.use (Paw.Status_pages.make ())
  |> Paw.get "/route/1" (fun c -> Paw.text "ok" c)
  |> Paw.Endpoint.handler

let () =
  section "request parsing";
  (* the FULL call (timeout + scratch array) — a partial application would silently bench a closure *)
  let out = Paw.Parts.Http_parse.make_out () in
  let read raw () = keep (Paw.Parts.Request_head.read ~patience:Paw.Parts.Patience.none (Eio.Buf_read.of_string raw) out) in
  bench "parse: minimal GET (1 header)" ~iters:1_000_000 (read raw_small);
  bench "parse: realistic GET (9 headers + query)" ~iters:1_000_000 (read raw_real);

  section "headers of HTTP/2";
  let module Hpack = Paw.Parts.Hpack in
  let headers = [ (":status", "200"); ("content-type", "text/html; charset=utf-8"); ("content-length", "5120"); ("etag", "W/\"21bff77952068b2a\""); ("vary", "Accept-Encoding"); ("date", "Fri, 25 Dec 2026 10:40:05 GMT") ] in
  let ours = Hpack.table () and theirs = Hpack.table () and block = Buffer.create 100 in
  let put () = Buffer.clear block; List.iter (fun (name, value) -> Hpack.put ours block name value) headers in
  put ();
  ignore (Hpack.read theirs ~at_most:10_000 (Buffer.contents block));
  put ();
  let again = Buffer.contents block in
  bench "write: 6 headers of an answer" ~iters:1_000_000 put;
  bench "read: the same" ~iters:1_000_000 (fun () -> keep (Hpack.read theirs ~at_most:10_000 again));

  section "routing";
  bench "host route_all (exact, 3 endpoints)" ~iters:2_000_000 (fun () -> keep (Paw.Host_router.route_all router ~host:"api.example.com"));
  bench "host route_all (single catch-all)" ~iters:2_000_000 (fun () -> keep (Paw.Host_router.route_all router_single ~host:"anything.example.com"));
  bench "route dispatch (1 route)" ~iters:1_000_000 (fun () -> keep (Paw.run_conn h1 req_root));
  bench "route dispatch (10 routes, hit last)" ~iters:1_000_000 (fun () -> keep (Paw.run_conn h10 req_last10));
  bench "route dispatch (50 routes, hit last)" ~iters:500_000 (fun () -> keep (Paw.run_conn h50 req_last50));
  let holes = Paw.Endpoint.handler (List.fold_left (fun app i -> Paw.get (Printf.sprintf "/kind%d/:id/part/:part" i) (Paw.text "ok") app) (Paw.endpoint ()) (List.init 300 Fun.id)) in
  let req_holes = H.make_request ~meth:H.GET ~path:"/kind299/5/part/7" () in
  bench "route dispatch (300 routes with parameters, hit last)" ~iters:500_000 (fun () -> keep (Paw.run_conn holes req_holes));

  section "response finalization (ETag/compress/Date/Content-Length)";
  bench "finalize: 200B text" ~iters:500_000 (fun () -> keep (Paw.Parts.Responder.finalize ~now:1_700_000_000.0 ~req:req_get resp_small));
  bench "finalize: 8KB html (gzip)" ~iters:100_000 (fun () -> keep (Paw.Parts.Responder.finalize ~now:1_700_000_000.0 ~req:req_get resp_html));

  section "end to end (route + handler + finalize, no socket)";
  bench "full request: 1 route, small body" ~iters:500_000 (full_request h1 req_root);
  bench "full request: 10 routes, hit last" ~iters:500_000 (full_request h10 req_last10);

  section "middleware battery (the prebuilt-paws overhead: 8-paw stack vs bare, same route)";
  bench "full request: bare endpoint" ~iters:500_000 (full_request h_bare req_root);
  bench "full request: 8-paw battery" ~iters:500_000 (full_request h_battery req_root);

  Printf.printf "\n%!"
