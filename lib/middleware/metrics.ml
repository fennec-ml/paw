(* How many requests there were, and how long they took. The time is that of the request itself, the same as in the log. *)

let make report : Pipeline.t =
 fun c ->
  let meth = Http.string_of_meth (Conn.meth c) and path = Conn.path c in
  Conn.before_send c (fun r ->
      report ~meth ~path ~status:r.Http.status ~duration_ms:(float_of_int (Conn.elapsed_us c) /. 1000.0);
      r)

let%fixture req ?(meth = Http.GET) path = Http.make_request ~meth ~path ()
let%fixture finalize c = Conn.apply_before_send c (Option.value (Conn.resp c) ~default:(Http.text ~status:404 ""))

let%test "reports method/path/status at send" =
  let seen = ref None in
  let mp = make (fun ~meth ~path ~status ~duration_ms:_ -> seen := Some (meth, path, status)) in
  let c = mp (Conn.make (req ~meth:Http.POST "/m")) in
  let c = Conn.text ~status:201 c "ok" in
  let _ = finalize c in
  !seen = Some ("POST", "/m", 201)

(* for Prometheus *)

(* A client can ask for any path with any method, and each of them would be a row for ever. So a row has the route, and a method that is one. *)
type row = { meth : string; route : string; status : int }

module Rows = Map.Make (struct
  type t = row

  let compare a b = match compare a.route b.route with 0 -> compare (a.meth, a.status) (b.meth, b.status) | n -> n
end)

(* [fell.(i)] took no longer than the [i]th bound, and longer than those before *)
type counts = { fell : int Atomic.t array; total_us : int Atomic.t }

let usual = [ 0.001; 0.0025; 0.005; 0.01; 0.025; 0.05; 0.1; 0.25; 0.5; 1.; 2.5; 10. ]

let rec counts_of rows bounds row =
  let known = Atomic.get rows in
  match Rows.find_opt row known with
  | Some counts -> counts
  | None ->
    let counts = { fell = Array.init (Array.length bounds + 1) (fun _ -> Atomic.make 0); total_us = Atomic.make 0 } in
    if Atomic.compare_and_set rows known (Rows.add row counts known) then counts else counts_of rows bounds row

let escaped text =
  let out = Buffer.create (String.length text) in
  String.iter (function '\\' -> Buffer.add_string out {|\\|} | '"' -> Buffer.add_string out {|\"|} | '\n' -> Buffer.add_string out {|\n|} | c -> Buffer.add_char out c) text;
  Buffer.contents out

let written rows bounds ~more =
  let out = Buffer.create 4096 in
  let say fmt = Printf.bprintf out fmt in
  let name = "http_request_duration_seconds" in
  say "# HELP %s How long requests took, by route.\n# TYPE %s histogram\n" name name;
  Rows.iter
    (fun { meth; route; status } { fell; total_us } ->
      let labels = Printf.sprintf {|method="%s",route="%s",status="%d"|} meth (escaped route) status in
      let sum = ref 0 in
      Array.iteri
        (fun i n ->
          sum := !sum + Atomic.get n;
          say "%s_bucket{%s,le=\"%s\"} %d\n" name labels (if i < Array.length bounds then Printf.sprintf "%g" bounds.(i) else "+Inf") !sum)
        fell;
      say "%s_sum{%s} %.6f\n%s_count{%s} %d\n" name labels (float_of_int (Atomic.get total_us) /. 1e6) name labels !sum)
    (Atomic.get rows);
  say "# HELP ocaml_heap_bytes Memory that the garbage collector has from the system.\n# TYPE ocaml_heap_bytes gauge\nocaml_heap_bytes %d\n"
    ((Gc.quick_stat ()).heap_words * (Sys.word_size / 8));
  Buffer.add_string out (more ());
  Buffer.contents out

let%test "each time falls below its bound, and none is lost" =
  let bounds = [| 0.001; 1. |] and rows = Atomic.make Rows.empty and row = { meth = "GET"; route = {|a"b\c|}; status = 200 } in
  let counts = counts_of rows bounds row in
  Atomic.set counts.fell.(0) 2; Atomic.set counts.fell.(1) 3; Atomic.set counts.fell.(2) 4; Atomic.set counts.total_us 1_500_000;
  let page = written rows bounds ~more:(fun () -> "") in
  List.for_all (Hunt_unit.contains page)
    [ {|route="a\"b\\c",status="200",le="0.001"} 2|}; {|le="1"} 5|}; {|le="+Inf"} 9|}; {|_sum{method="GET",route="a\"b\\c",status="200"} 1.500000|} ]

type prometheus = { count : Pipeline.t; page : Pipeline.t }

let prometheus ?(bounds = usual) ?(more = fun () -> "") () =
  let bounds = Array.of_list (List.sort_uniq compare bounds) and rows = Atomic.make Rows.empty in
  let limits = Array.map (fun seconds -> int_of_float (seconds *. 1e6)) bounds in
  let count c =
    Conn.before_send c (fun r ->
        let meth = match Conn.meth c with Http.Other _ -> "other" | meth -> Http.string_of_meth meth in
        let counts = counts_of rows bounds { meth; route = Option.value (Conn.route c) ~default:""; status = r.Http.status } in
        let took = Conn.elapsed_us c in
        let rec fell i = if i < Array.length limits && took > limits.(i) then fell (i + 1) else i in
        Atomic.incr counts.fell.(fell 0);
        ignore (Atomic.fetch_and_add counts.total_us took);
        r)
  in
  { count; page = (fun c -> Conn.send c ~headers:[ ("Cache-Control", "no-store") ] ~content_type:"text/plain; version=0.0.4; charset=utf-8" (written rows bounds ~more)) }

let%test_unit "for Prometheus: a row for each route, however many paths are asked for" =
  let metrics = prometheus ~bounds:[ 0.5; 10. ] ~more:(fun () -> "carts 7\n") () in
  let endpoint =
    Endpoint.make ~name:"t" () |> Endpoint.use metrics.count
    |> Endpoint.get "/users/:id" (fun c -> Conn.text c "hi")
    |> Endpoint.get "/" (fun c -> Conn.text c "hi")
    |> Endpoint.get "/metrics" metrics.page
  in
  let ask ?(meth = Http.GET) path = finalize (Endpoint.handler endpoint (Conn.make (req ~meth path))) in
  List.iter (fun id -> ignore (ask (Printf.sprintf "/users/%d" id))) [ 1; 2; 3 ];
  ignore (ask "/");
  ignore (ask ~meth:(Http.Other "X\"Y") "/none");
  ignore (ask "/also\nnone");
  let page = ask "/metrics" in
  let has line = Hunt_unit.check (line ^ " in " ^ page.body) (Hunt_unit.contains page.body ("\n" ^ line ^ "\n")) in
  has {|http_request_duration_seconds_bucket{method="GET",route="/users/:id",status="200",le="0.5"} 3|};
  has {|http_request_duration_seconds_bucket{method="GET",route="/users/:id",status="200",le="+Inf"} 3|};
  has {|http_request_duration_seconds_count{method="GET",route="/users/:id",status="200"} 3|};
  has {|http_request_duration_seconds_count{method="GET",route="/",status="200"} 1|};
  has {|http_request_duration_seconds_count{method="other",route="",status="404"} 1|};
  has "# TYPE http_request_duration_seconds histogram";
  has "carts 7";
  Hunt_unit.check "what it is" (Headers.get page.headers "content-type" = Some "text/plain; version=0.0.4; charset=utf-8")
