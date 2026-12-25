(* Metrics. *)
open Metrics
module H = Http

let req_ ?(meth = H.GET) path = H.make_request ~meth ~path ()
let finalize_ c = Conn.apply_before_send c (Option.value (Conn.resp c) ~default:(H.text ~status:404 ""))

let%test "reports method/path/status at send" =
  let seen = ref None in
  let mp = make (fun ~meth ~path ~status ~duration_ms:_ -> seen := Some (meth, path, status)) in
  let c = mp (Conn.make (req_ ~meth:H.POST "/m")) in
  let c = Conn.text ~status:201 c "ok" in
  let _ = finalize_ c in
  !seen = Some ("POST", "/m", 201)

let%test_unit "for Prometheus: a row for each route, however many paths are asked for" =
  let metrics = prometheus ~bounds:[ 0.5; 10. ] ~more:(fun () -> "carts 7\n") () in
  let endpoint =
    Endpoint.make ~name:"t" () |> Endpoint.use metrics.count
    |> Endpoint.get "/users/:id" (fun c -> Conn.text c "hi")
    |> Endpoint.get "/" (fun c -> Conn.text c "hi")
    |> Endpoint.get "/metrics" metrics.page
  in
  let ask ?(meth = H.GET) path = finalize_ (Endpoint.handler endpoint (Conn.make (req_ ~meth path))) in
  List.iter (fun id -> ignore (ask (Printf.sprintf "/users/%d" id))) [ 1; 2; 3 ];
  ignore (ask "/");
  ignore (ask ~meth:(H.Other "X\"Y") "/none");
  ignore (ask "/also\nnone");
  let page = ask "/metrics" in
  let has line = Hunt_unit.check (line ^ " in " ^ page.body) (Support.contains page.body ("\n" ^ line ^ "\n")) in
  has {|http_request_duration_seconds_bucket{method="GET",route="/users/:id",status="200",le="0.5"} 3|};
  has {|http_request_duration_seconds_bucket{method="GET",route="/users/:id",status="200",le="+Inf"} 3|};
  has {|http_request_duration_seconds_count{method="GET",route="/users/:id",status="200"} 3|};
  has {|http_request_duration_seconds_count{method="GET",route="/",status="200"} 1|};
  has {|http_request_duration_seconds_count{method="other",route="",status="404"} 1|};
  has "# TYPE http_request_duration_seconds histogram";
  has "carts 7";
  Hunt_unit.check "what it is" (Headers.get page.headers "content-type" = Some "text/plain; version=0.0.4; charset=utf-8")

let%test "each time falls below its bound, and none is lost" =
  let bounds = [| 0.001; 1. |] and rows = Atomic.make Rows.empty and row = { meth = "GET"; route = {|a"b\c|}; status = 200 } in
  let counts = counts_of rows bounds row in
  Atomic.set counts.fell.(0) 2; Atomic.set counts.fell.(1) 3; Atomic.set counts.fell.(2) 4; Atomic.set counts.total_us 1_500_000;
  let page = written rows bounds ~more:(fun () -> "") in
  List.for_all (Support.contains page)
    [ {|route="a\"b\\c",status="200",le="0.001"} 2|}; {|le="1"} 5|}; {|le="+Inf"} 9|}; {|_sum{method="GET",route="a\"b\\c",status="200"} 1.500000|} ]
