(* Dispatch. *)
open Dispatch
module CH = Http

let status_of_ c = match Conn.resp c with Some r -> r.CH.status | None -> 0
let req_ = CH.make_request ~meth:CH.GET ~path:"/" ()
let run_ ?(timeout = 1.0) ?on_error env handler = run (Support.dispatch ~request_timeout:timeout ?on_error env (Endpoint.make ~name:"t" ())) handler (Conn.make req_)

let%test "normal handler → 200" =
  Eio_main.run @@ fun env ->
  status_of_ (run_ ~timeout:1.0 env (fun c -> Conn.text c "ok")) = 200

let%test "hung handler → 503 [budget 250ms: waits out its 50 ms deadline]" =
  Eio_main.run @@ fun env ->
  status_of_ (run_ ~timeout:0.05 env (fun _ -> Eio.Fiber.await_cancel ())) = 503

let%test "throwing handler → 500" =
  Eio_main.run @@ fun env ->
  status_of_ (run_ ~timeout:1.0 env (fun _ -> failwith "boom")) = 500

let%test_unit "a failed request keeps what the paws around its handler set up, and nothing that it had prepared itself" =
  Eio_main.run @@ fun env ->
  let logger c = Conn.before_send (Conn.request_access_log c ignore) (fun r -> { r with CH.headers = ("x-paw", "1") :: r.CH.headers }) in
  let handler c = ignore (Conn.set_header (logger c) "x-own" "1"); failwith "boom" in
  let c = run_ env handler in
  let sent = Headers.get (Conn.apply_before_send c (Option.get (Conn.resp c))).CH.headers in
  Hunt_unit.check "it is logged, with its reason" (Conn.access_sink c <> None && Conn.error c = Some {|Failure("boom")|});
  Hunt_unit.check "a paw's header is there, the handler's is not" (sent "x-paw" = Some "1" && sent "x-own" = None);
  Hunt_unit.check "nobody caches it" (sent "cache-control" = Some "no-store");
  let refuse = function Request_error.Handler_exception _ -> CH.text ~status:404 "Not here" | e -> Request_error.as_text e in
  let c = run_ ~on_error:refuse env handler in
  Hunt_unit.check "a refusal is an answer, not a failure" (status_of_ c = 404 && Conn.error c = None)

let%test_unit "sub-fibers cancelled at deadline [budget 250ms: waits out its deadline]" =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let t0 = Eio.Time.now clock in
  let c = run_ ~timeout:0.05 env
    (fun c -> Eio.Fiber.both (fun () -> Eio.Time.sleep clock 10.0) (fun () -> Eio.Time.sleep clock 10.0); c) in
  Hunt_unit.check "returns at deadline, not after 10s" (Eio.Time.now clock -. t0 < 1.0);
  Hunt_unit.check "503" (status_of_ c = 503)
