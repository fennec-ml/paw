(* Access. *)
open Access

let sample =
  { ts = 1_700_000_000.0; meth = "GET"; path = "/users/42"; status = 200; dur_us = 1402; bytes = 2150;
    ip = Some "203.0.113.7"; req_id = Some "ab12-7"; error = None; version = "HTTP/1.1"; host = "example.com"; referer = Some "https://example.org/a"; user_agent = Some "Rabbit/1.0 \"x\"" }

let%test "the disk is asked about a source file once" =
  let asked = ref [] in
  let there = once (fun name -> asked := name :: !asked; name = "a.ml") in
  let answers = List.map there [ "a.ml"; "list.ml"; "a.ml"; "list.ml" ] in
  answers = [ true; false; true; false ] && !asked = [ "list.ml"; "a.ml" ]

let%test "a failure names the place in the project's own sources, not in the library function that raised" =
  let recorded = Printexc.backtrace_status () in
  Printexc.record_backtrace true;
  Fun.protect ~finally:(fun () -> Printexc.record_backtrace recorded) @@ fun () ->
  match List.assoc 2 (Sys.opaque_identity [ (1, 1) ]) with
  | _ -> false
  | exception e ->
    let backtrace = Printexc.get_raw_backtrace () in
    let told = failure ~exists:(String.ends_with ~suffix:"access.ml") e backtrace in
    String.starts_with ~prefix:"Not_found (" told && Hunt_unit.contains told "access.ml:" && failure ~exists:(fun _ -> false) e backtrace = "Not_found"

let%test "elapsed_us never negative on a backward clock" =
  (* start in the FUTURE → elapsed clamps to 0, never a negative duration *)
  elapsed_us ~start:(now () +. 100.0) = 0

let%test "elapsed_us measures forward time" =
  let start = now () -. 0.002 (* ~2ms ago *) in
  let us = elapsed_us ~start in
  us >= 1000 (* at least ~1ms; loose bound so it's not flaky *)

let%test "dur_ms converts µs to ms" = dur_ms sample = 1.402
let%test "status_class of a 200" = status_class sample = 2
let%test "status_class of a 503" = status_class { sample with status = 503 } = 5

let%test "make fills ts and carries the fields" =
  let a = make ~meth:"POST" ~path:"/x" ~status:201 ~dur_us:500 ~bytes:3 ~ip:(Some "1.2.3.4") () in
  a.ts > 0.0 && a.meth = "POST" && a.status = 201 && a.dur_us = 500 && a.bytes = 3 && a.ip = Some "1.2.3.4"

let%test "make defaults the optionals to absent" =
  let a = make ~meth:"GET" ~path:"/" ~status:200 ~dur_us:1 ~bytes:0 () in
  a.req_id = None && a.error = None && a.host = "" && a.version = "HTTP/1.1"

let%test "to_compact_json: shape + the fields" =
  let j = to_compact_json sample in
  j.[0] = '{'
  && j.[String.length j - 1] = '}'
  && (let has sub = let n = String.length j and m = String.length sub in let rec go i = i + m <= n && (String.sub j i m = sub || go (i+1)) in go 0 in
      has {|"method":"GET"|} && has {|"path":"/users/42"|} && has {|"status":200|}
      && has {|"dur_us":1402|} && has {|"bytes":2150|} && has {|"ip":"203.0.113.7"|}
      && has {|"req_id":"ab12-7"|} && has {|"host":"example.com"|})

let%test "compact JSON round-trips the sample" = of_compact_json (to_compact_json sample) = Some sample

let%test "compact JSON round-trips an error event with absent ip/req_id" =
  let a = { sample with ip = None; req_id = None; error = Some "Failure(\"boom\")"; status = 500 } in
  of_compact_json (to_compact_json a) = Some a

let%test "compact JSON: error omitted when absent" =
  let has sub hay = let n = String.length hay and m = String.length sub in let rec go i = i + m <= n && (String.sub hay i m = sub || go (i+1)) in go 0 in
  not (has "error" (to_compact_json sample))

let%test "json_escape / unescape round-trip a quote + newline + control" =
  let s = "a\"b\\c\nd\te\001f" in
  json_unescape (json_escape s) = s

let%test "find_str stops at the unescaped closing quote (an embedded quote survives)" =
  let a = { sample with path = {|/q?x="y"|} } in
  (of_compact_json (to_compact_json a)) = Some a

let%test "of_compact_json: garbage → None" = of_compact_json "not json at all" = None
let%test "of_compact_json: missing mandatory key → None" = of_compact_json {|{"method":"GET","path":"/"}|} = None
