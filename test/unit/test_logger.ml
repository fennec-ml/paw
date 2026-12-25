(* Logger. *)
open Logger

let sample : Access.t =
  { Access.ts = 1_700_000_000.0; meth = "GET"; path = "/users/42"; status = 200; dur_us = 1402;
    bytes = 2150; ip = Some "203.0.113.7"; req_id = Some "ab12-7"; error = None; version = "HTTP/1.1"; host = "example.com"; referer = Some "https://example.org/a"; user_agent = Some "Rabbit/1.0 \"x\"" }

let err_sample : Access.t =
  { sample with Access.status = 500; dur_us = 980; bytes = 21; error = Some "Failure(\"boom\")"; req_id = None }

let%test "lines written from four domains at once each arrive whole, on their own line [budget 300ms: 8 000 locked writes, four domains contending]" =
  let path = Filename.temp_file "paw-log" ".txt" in
  let oc = open_out path in
  let write = line_to oc in
  let line d i = Printf.sprintf {|{"domain":%d,"i":%d,"pad":"%s"}|} d i (String.make 40 'x') in
  List.init 4 (fun d -> Domain.spawn (fun () -> for i = 1 to 2_000 do write (line d i) done)) |> List.iter Domain.join;
  close_out oc;
  let ic = open_in path in
  let rec lines acc = match input_line ic with l -> lines (l :: acc) | exception End_of_file -> acc in
  let got = lines [] in
  close_in ic; Sys.remove path;
  let expected = List.concat (List.init 4 (fun d -> List.init 2_000 (fun i -> line d (i + 1)))) in
  List.sort compare got = List.sort compare expected

let%test "human_bytes: bytes"   = human_bytes 512 = "512B"
let%test "human_bytes: KB"      = human_bytes 2150 = "2.1KB"
let%test "human_bytes: MB"      = human_bytes (3 * 1024 * 1024) = "3.0MB"
let%test "human_dur: µs under 1ms" = human_dur 420 = "420µs"
let%test "human_dur: ms"           = human_dur 1402 = "1.4ms"
let%test "human_dur: s"            = human_dur 2_300_000 = "2.3s"

let%test "pretty: exact line (success, no colour)" =
  render ~color:false Pretty sample = "200  GET   /users/42  1.4ms  2.1KB  #ab12-7"

let%test "pretty: an error renders the message (plain)" =
  render ~color:false Pretty err_sample = "500  GET   /users/42  980µs  21B  error: Failure(\"boom\")"

let%test "pretty: colour wraps the status in SGR on a 200" =
  let out = render ~color:true Pretty sample in
  Hunt_unit.contains out "\027[32m200\027[0m"

let%test "pretty: a custom sink is never colourised" =
  let buf = Buffer.create 64 in
  let emit = sink ~format:Pretty ~sink:(Buffer.add_string buf) () in
  emit sample;
  not (Hunt_unit.contains (Buffer.contents buf) "\027[")

let%test "json: exact line (success)" =
  render Json sample = {|{"ts":1700000000.000000,"method":"GET","path":"/users/42","status":200,"dur_us":1402,"bytes":2150,"ip":"203.0.113.7","req_id":"ab12-7","version":"HTTP/1.1","host":"example.com","referer":"https://example.org/a","user_agent":"Rabbit/1.0 \"x\""}|}

let%test "json: an error event carries the error, omits absent req_id" =
  let j = render Json err_sample in
  Hunt_unit.contains j {|"status":500|}
  && Hunt_unit.contains j {|"error":"Failure(\"boom\")"|}
  && not (Hunt_unit.contains j "req_id")

let%test "logfmt: exact line (success)" =
  render Logfmt sample = {|ts=1700000000.000 method=GET path=/users/42 status=200 dur_us=1402 bytes=2150 ip=203.0.113.7 req_id=ab12-7|}

let%test "logfmt: a value with a space is quoted" =
  let a = { sample with Access.error = Some "kaboom now"; status = 500 } in
  Hunt_unit.contains (render Logfmt a) {|error="kaboom now"|}

let%test "apache: exact combined line (success)" =
  render Apache sample = {|203.0.113.7 - - [14/Nov/2023:22:13:20 +0000] "GET /users/42 HTTP/1.1" 200 2150 "https://example.org/a" "Rabbit/1.0 \"x\""|}

let%test "apache: absent ip and zero body render as dashes" =
  let a = { sample with Access.ip = None; referer = None; user_agent = None; bytes = 0 } in
  render Apache a = {|- - - [14/Nov/2023:22:13:20 +0000] "GET /users/42 HTTP/1.1" 200 - "-" "-"|}

let%test "a line of the app's own" = render (Own (fun a -> a.path ^ "!")) sample = "/users/42!"

let%test "without a format it is one for people in development and one for machines in production" =
  let in_ mode = Support.with_env [ (Setting.name "ENV", mode) ] default_format in
  in_ "development" = Pretty && in_ "production" = Json

let%test "a framework can prefer another one" =
  Fun.protect ~finally:(fun () -> Atomic.set preferred None) (fun () -> prefer Logfmt; default_format () = Logfmt)

let req_ ?(meth = Http.GET) path = Http.make_request ~meth ~path ()

let%test "make installs a per-request access sink (the paw declines / passes through)" =
  let c = Conn.make (req_ "/x") in
  let c = make ~format:Json ~sink:ignore () c in
  (* the paw must NOT answer — it only marks the conn *)
  (not (Conn.answered c)) && Conn.access_sink c <> None

let%test "the installed sink renders via the chosen format when the server calls it" =
  let buf = Buffer.create 64 in
  let c = make ~format:Logfmt ~sink:(Buffer.add_string buf) () (Conn.make (req_ ~meth:Http.POST "/p")) in
  (match Conn.access_sink c with Some f -> f { sample with Access.meth = "POST"; path = "/p" } | None -> ());
  let out = Buffer.contents buf in
  Hunt_unit.contains out "method=POST" && Hunt_unit.contains out "path=/p"
