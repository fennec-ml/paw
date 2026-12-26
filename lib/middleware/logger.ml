(* A line for each request. It is written when the answer was sent, as its size and status are not known before: the paw only leaves word
   with the connection that somebody wants to hear of it. *)

type format = Pretty | Json | Logfmt | Apache | Own of (Access.t -> string)

let size n =
  let n' = float_of_int n in
  if n < 1024 then Printf.sprintf "%dB" n
  else if n < 1024 * 1024 then Printf.sprintf "%.1fKB" (n' /. 1024.)
  else if n < 1024 * 1024 * 1024 then Printf.sprintf "%.1fMB" (n' /. 1048576.)
  else Printf.sprintf "%.1fGB" (n' /. 1073741824.)

let%test "size: bytes"   = size 512 = "512B"
let%test "size: KB"      = size 2150 = "2.1KB"
let%test "size: MB"      = size (3 * 1024 * 1024) = "3.0MB"

let time us =
  let us' = float_of_int us in
  if us < 1000 then Printf.sprintf "%dµs" us else if us < 1_000_000 then Printf.sprintf "%.1fms" (us' /. 1e3) else Printf.sprintf "%.1fs" (us' /. 1e6)

let%test "time: µs under 1ms" = time 420 = "420µs"
let%test "time: ms"           = time 1402 = "1.4ms"
let%test "time: s"            = time 2_300_000 = "2.3s"

let red = "31" and yellow = "33" and cyan = "36" and green = "32" and faint = "2"

let pretty ~color (a : Access.t) =
  let paint code text = if color then Printf.sprintf "\027[%sm%s\027[0m" code text else text in
  let of_status = if a.status >= 500 then red else if a.status >= 400 then yellow else if a.status >= 300 then cyan else if a.status >= 200 then green else "0" in
  let id = match a.req_id with Some id -> "  " ^ paint faint ("#" ^ id) | None -> "" in
  let error = match a.error with Some error -> "  " ^ paint red ("error: " ^ error) | None -> "" in
  Printf.sprintf "%s  %-4s  %s  %s  %s%s%s" (paint of_status (Printf.sprintf "%3d" a.status)) a.meth a.path (time a.dur_us) (size a.bytes) id error

(* what somebody else has written stays between its quotes, as Apache does it *)
let quoted text =
  let b = Buffer.create (String.length text + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | ('"' | '\\') as c -> Buffer.add_char b '\\'; Buffer.add_char b c
      | c when c < ' ' || c = '\127' -> Printf.bprintf b "\\x%02x" (Char.code c)
      | c -> Buffer.add_char b c)
    text;
  Buffer.add_char b '"';
  Buffer.contents b

let logfmt (a : Access.t) =
  let pair name value =
    let is_plain = value <> "" && String.for_all (fun c -> c > ' ' && c <> '"' && c <> '\\' && c <> '=' && c <> '\127') value in
    name ^ "=" ^ if is_plain then value else quoted value
  in
  let known name = function Some value -> [ pair name value ] | None -> [] in
  String.concat " "
    ([ Printf.sprintf "ts=%.3f" a.ts; pair "method" a.meth; pair "path" a.path; Printf.sprintf "status=%d dur_us=%d bytes=%d" a.status a.dur_us a.bytes ]
    @ known "ip" a.ip @ known "req_id" a.req_id @ known "error" a.error)

(* Who, when, what, how it went, and what the client says of itself. A name and a user there are not, so that is "-", and so is the size of
   an answer without a body. *)
let apache (a : Access.t) =
  let months = [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |] in
  let t = Unix.gmtime a.ts in
  let when_ = Printf.sprintf "%02d/%s/%04d:%02d:%02d:%02d +0000" t.tm_mday months.(t.tm_mon) (t.tm_year + 1900) t.tm_hour t.tm_min t.tm_sec in
  let or_none = Option.value ~default:"-" in
  Printf.sprintf {|%s - - [%s] "%s %s %s" %d %s %s %s|} (or_none a.ip) when_ a.meth a.path a.version a.status
    (if a.bytes = 0 then "-" else string_of_int a.bytes)
    (quoted (or_none a.referer)) (quoted (or_none a.user_agent))

let render ?(color = false) format a =
  match format with Pretty -> pretty ~color a | Json -> Access.to_compact_json a | Logfmt -> logfmt a | Apache -> apache a | Own render -> render a

let%fixture sample : Access.t =
  { Access.ts = 1_700_000_000.0; meth = "GET"; path = "/users/42"; status = 200; dur_us = 1402;
    bytes = 2150; ip = Some "203.0.113.7"; req_id = Some "ab12-7"; error = None; version = "HTTP/1.1"; host = "example.com"; referer = Some "https://example.org/a"; user_agent = Some "Rabbit/1.0 \"x\"" }

let%fixture err_sample : Access.t =
  { sample with Access.status = 500; dur_us = 980; bytes = 21; error = Some "Failure(\"boom\")"; req_id = None }

let%test "pretty: exact line (success, no colour)" =
  render ~color:false Pretty sample = "200  GET   /users/42  1.4ms  2.1KB  #ab12-7"

let%test "pretty: an error renders the message (plain)" =
  render ~color:false Pretty err_sample = "500  GET   /users/42  980µs  21B  error: Failure(\"boom\")"

let%test "pretty: colour wraps the status in SGR on a 200" =
  let out = render ~color:true Pretty sample in
  Hunt_unit.contains out "\027[32m200\027[0m"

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

let preferred = Atomic.make None
let prefer format = Atomic.set preferred (Some format)
let usual () = match Atomic.get preferred with Some format -> format | None -> if Setting.is_dev () then Pretty else Json
let%test "without a format it is one for people in development and one for machines in production" =
  let in_ mode = Hunt_unit.with_env [ (Setting.name "ENV", mode) ] usual in
  in_ "development" = Pretty && in_ "production" = Json

let%test "a framework can prefer another one" =
  Fun.protect ~finally:(fun () -> Atomic.set preferred None) (fun () -> prefer Logfmt; usual () = Logfmt)

(* With its end in one go: all domains write here, and another line could get in between. *)
let line_to channel line = output_string channel (line ^ "\n"); flush channel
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

let sink ?format ?sink () =
  let format = match format with Some format -> format | None -> usual () in
  let is_wanted () = Option.value (Sys.getenv_opt "NO_COLOR") ~default:"" = "" && Unix.isatty Unix.stderr in
  let color = sink = None && format = Pretty && is_wanted () in
  let write = match (sink, format) with Some write, _ -> write | None, Pretty -> line_to stderr | None, _ -> line_to stdout in
  (* a disk that is full is no reason to fail a request *)
  fun a -> try write (render ~color format a) with Sys_error _ -> ()

let%test "pretty: a custom sink is never colourised" =
  let buf = Buffer.create 64 in
  let emit = sink ~format:Pretty ~sink:(Buffer.add_string buf) () in
  emit sample;
  not (Hunt_unit.contains (Buffer.contents buf) "\027[")

let make ?format ?sink:write () =
  let tell = sink ?format ?sink:write () in
  fun c -> Conn.request_access_log c tell

let%fixture req ?(meth = Http.GET) path = Http.make_request ~meth ~path ()

let%test "make installs a per-request access sink (the paw declines / passes through)" =
  let c = Conn.make (req "/x") in
  let c = make ~format:Json ~sink:ignore () c in
  (* the paw must NOT answer — it only marks the conn *)
  (not (Conn.answered c)) && Conn.access_sink c <> None

let%test "the installed sink renders via the chosen format when the server calls it" =
  let buf = Buffer.create 64 in
  let c = make ~format:Logfmt ~sink:(Buffer.add_string buf) () (Conn.make (req ~meth:Http.POST "/p")) in
  (match Conn.access_sink c with Some f -> f { sample with Access.meth = "POST"; path = "/p" } | None -> ());
  let out = Buffer.contents buf in
  Hunt_unit.contains out "method=POST" && Hunt_unit.contains out "path=/p"
