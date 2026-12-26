(* What there is to say of a request that was answered. *)

type t = {
  ts : float;
  meth : string;
  path : string;
  status : int;
  dur_us : int;
  bytes : int;
  ip : string option;
  req_id : string option;
  error : string option;
  version : string;
  host : string;
  referer : string option;
  user_agent : string option;
}

let now = Unix.gettimeofday

(* the clock of the wall may be set back *)
let elapsed_us ~start = max 0 (int_of_float (((now () -. start) *. 1e6) +. 0.5))
let%test "elapsed_us never negative on a backward clock" =
  (* start in the FUTURE → elapsed clamps to 0, never a negative duration *)
  elapsed_us ~start:(now () +. 100.0) = 0

let%test "elapsed_us measures forward time" =
  let start = now () -. 0.002 (* ~2ms ago *) in
  let us = elapsed_us ~start in
  us >= 1000 (* at least ~1ms; loose bound so it's not flaky *)

let make ?(ip = None) ?(req_id = None) ?(error = None) ?(version = "HTTP/1.1") ?(host = "") ?(referer = None) ?(user_agent = None) ~meth ~path ~status
    ~dur_us ~bytes () =
  { ts = now (); meth; path; status; dur_us; bytes; ip; req_id; error; version; host; referer; user_agent }

let%test "make fills ts and carries the fields" =
  let a = make ~meth:"POST" ~path:"/x" ~status:201 ~dur_us:500 ~bytes:3 ~ip:(Some "1.2.3.4") () in
  a.ts > 0.0 && a.meth = "POST" && a.status = 201 && a.dur_us = 500 && a.bytes = 3 && a.ip = Some "1.2.3.4"

let%test "make defaults the optionals to absent" =
  let a = make ~meth:"GET" ~path:"/" ~status:200 ~dur_us:1 ~bytes:0 () in
  a.req_id = None && a.error = None && a.host = "" && a.version = "HTTP/1.1"

let dur_ms a = float_of_int a.dur_us /. 1000.
let%fixture sample =
  { ts = 1_700_000_000.0; meth = "GET"; path = "/users/42"; status = 200; dur_us = 1402; bytes = 2150;
    ip = Some "203.0.113.7"; req_id = Some "ab12-7"; error = None; version = "HTTP/1.1"; host = "example.com"; referer = Some "https://example.org/a"; user_agent = Some "Rabbit/1.0 \"x\"" }

let%test "dur_ms converts µs to ms" = dur_ms sample = 1.402

let status_class a = a.status / 100
let%test "status_class of a 200" = status_class sample = 2
let%test "status_class of a 503" = status_class { sample with status = 503 } = 5

let is_error a = a.error <> None || a.status >= 500

module Names = Map.Make (String)

(* [ask], once for each name. Two domains that ask at the same time may both do it. *)
let once ask =
  let known = Atomic.make Names.empty in
  fun name ->
    match Names.find_opt name (Atomic.get known) with
    | Some answer -> answer
    | None ->
      let answer = ask name in
      Atomic.set known (Names.add name answer (Atomic.get known));
      answer

let%test "the disk is asked about a source file once" =
  let asked = ref [] in
  let there = once (fun name -> asked := name :: !asked; name = "a.ml") in
  let answers = List.map there [ "a.ml"; "list.ml"; "a.ml"; "list.ml" ] in
  answers = [ true; false; true; false ] && !asked = [ "list.ml"; "a.ml" ]

(* requests can fail by the thousand, in the same few places: the disk is asked about each source file once *)
let is_there = once Sys.file_exists

(* a place of the project's own is a relative path that is there; one in a library is not *)
let failure ?(exists = is_there) exn backtrace =
  let own (slot : Printexc.backtrace_slot) =
    match Printexc.Slot.location slot with
    | Some { filename; line_number; _ } when Filename.is_relative filename && exists filename -> Some (Printf.sprintf " (%s:%d)" filename line_number)
    | _ -> None
  in
  let place = Option.bind (Printexc.backtrace_slots backtrace) (fun slots -> List.find_map own (Array.to_list slots)) in
  Printexc.to_string exn ^ Option.value place ~default:""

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

let to_compact_json a =
  let b = Buffer.create 256 in
  let text name value = Printf.bprintf b {|,"%s":"%s"|} name (Http.escape_json value) in
  let known name = Option.iter (text name) in
  Printf.bprintf b {|{"ts":%.6f|} a.ts;
  text "method" a.meth;
  text "path" a.path;
  Printf.bprintf b {|,"status":%d,"dur_us":%d,"bytes":%d|} a.status a.dur_us a.bytes;
  known "ip" a.ip;
  known "req_id" a.req_id;
  text "version" a.version;
  text "host" a.host;
  known "referer" a.referer;
  known "user_agent" a.user_agent;
  known "error" a.error;
  Buffer.add_char b '}';
  Buffer.contents b

let%test "to_compact_json: shape + the fields" =
  let j = to_compact_json sample in
  j.[0] = '{'
  && j.[String.length j - 1] = '}'
  && (let has sub = let n = String.length j and m = String.length sub in let rec go i = i + m <= n && (String.sub j i m = sub || go (i+1)) in go 0 in
      has {|"method":"GET"|} && has {|"path":"/users/42"|} && has {|"status":200|}
      && has {|"dur_us":1402|} && has {|"bytes":2150|} && has {|"ip":"203.0.113.7"|}
      && has {|"req_id":"ab12-7"|} && has {|"host":"example.com"|})

let%test "what is not known is not in it" =
  let json = to_compact_json { sample with ip = None; req_id = None; referer = None; user_agent = None } in
  not (List.exists (Hunt_unit.contains json) [ "error"; "ip"; "req_id"; "referer"; "user_agent" ])
