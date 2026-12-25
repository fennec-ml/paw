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

let make ?(ip = None) ?(req_id = None) ?(error = None) ?(version = "HTTP/1.1") ?(host = "") ?(referer = None) ?(user_agent = None) ~meth ~path ~status
    ~dur_us ~bytes () =
  { ts = now (); meth; path; status; dur_us; bytes; ip; req_id; error; version; host; referer; user_agent }

let dur_ms a = float_of_int a.dur_us /. 1000.
let status_class a = a.status / 100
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
