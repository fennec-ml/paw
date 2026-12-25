(* A line for each request. It is written when the answer was sent, as its size and status are not known before: the paw only leaves word
   with the connection that somebody wants to hear of it. *)

type format = Pretty | Json | Logfmt | Apache | Own of (Access.t -> string)

let size n =
  let n' = float_of_int n in
  if n < 1024 then Printf.sprintf "%dB" n
  else if n < 1024 * 1024 then Printf.sprintf "%.1fKB" (n' /. 1024.)
  else if n < 1024 * 1024 * 1024 then Printf.sprintf "%.1fMB" (n' /. 1048576.)
  else Printf.sprintf "%.1fGB" (n' /. 1073741824.)

let time us =
  let us' = float_of_int us in
  if us < 1000 then Printf.sprintf "%dµs" us else if us < 1_000_000 then Printf.sprintf "%.1fms" (us' /. 1e3) else Printf.sprintf "%.1fs" (us' /. 1e6)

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

let preferred = Atomic.make None
let prefer format = Atomic.set preferred (Some format)
let usual () = match Atomic.get preferred with Some format -> format | None -> if Setting.is_dev () then Pretty else Json

(* With its end in one go: all domains write here, and another line could get in between. *)
let line_to channel line = output_string channel (line ^ "\n"); flush channel

let sink ?format ?sink () =
  let format = match format with Some format -> format | None -> usual () in
  let is_wanted () = Option.value (Sys.getenv_opt "NO_COLOR") ~default:"" = "" && Unix.isatty Unix.stderr in
  let color = sink = None && format = Pretty && is_wanted () in
  let write = match (sink, format) with Some write, _ -> write | None, Pretty -> line_to stderr | None, _ -> line_to stdout in
  (* a disk that is full is no reason to fail a request *)
  fun a -> try write (render ~color format a) with Sys_error _ -> ()

let make ?format ?sink:write () =
  let tell = sink ?format ?sink:write () in
  fun c -> Conn.request_access_log c tell
