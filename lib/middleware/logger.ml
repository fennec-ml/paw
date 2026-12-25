(* The HTTP access logger — one structured event ({!Access.t}), four ways to render it.

   This is a thin RENDERING + WIRING layer over {!Access}. The structured event (method, path, final
   status, microsecond duration, post-gzip byte count, ip, request id, error) is captured ONCE by the
   server at its per-request chokepoint; this module turns that one value into a line in the format
   the environment calls for:

     - Pretty  — aligned, colourised columns for a human at a dev terminal
     - Json    — NDJSON, one object per line, for a log shipper (the prod default)
     - Logfmt  — key=value pairs, the other machine-readable staple
     - Apache  — the classic combined access-log line, for existing log tooling
     - Own     — whatever the app makes of it

   WIRING (how it sees the post-gzip size). A paw runs in the pipeline, BEFORE {!Responder.finalize}
   sets the final Content-Length, so a logging paw cannot itself see the compressed size. So
   [Logger.make] does NOT log from a before_send hook; instead it INSTALLS a per-request sink on the
   conn ({!Conn.request_access_log}), and the server calls that sink with the FINAL {!Access.t} after
   finalize. The middleware stays the opt-in + config surface ([Paw.use (Logger.make ())]); the
   server does the size-accurate emit. (For a server you drive directly, {!sink} gives the same
   renderer as a plain [Access.t -> unit] to pass as [Server.run ~on_access].)

   Hand-rolled JSON (no yojson) keeps the shipped server prod-lean. *)

type format =
  | Pretty   (* aligned + colourised, for a human at a TTY *)
  | Json     (* NDJSON, one object per line, for a log shipper (the prod default) *)
  | Logfmt   (* key=value pairs, space-separated; values with spaces quoted *)
  | Apache   (* the combined access-log line *)
  | Own of (Access.t -> string)

(* ── human helpers (pretty) ──────────────────────────────────────────────────────────────────── *)

(* a human byte size: B under 1KB, then KB / MB / GB with one decimal. 0 → "0B". *)
let human_bytes (n : int) : string =
  let f = float_of_int n in
  if n < 1024 then Printf.sprintf "%dB" n
  else if f < 1024. *. 1024. then Printf.sprintf "%.1fKB" (f /. 1024.)
  else if f < 1024. *. 1024. *. 1024. then Printf.sprintf "%.1fMB" (f /. (1024. *. 1024.))
  else Printf.sprintf "%.1fGB" (f /. (1024. *. 1024. *. 1024.))

(* a human duration: microseconds under 1ms (e.g. "420µs"), else milliseconds with one decimal
   ("1.4ms") up to a second, else seconds ("2.3s"). Keeps a sub-millisecond request legible instead
   of collapsing it to "0.0ms". *)
let human_dur (dur_us : int) : string =
  if dur_us < 1000 then Printf.sprintf "%dµs" dur_us
  else if dur_us < 1_000_000 then Printf.sprintf "%.1fms" (float_of_int dur_us /. 1000.)
  else Printf.sprintf "%.1fs" (float_of_int dur_us /. 1_000_000.)

(* ── colour (pretty, on a TTY) ───────────────────────────────────────────────────────────────── *)

(* the SGR colour code for a status class — 2xx green, 3xx cyan, 4xx yellow, 5xx red, else default *)
let status_color (status : int) : string =
  if status >= 500 then "31" else if status >= 400 then "33" else if status >= 300 then "36" else if status >= 200 then "32" else "0"

let paint ~on code s = if on then Printf.sprintf "\027[%sm%s\027[0m" code s else s
let dim ~on s = if on then Printf.sprintf "\027[2m%s\027[0m" s else s

(* ── the four renderers ──────────────────────────────────────────────────────────────────────── *)

(* PRETTY: "<status>  <method>  <path>  <dur>  <size>" with the status colourised and a dimmed request
   id / red error appended. Columns are padded so a stream of lines aligns: status in 3, method in 4.
   [color] is threaded so a custom sink / a non-TTY gets the plain text (same layout, no SGR). *)
let render_pretty ~color (a : Access.t) : string =
  let status_s = Printf.sprintf "%3d" a.Access.status in
  let status_s = paint ~on:color (status_color a.Access.status) status_s in
  let meth = Printf.sprintf "%-4s" a.Access.meth in
  let line = Printf.sprintf "%s  %s  %s  %s  %s" status_s meth a.Access.path (human_dur a.Access.dur_us) (human_bytes a.Access.bytes) in
  let line = match a.Access.req_id with Some id -> line ^ "  " ^ dim ~on:color ("#" ^ id) | None -> line in
  match a.Access.error with Some e -> line ^ "  " ^ paint ~on:color "31" ("error: " ^ e) | None -> line

(* JSON: the shared compact object (see {!Access.to_compact_json}) — all fields, dur_us raw, error
   only when present. *)
let render_json (a : Access.t) : string = Access.to_compact_json a

(* LOGFMT: key=value pairs. A value with a space (or empty, or with a quote) is double-quoted with
   inner quotes/backslashes escaped, per the de-facto logfmt rule; bare tokens otherwise. *)
let logfmt_val (v : string) : string =
  let needs_quote = v = "" || String.exists (fun c -> c = ' ' || c = '"' || c = '\\' || c = '=') v in
  if not needs_quote then v
  else begin
    let b = Buffer.create (String.length v + 2) in
    Buffer.add_char b '"';
    String.iter (fun c -> match c with '"' -> Buffer.add_string b {|\"|} | '\\' -> Buffer.add_string b {|\\|} | '\n' -> Buffer.add_string b {|\n|} | c -> Buffer.add_char b c) v;
    Buffer.add_char b '"';
    Buffer.contents b
  end

let render_logfmt (a : Access.t) : string =
  let kv k v = k ^ "=" ^ logfmt_val v in
  let parts =
    [ kv "ts" (Printf.sprintf "%.3f" a.Access.ts);
      kv "method" a.Access.meth;
      kv "path" a.Access.path;
      kv "status" (string_of_int a.Access.status);
      kv "dur_us" (string_of_int a.Access.dur_us);
      kv "bytes" (string_of_int a.Access.bytes) ]
    @ (match a.Access.ip with Some ip -> [ kv "ip" ip ] | None -> [])
    @ (match a.Access.req_id with Some id -> [ kv "req_id" id ] | None -> [])
    @ (match a.Access.error with Some e -> [ kv "error" e ] | None -> [])
  in
  String.concat " " parts

(* The combined format of Apache: who, when, what, how it went, and the referer and program as the client says. Who asks for a name and
   a user is not known, so that is "-". The time is that of UTC. *)
let clf_month = [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]

let clf_time (ts : float) : string =
  let tm = Unix.gmtime ts in
  Printf.sprintf "%02d/%s/%04d:%02d:%02d:%02d +0000" tm.Unix.tm_mday clf_month.(tm.Unix.tm_mon) (tm.Unix.tm_year + 1900) tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec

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

let render_apache (a : Access.t) : string =
  let ip = Option.value a.Access.ip ~default:"-" in
  (* a 0-byte body is "-" per CLF convention (no body sent) *)
  let size = if a.Access.bytes = 0 then "-" else string_of_int a.Access.bytes in
  Printf.sprintf {|%s - - [%s] "%s %s %s" %d %s %s %s|} ip (clf_time a.Access.ts) a.Access.meth a.Access.path a.Access.version a.Access.status size
    (quoted (Option.value a.referer ~default:"-")) (quoted (Option.value a.user_agent ~default:"-"))

(* render an event to a single line (NO trailing newline) for the given format. [color] only affects
   Pretty. *)
let render ?(color = false) (fmt : format) (a : Access.t) : string =
  match fmt with
  | Pretty -> render_pretty ~color a
  | Json -> render_json a
  | Logfmt -> render_logfmt a
  | Apache -> render_apache a
  | Own render -> render a

(* ── environment-derived defaults ────────────────────────────────────────────────────────────── *)

(* what a server logs in unless it is told otherwise; a framework may have a way of its own *)
let preferred : format option Atomic.t = Atomic.make None
let prefer format = Atomic.set preferred (Some format)
let default_format () = match Atomic.get preferred with Some format -> format | None -> if Setting.is_dev () then Pretty else Json

(* colour only for Pretty, only when the default sink (stderr) is a real terminal and NO_COLOR is
   unset — the same restraint the old logger used, so piped/redirected logs stay clean. A custom
   sink never gets colour (it might be a file / JSON consumer). *)
let stderr_is_tty = lazy (try Unix.isatty Unix.stderr with _ -> false)
let no_color = lazy (match Sys.getenv_opt "NO_COLOR" with Some s when s <> "" -> true | _ -> false)

(* the default sink for a format: structured formats go to STDOUT (where a
   log collector reads them); Pretty goes to STDERR (the conventional
   place for human diagnostics, kept off stdout so it never pollutes piped data). Each writes the
   line + a newline. Documented so a caller knows where unconfigured output lands. *)
(* ONE write per line, the newline included: every domain of the server logs at once, and a line and
   its newline written as two operations let another domain's line in between ([a][b]\n\n — two
   objects on one line, which a log shipper drops). Flushed per line, so a tail sees it at once. *)
let line_to (oc : out_channel) : string -> unit = fun line -> output_string oc (line ^ "\n"); flush oc

let default_sink (fmt : format) : string -> unit =
  match fmt with
  | Pretty -> line_to stderr
  | Json | Logfmt | Apache | Own _ -> line_to stdout

(* ── the public surface ──────────────────────────────────────────────────────────────────────── *)

(* a renderer-sink: turn an [Access.t] into a line and write it. Use this directly as
   [Server.run ~on_access:(Logger.sink ())] for a server you drive yourself; [Logger.make] uses it
   under the hood. [?format] overrides the env default; [?sink] overrides the per-format default
   (and disables colour — a custom sink gets plain text). *)
let sink ?format ?sink () : Access.t -> unit =
  let fmt = match format with Some f -> f | None -> default_format () in
  let write = match sink with Some s -> s | None -> default_sink fmt in
  (* colour: only Pretty, only the default stderr TTY sink, only when NO_COLOR is unset *)
  let color = (match fmt with Pretty -> true | _ -> false) && sink = None && Lazy.force stderr_is_tty && not (Lazy.force no_color) in
  fun a -> ( try write (render ~color fmt a) with _ -> ())

(* the logger PAW: installs the per-request sink on the conn; the server invokes it after finalize
   with the final (post-gzip) {!Access.t}. Declines (passes through) — it only marks the conn.
   Back-compat: [Paw.use (Logger.make ())] keeps working and now logs the size + µs in the
   env-appropriate format. *)
let make ?format ?sink:s () : Pipeline.t =
  let emit = sink ?format ?sink:s () in
  fun c -> Conn.request_access_log c emit
