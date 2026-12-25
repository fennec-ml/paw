(* The native I/O shell — a compact HTTP/1.1 + WebSocket server over Eio (no
   cohttp, no Lwt). It parses requests, runs each Endpoint's paw pipeline
   ([Pipeline.run_conn]), writes the HTTP response (or performs the RFC 6455 upgrade
   when a paw requested one), and dispatches across endpoints by Host + port. The
   only non-portable part of the framework. Framing lives in [Ws]. *)

module CH = Http

type parsed = {
  meth : string;
  target : string;
  version : string; (* "HTTP/1.0" | "HTTP/1.1" | … *)
  headers : (string * string) list;
  body : string;
}

(* Request limits. The Buf_read max_size bounds total buffered bytes; these add
   semantic caps so a hostile request gets a clean 4xx, not a silent desync. *)
let max_body_size = 8 * 1024 * 1024 (* 8 MiB request body *)

(* outcome of parsing one request off the connection *)
type request_result =
  | Req of parsed
  | Conn_eof (* clean end of stream — no (more) requests *)
  | Bad_request of string (* malformed — answer 400 and close *)
  | Too_large of string (* body/headers over a limit — answer 413 and close *)
  | Too_slow of string (* the rest of it does not come — answer 408 and close *)

(* case-insensitive lookup via {!Headers} — allocation-free compare (no lowercased copy of the key
   per call), and independent of how the parsed keys are cased *)
let header h k = Headers.get h k

(* does [hay] contain [needle]? (small, no regex) *)
let contains hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= nh && (String.sub hay i nn = needle || go (i + 1)) in
  nn = 0 || go 0

(* So much of a body has to come within the timeout, whatever its size: half a kilobyte in a second, which the worst of connections
   does. Who sends a byte now and then holds nobody's place for long. *)
let pace = 16 * 1024

exception Refused of request_result

(* [n] bytes are there. What is there already arms no timer. *)
let rec wait_for ~timeout r n =
  let there = Eio.Buf_read.buffered_bytes r in
  if there < n then begin
    Eio.Time.Timeout.run_exn timeout (fun () -> Eio.Buf_read.ensure r (min n (there + pace)));
    wait_for ~timeout r n
  end

(* A Transfer-Encoding: chunked body: each chunk is "<hex-size>[;ext]\r\n<bytes>\r\n", and one of size 0 ends it, then optional
   trailers up to a blank line. What stands behind a size is passed over, but a line ends with CR LF and has no control characters:
   whoever sees its end elsewhere takes other bytes for the next request. *)
let read_chunked ~timeout r =
  let body = Buffer.create 4096 in
  let bad what = raise (Refused (Bad_request what)) in
  let is_hex = function '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false in
  let line () =
    let text = Eio.Buf_read.take_while (fun c -> c = '\t' || (c >= ' ' && c <> '\127')) r in
    match Eio.Buf_read.string "\r\n" r with () -> text | exception Failure _ -> bad "a chunk that does not end where it should"
  in
  let size line =
    let rec digits i = if i < String.length line && is_hex line.[i] then digits (i + 1) else i in
    let hex = String.sub line 0 (digits 0) in
    let more = String.sub line (String.length hex) (String.length line - String.length hex) in
    match if more = "" || String.starts_with ~prefix:";" (String.trim more) then int_of_string_opt ("0x" ^ hex) else None with
    | Some n when n < 0 || n > max_body_size - Buffer.length body -> raise (Refused (Too_large "chunked body too large"))
    | Some n -> n
    | None -> bad "bad chunk size"
  in
  let rec trailers () = if line () <> "" then trailers () in
  (* until [goal] bytes are there, or all; [left] of a chunk are still to come *)
  let rec read ~goal left =
    if Buffer.length body >= goal then Some left
    else if left = 0 then match size (line ()) with 0 -> trailers (); None | n -> read ~goal n
    else begin
      let n = min left (goal - Buffer.length body) in
      Buffer.add_string body (Eio.Buf_read.take n r);
      if n = left && line () <> "" then bad "chunk longer than its size";
      read ~goal (left - n)
    end
  in
  let rec go left =
    match Eio.Time.Timeout.run_exn timeout (fun () -> read ~goal:(Buffer.length body + pace) left) with
    | Some left -> go left
    | None -> Buffer.contents body
  in
  go 0

(* How the end of the body is told. A proxy before this server that sees it at another place takes the rest of the body for the next
   request, or the other way round (request smuggling). So what could be read in two ways is refused. *)
let framing ~version headers =
  let bad what = raise (Refused (Bad_request what)) in
  match (Headers.get_all headers "transfer-encoding", Headers.get_all headers "content-length") with
  | [], [] -> `Length 0
  | [], [ v ] when v <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) v -> (
    match int_of_string_opt v with Some n when n <= max_body_size -> `Length n | _ -> raise (Refused (Too_large "request body too large")))
  | [], [ _ ] -> bad "invalid content-length"
  | [], _ -> bad "more than one content-length"
  | [ v ], [] when Headers.ci_equal v "chunked" && version <> "HTTP/1.0" -> `Chunks
  | _, [] -> bad "unknown transfer-encoding"
  | _, _ -> bad "content-length with transfer-encoding"

(* It says which app a request is for, so there is one (RFC 9112 §3.2). Before HTTP/1.1 nobody had to say it. *)
let check_host ~version headers =
  match Headers.get_all headers "host" with
  | [ _ ] -> ()
  | [] when version = "HTTP/1.0" -> ()
  | [] -> raise (Refused (Bad_request "no host"))
  | _ -> raise (Refused (Bad_request "more than one host"))

(* The app would see an empty form, and whoever has sent it would look for the mistake there. *)
let check_form headers =
  match header headers "content-type" with
  | Some v when Multipart.is_form v && Multipart.boundary_of_content_type v = None ->
    raise (Refused (Bad_request "multipart/form-data without a boundary of 1 to 70 characters"))
  | _ -> ()

(* a request line + headers larger than this is rejected *)
let max_head_size = 64 * 1024

(* [continue] is invoked just before the body is read, to honour Expect: 100-continue. [out] is a
   per-connection scratch int array (reused across requests, so parsing the head allocates nothing
   beyond the materialized strings). The head is scanned by the hand-crafted C parser ({!Http_parse});
   the body is read here. The next request may take [timeout] to begin, its whole head as long once
   more, and its body as long for each [pace] of it. What is there already arms no timer, so a
   fully-buffered / pipelined request never does. *)
let read_request ~(continue : unit -> unit) ~(timeout : Eio.Time.Timeout.t) (r : Eio.Buf_read.t) (out : int array) : request_result =
  let parse () =
    let cs = Eio.Buf_read.peek r in
    let n = Http_parse.parse cs.Cstruct.buffer cs.Cstruct.off cs.Cstruct.len out Http_parse.max_headers in
    if n >= 0 then `Head (cs, n)
    else if n = Http_parse.malformed then `Bad
    else if n = Http_parse.too_many || cs.Cstruct.len >= max_head_size (* incomplete but already oversized *) then `Too_large
    else `More cs.Cstruct.len
  in
  let rec rest () = match parse () with `More n -> Eio.Buf_read.ensure r (n + 1); rest () | (`Head _ | `Bad | `Too_large) as head -> head in
  let rec head () =
    match parse () with
    | `More 0 -> (
      (* idle: the client may never want anything any more *)
      match Eio.Time.Timeout.run_exn timeout (fun () -> Eio.Buf_read.ensure r 1) with
      | () -> head ()
      | exception (End_of_file | Eio.Time.Timeout) -> `Eof)
    | `More _ -> (
      match Eio.Time.Timeout.run_exn timeout rest with
      | head -> head
      | exception Eio.Time.Timeout -> `Slow
      | exception (End_of_file | Eio.Buf_read.Buffer_limit_exceeded) -> `Bad)
    | (`Head _ | `Bad | `Too_large) as head -> head
  in
  match head () with
  | `Eof -> Conn_eof
  | `Bad -> Bad_request "malformed request head"
  | `Too_large -> Too_large "request head too large"
  | `Slow -> Too_slow "the request head does not come to an end"
  | `Head (cs, n) ->
    let buf = cs.Cstruct.buffer in
    let sub off len = Bigstringaf.substring buf ~off ~len in
    (* materialize from the C-provided offsets while [cs] is still valid (before consume); no
       per-header trim/lowercase — the C parser already trims OWS, and lookups are case-insensitive *)
    let meth = sub out.(0) out.(1) and target = sub out.(2) out.(3) and version = sub out.(4) out.(5) in
    let rec build i acc = if i < 0 then acc else let o = 7 + (4 * i) in build (i - 1) ((sub out.(o) out.(o + 1), sub out.(o + 2) out.(o + 3)) :: acc) in
    let hs = build (out.(6) - 1) [] in
    Eio.Buf_read.consume r n;
    match
      check_host ~version hs;
      let framing = framing ~version hs in
      if framing <> `Length 0 then check_form hs;
      (match header hs "expect" with Some v when contains (String.lowercase_ascii v) "100-continue" -> continue () | _ -> ());
      match framing with
      | `Chunks -> read_chunked ~timeout r
      | `Length 0 -> ""
      | `Length n -> wait_for ~timeout r n; Eio.Buf_read.take n r
    with
    | body -> Req { meth; target; version; headers = hs; body }
    | exception Refused why -> why
    | exception Eio.Time.Timeout -> Too_slow "the request body does not come"
    | exception (End_of_file | Eio.Buf_read.Buffer_limit_exceeded) -> Bad_request "truncated body"

let to_request ~scheme ~remote_ip (p : parsed) : CH.request =
  let named, path, query_string = CH.split_target p.target in
  let host = Host_pattern.normalize (match named with Some host -> host | None -> Option.value (header p.headers "host") ~default:"") in
  CH.make_request ~meth:(CH.meth_of_string p.meth) ~path ~query_string ~headers:p.headers
    ~body:p.body ~host ~scheme ~remote_ip ~version:p.version ()

let is_ws_upgrade (p : parsed) =
  match header p.headers "upgrade" with
  | Some v -> contains (String.lowercase_ascii v) "websocket"
  | None -> false

(* What the client offers (RFC 7692 §7.1), and what it is told. It has to begin each of its messages anew, which spares us an inflater
   for every connection. We do so if it wants that. One that has room only for a smaller window gets nothing compressed. *)
let ws_compressed = function
  | Some offer when contains offer "permessage-deflate" && (not (contains offer "server_max_window_bits")) && !Deflate.enabled ->
    if contains offer "server_no_context_takeover" then (`Each, "permessage-deflate; server_no_context_takeover; client_no_context_takeover")
    else (`Together, "permessage-deflate; client_no_context_takeover")
  | _ -> (`No, "")

let ws_handshake (w : Eio.Buf_write.t) (p : parsed) =
  let key = match header p.headers "sec-websocket-key" with Some k -> k | None -> "" in
  let compressed, agreed = ws_compressed (header p.headers "sec-websocket-extensions") in
  let ext = if agreed = "" then "" else "Sec-WebSocket-Extensions: " ^ agreed ^ "\r\n" in
  Eio.Buf_write.string w
    ("HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n\
      Sec-WebSocket-Accept: " ^ Ws.accept_key key ^ "\r\n" ^ ext ^ "\r\n");
  Eio.Buf_write.flush w;
  compressed

(* keep-alive decision honoring the protocol version (RFC 7230 §6.3):
   - HTTP/1.1 defaults to keep-alive unless "Connection: close"
   - HTTP/1.0 defaults to close unless "Connection: keep-alive" *)
let want_keep_alive (p : parsed) : bool =
  let conn = Option.map String.lowercase_ascii (header p.headers "connection") in
  let is_11 = p.version = "HTTP/1.1" in
  match conn with
  | Some v when contains v "close" -> false
  | Some v when contains v "keep-alive" -> true
  | _ -> is_11

(* ---- unified error funnel ----
   ALL request-scoped errors flow through ONE function so the developer has a single place to
   customize error rendering (JSON vs HTML, request IDs, branded pages). The default renders
   plain text; the user overrides via [~on_error] on {!run}. *)

type request_error =
  | Handler_exception of exn * CH.request
  | Handler_timeout of CH.request
  | No_route of CH.request
  | Method_not_allowed of CH.request * CH.meth list (* the path exists but not for this method; the methods it DOES serve *)

(* The [Allow] header value for a path's declared methods: HEAD is added whenever GET is served (a GET
   route answers HEAD), OPTIONS is always present (we auto-answer it), and the list is emitted in a
   stable canonical order with any non-standard methods last. *)
let allow_header (declared : CH.meth list) : string =
  let has m = List.mem m declared in
  let std = List.filter (fun m -> has m || (m = CH.HEAD && has CH.GET) || m = CH.OPTIONS) [ CH.GET; CH.HEAD; CH.POST; CH.PUT; CH.PATCH; CH.DELETE; CH.OPTIONS ] in
  let others = List.filter (function CH.Other _ -> true | _ -> false) declared in
  String.concat ", " (List.map CH.string_of_meth (std @ others))

let default_on_error : request_error -> CH.response = function
  | Handler_exception _ -> CH.text ~status:500 "Internal Server Error"
  | Handler_timeout _ -> CH.text ~status:503 "Service Unavailable"
  | No_route _ -> CH.text ~status:404 "Not Found"
  | Method_not_allowed (_, allowed) -> { (CH.text ~status:405 "Method Not Allowed") with CH.headers = [ ("allow", allow_header allowed) ] }

(* A drop-in [~on_error] that renders framework errors (404/405/500/503) as JSON instead of plain text
   — for an API: [Paw.serve ~on_error:Server.json_on_error apps]. The 405 keeps its [Allow] header. paw
   carries no JSON library (prod-lean), so we hand-roll; the bodies are framework constants, but a tiny
   escaper keeps it correct if a message ever carries a quote. *)
let json_escape s =
  let buf = Buffer.create (String.length s + 2) in
  String.iter (fun c -> match c with '"' -> Buffer.add_string buf {|\"|} | '\\' -> Buffer.add_string buf {|\\|} | '\n' -> Buffer.add_string buf {|\n|} | '\r' -> Buffer.add_string buf {|\r|} | '\t' -> Buffer.add_string buf {|\t|} | c when Char.code c < 0x20 -> Buffer.add_string buf (Printf.sprintf {|\u%04x|} (Char.code c)) | c -> Buffer.add_char buf c) s;
  Buffer.contents buf

let json_error ?(extra_headers = []) ~status msg =
  { CH.status; headers = ("content-type", "application/json; charset=utf-8") :: extra_headers; body = Printf.sprintf {|{"error":"%s","status":%d}|} (json_escape msg) status }

let json_on_error : request_error -> CH.response = function
  | Handler_exception _ -> json_error ~status:500 "Internal Server Error"
  | Handler_timeout _ -> json_error ~status:503 "Service Unavailable"
  | No_route _ -> json_error ~status:404 "Not Found"
  | Method_not_allowed (_, allowed) -> json_error ~status:405 "Method Not Allowed" ~extra_headers:[ ("allow", allow_header allowed) ]

(* No endpoint answered. [allowed] is the set of methods the path is declared for, unioned across every
   endpoint on the host (empty ⇒ the path doesn't exist). A non-empty set means the request used the
   WRONG method: an OPTIONS probe with no explicit handler gets an automatic 204 + Allow, anything else
   gets a 405 + Allow. Only an empty set is a genuine 404. The Allow header is guaranteed present on the
   405 even when a custom [on_error] renders its own body and forgets it. *)
let resolve_miss ~on_error (req : CH.request) (allowed : CH.meth list) : CH.response =
  match allowed with
  | [] -> on_error (No_route req)
  | _ when req.CH.meth = CH.OPTIONS -> { CH.status = 204; headers = [ ("allow", allow_header allowed) ]; body = "" }
  | _ -> let r = on_error (Method_not_allowed (req, allowed)) in if Headers.mem r.CH.headers "allow" then r else { r with CH.headers = ("allow", allow_header allowed) :: r.CH.headers }

(* Run a handler under a per-request deadline. On timeout, Eio CANCELS the whole handler
   fiber tree — including any sub-fibers it forked (parallel fetches) and their in-flight
   IO. A thrown exception is caught. Both flow to the error funnel. (It bounds the handler's
   logic; a streamed body — send_chunked/SSE — is produced afterwards, so SSE isn't cut.) *)
let run_handler ~clock ~timeout ~on_error (handler : Pipeline.t) (req : CH.request) : Conn.t =
  let conn = Conn.make req in
  let failed error what =
    let answer = on_error what in
    (* some exceptions the app answers as a refusal, a 404 or 403: these are no failures *)
    let error = if answer.CH.status >= 500 then Some error else None in
    (* the access log tells a failure; without one it is told here, so that none is silent *)
    if Conn.access_sink conn = None then Option.iter (Setting.tell "%s %s: %s" (CH.string_of_meth req.CH.meth) req.CH.path) error;
    Conn.fail conn ?error answer
  in
  let attempt () =
    match handler conn with
    | conn -> Ok conn
    | exception exn ->
      let backtrace = Printexc.get_raw_backtrace () in
      Eio.Fiber.check (); (* it is no failure of the handler that the connection is over *)
      Error (`Exn (exn, backtrace))
  in
  (* arming an Eio timer + cancellation scope per request is expensive (it dominated the profile), and
     a per-request handler deadline only catches a handler stuck on a slow Eio op — so it is OPT-IN
     ([timeout] <= 0 ⇒ skip it; handlers bound their own slow upstream calls when needed). Slowloris
     is still defended at the read layer (see [loop]). *)
  match (if timeout <= 0. then attempt () else Eio.Time.with_timeout clock timeout attempt) with
  | Ok conn -> conn
  | Error `Timeout -> failed "handler timeout" (Handler_timeout req)
  | Error (`Exn (exn, backtrace)) -> failed (Access.failure exn backtrace) (Handler_exception (exn, req))

(* Answers to requests that came in one go leave together, up to this. Beyond it the client has to take some of them first: it could
   ask for thousands in the time that it takes nothing. *)
let burst = 256 * 1024

(* Answers the requests of one connection, one after the other. [resolve ~host] returns the precompiled endpoint handler(s) to try for a
   request: in prod (and on the dev gateway) it routes by Host pattern; on a dev convenience port it
   always returns that one endpoint's handler. Handlers are compiled ONCE at serve, never per request.
   [scheme] is the transport scheme — "https" when TLS was terminated in-process for this
   connection, else "http"; it becomes [Conn.scheme] so Secure cookies / force-https work over
   in-process HTTPS with no proxy. A paw pipeline may answer with an HTTP response OR a websocket
   upgrade (the ws is itself a paw). *)
(* [drain] ({!Drain}): while shutting down, every request read is counted in flight until its answer is
   written, and that answer closes its connection (the client learns it from [connection: close]). A
   connection is also counted from its accept until its FIRST request is read — a client that just
   connected is about to send one, and must not get an empty reply. Absent (a test driving one
   connection), nothing is counted. *)
let answer_requests ~sw ~peer ~now ~clock ~timeout ~request_timeout ~fs ~on_error ~(on_access : (Access.t -> unit) option) ~(drain : Drain.t option) ~scheme ~allowed ~(resolve : host:string -> Pipeline.t list) flow addr =
  (* the peer IP, computed once for the connection (all its requests share it) *)
  let remote_ip =
    match addr with `Tcp (ip, _) -> Some (Format.asprintf "%a" Eio.Net.Ipaddr.pp ip) | _ -> None
  in
  let r = Eio.Buf_read.of_flow flow ~max_size:(16 * 1024 * 1024) in
  Eio.Buf_write.with_flow flow @@ fun w ->
  (* it never became a conn, but operators still want to see many of these: a minimal event, without method and path *)
  let refuse status why =
    let resp = CH.text ~status (CH.reason_phrase status) in
    Response_writer.whole w resp ~keep_alive:false;
    Eio.Buf_write.flush w;
    match on_access with
    | Some f -> ( try f (Access.make ~meth:"" ~path:"" ~status ~dur_us:0 ~bytes:(String.length resp.body) ~ip:remote_ip ~error:(Some why) ()) with _ -> ())
    | None -> ()
  in
  (* honour Expect: 100-continue: tell the client to go ahead before we read the body *)
  let continue () = Eio.Buf_write.string w "HTTP/1.1 100 Continue\r\n\r\n"; Eio.Buf_write.flush w in
  (* per-connection scratch for the C head parser, reused across this connection's requests *)
  let out = Http_parse.make_out () in
  (* the drain bookkeeping, built once per connection (never a per-request closure) *)
  let leave () = match drain with Some d -> Drain.leave d | None -> () in
  (* once shutdown has begun, an answer closes its connection *)
  let want_keep_alive p = want_keep_alive p && not (match drain with Some d -> Drain.stopping d | None -> false) in
  (* fresh until the first request is read (or the connection ends without one) *)
  let fresh = ref (match drain with Some d -> Drain.arrive d; true | None -> false) in
  let settle_fresh () = if !fresh then (fresh := false; match drain with Some d -> Drain.depart d | None -> ()) in
  Fun.protect ~finally:settle_fresh @@ fun () ->
  let rec loop () =
    match read_request ~continue ~timeout r out with
    | Conn_eof -> ()
    | Bad_request why -> refuse 400 why
    | Too_large why -> refuse 413 why
    | Too_slow why -> refuse 408 why
    | Req p -> (
      (match drain with Some d -> Drain.enter d | None -> ());
      settle_fresh ();
      (* the answer is in flight until it is written; a websocket leaves the count BEFORE its session
         (a live channel is not a request being answered, and shutdown closes it) *)
      match answer p with
      | `Next -> leave (); loop ()
      | `Done -> leave ()
      | `Upgrade session -> leave (); session ()
      | exception e -> leave (); raise e)
  and answer p =
    begin
      (* [scheme] is the real transport: "https" when we terminated TLS in-process, else "http"; what a
         proxy in front says is up to the paws ({!Conn.over_https}). *)
      let req = to_request ~scheme ~remote_ip p in
      let host = req.CH.host in
      (* the endpoints matching this Host, most-specific-first (overlap: several may match). Try each
         on a FRESH conn (run_handler makes one from [req]); the first to ANSWER wins, a declining one
         (no route matched — its auth/matched middleware never fired, its conn discarded) falls
         through to the next. None answered / none matched → a clean 404. A handler exception becomes
         a clean 500, never a dropped connection. *)
      let rec try_each = function
        | [] -> Conn.respond (Conn.make req) (resolve_miss ~on_error req (allowed ~host ~path:req.CH.path))
        | handler :: rest ->
          let c = run_handler ~clock ~timeout:request_timeout ~on_error handler req in
          if Conn.answered c then c else try_each rest
      in
      let conn = try_each (resolve ~host) in
      (* Capture the ONE structured access event for this request and hand it to [on_access]. Called
         from each terminal path with the FINAL [status]/[bytes] — for the buffered path that is after
         {!Responder.finalize}, so [bytes] is the real post-gzip body length and [status] the final
         status (e.g. a 304). [dur_us] is read here (after the work), from the conn's single start
         stamp. Effect-isolated: a throwing sink never breaks the connection. *)
      let emit_access ?(meth = CH.string_of_meth req.CH.meth) ?(error = Conn.error conn) ~status ~bytes () =
        (* zero-cost when unused: with no [~on_access] AND no Logger sink on the conn, the event is
           never even built — a server that logs nothing pays nothing for the seam *)
        match (on_access, Conn.access_sink conn) with
        | None, None -> ()
        | oa, sink ->
          let a =
            Access.make ~meth ~path:req.CH.path ~status
              ~dur_us:(Conn.elapsed_us conn) ~bytes ~ip:(Conn.remote_ip conn) ~req_id:(Request_id.current conn)
              ~error ~version:req.CH.version ~host:req.CH.host ()
          in
          (* the generic structured seam (a metrics shipper / custom sink) AND the per-request sink the
             Logger paw installed (so a [Paw.use (Logger.make ())] line gets the accurate post-gzip
             size with no server wiring). Both effect-isolated. *)
          (match oa with Some f -> (try f a with _ -> ()) | None -> ());
          (match sink with Some f -> (try f a with _ -> ()) | None -> ())
      in
      match Conn.upgrade_handler conn with
      | Some setup when is_ws_upgrade p ->
        (* a paw requested a websocket upgrade — a long-lived ws, not a request/response, so it is
           outside the access log (it never produces a finalized HTTP response), but for a failure of
           the app's callbacks: that one is told, as a handler's is *)
        let failed exn backtrace =
          let error = Access.failure exn backtrace in
          if on_access = None && Conn.access_sink conn = None then Setting.tell "WS %s: %s" req.CH.path error
          else emit_access ~meth:"WS" ~error:(Some error) ~status:500 ~bytes:0 ()
        in
        let compressed = ws_handshake w p in
        `Upgrade (fun () -> Ws_connection.serve ~sw ~clock ~came:(fun () -> Peer.came peer) ~compressed ~failed r w setup)
      | _ -> (
        let keep_alive = want_keep_alive p in
        (* buffered HTTP response: run before_send hooks (e.g. security headers), then
           finalize (compression, ETag/304, Date, Content-Length) *)
        let send ?error resp =
          (* a throwing before_send hook must not kill the connection — fall back to the
             un-hooked response *)
          let resp = try Conn.apply_before_send conn resp with _ -> resp in
          let resp = try Responder.finalize ~now:(now ()) ~req resp with _ -> resp in
          Response_writer.whole w resp ~keep_alive;
          (* AFTER finalize: status is final, body is post-gzip — the exact on-the-wire size *)
          emit_access ?error ~status:resp.CH.status ~bytes:(String.length resp.CH.body) ();
          (* Flush only when the read buffer is drained. A lone request (buffer empty, client waiting)
             flushes immediately — no added latency. A pipelined burst (more requests already buffered)
             keeps batching its responses into the write buffer, so N pipelined requests cost a handful
             of write syscalls instead of N. (Buf_write also auto-flushes when its buffer fills, and
             with_flow flushes on close, so nothing is ever stranded.) *)
          if not (keep_alive && Eio.Buf_read.buffered_bytes r > 0) || Eio.Buf_write.pending_bytes w > burst then Eio.Buf_write.flush w;
          if keep_alive then `Next else `Done
        in
        match Conn.stream conn with
        | None -> send (match Conn.resp conn with Some resp -> resp | None -> CH.text ~status:404 "404 Not Found")
        | Some stream -> (
          (* a streamed response (file / chunks): run before_send over the status+headers,
             then stream the body without buffering it (no compression/Responder pass) *)
          let skel = Conn.resp_skeleton conn in
          let resp = try Conn.apply_before_send conn skel with _ -> skel in
          let sent = ref 0 in
          let ended ?error () = emit_access ?error ~status:resp.CH.status ~bytes:!sent () in
          match Response_writer.stream w flow ~fs ~req ~resp ~keep_alive ~sent stream with
          | Whole -> ended (); if keep_alive then `Next else `Done
          | Cut error -> ended ?error:(Option.map Option.some error) (); `Done
          | Nothing None -> send (CH.text ~status:404 "Not Found")
          | Nothing (Some (e, backtrace)) -> send ~error:(Some (Access.failure e backtrace)) (on_error (Handler_exception (e, req)))
          | Refused why -> send ~error:(Some why) (CH.text ~status:404 "Not Found")
          (* the client is gone, which is how most event streams end *)
          | exception e -> ended (); raise e))
    end
  in
  loop ()

(* One connection from its beginning to its end. With [https] it begins with TLS: a client that is not up to it, wants a name that there
   is no certificate for, or does not come to an end with it is dropped. The name is in the first thing it says. *)
let handle_conn ~now ~clock ~timeout ~request_timeout ~fs ~on_error ?on_access ?drain ?https ?(allowed = fun ~host:(_ : string) ~path:(_ : string) -> []) ~resolve socket addr =
  try
    Eio.Switch.run @@ fun sw ->
    let peer = Peer.watched ~sw ~timeout socket in
    let answer ~scheme flow = answer_requests ~sw ~peer ~now ~clock ~timeout ~request_timeout ~fs ~on_error ~on_access ~drain ~scheme ~allowed ~resolve flow addr in
    match https with
    | None -> answer ~scheme:"http" (Peer.flow peer)
    | Some https -> (
      let begun () =
        let wanted = Sni.host_of_client_hello (Peer.beginning peer ~whole:Sni.is_whole) in
        Option.map (fun certificate -> Tls_eio.server_of_flow certificate (Peer.flow peer)) (Https.certificate https wanted)
      in
      match Eio.Time.Timeout.run_exn timeout begun with
      | Some flow -> answer ~scheme:"https" (flow :> Peer.socket)
      | None -> ()
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception _ -> ())
  with Peer.Gone -> ()

(* TCP_NODELAY on every accepted connection (nginx's [tcp_nodelay on]). A response can leave in
   more than one write (Buf_write hands the kernel what it has — the head, then the rest of a large
   body); with Nagle on, a write after the first waits for the peer to ACK the one before, and the
   peer DELAYS that ACK (up to ~100 ms on macOS, 40 ms on Linux) hoping to piggyback it. Measured on
   a real app, one keep-alive connection: a 3.5 KB 404 rendered in 0.48 ms (p99) arrived at p99
   62 ms. Responses are already batched into as few writes as possible, so Nagle has nothing left to
   coalesce — it only adds the stall. *)
let no_delay flow =
  match Eio_unix.Resource.fd_opt flow with
  | Some fd -> (try Eio_unix.Fd.use_exn "tcp-nodelay" fd (fun u -> Unix.setsockopt u Unix.TCP_NODELAY true) with _ -> ())
  | None -> ()

(* What it tells when it listens. *)
type listening = { addresses : string list; plain : string list; urls : (string * string) list }

let in_words { addresses; plain; urls } =
  let rec listed = function [] -> "" | [ one ] -> one | [ one; other ] -> one ^ " and " ^ other | one :: others -> one ^ ", " ^ listed others in
  let own address = List.exists ((fun own -> String.starts_with ~prefix:own address)) [ "127."; "[::1]" ] in
  String.concat ""
    [
      "serving ";
      listed (List.map (fun (name, url) -> name ^ " at " ^ url) urls);
      (if urls = [] then "on " else ", on ");
      listed addresses;
      (if List.for_all own addresses then ", for this machine only" else "");
      (if plain = [] then "" else Printf.sprintf ". Who comes to %s with plain HTTP is sent there" (listed plain));
    ]

(* where it listens, and at which ports: in production there is one *)
let place ~dev ~tls entries =
  let ( let* ) = Result.bind in
  let* where = Listener.of_env ~dev in
  let* base = Listener.port ~dev ~tls in
  let* plan = Port_plan.of_base ~base ~count:(if dev then List.length entries else 0) in
  Ok (where, plan)

(* in development each endpoint has a port of its own (base+1+i) beside the gateway (base) *)
let named_urls ~tls (where, plan) entries =
  let url index = Printf.sprintf "%s://%s:%d" (if tls then "https" else "http") (Listener.host where) (Port_plan.endpoint_port plan ~index) in
  List.mapi (fun i (e : Endpoint.t Host_router.entry) -> (e.Host_router.name, url i)) entries

let dev_urls ?(tls = false) router =
  let entries = Host_router.entries router in
  match place ~dev:true ~tls entries with Ok place -> named_urls ~tls place entries | Error _ -> []

(* The minor heap a server domain allocates into: 1M words (8 MB) instead of the runtime's 256K. In
   OCaml 5 every minor collection stops EVERY domain, so it costs the whole server, and the more cores
   the more often one domain's full heap halts the rest. A request allocates its page's tree and
   strings (a 90 KB page is megabytes), so 2 MB minor heaps collected several times per request.
   Measured on a real app, 10 domains, 32 connections over its 661 pages: 450–735 req/s at the default,
   1,800 at 1M words, p50 44–77 ms → 10 ms. Larger sizes gain little more and cost 8 MB per domain per
   step. An explicit [s=] in OCAMLRUNPARAM is the operator's and is kept; the size is only ever raised.
   [Gc.set] sizes only the CALLING domain's heap (a domain spawned later starts at the default), so
   each worker domain sizes its own, once, on its first connection. *)
let minor_heap_words = 1 lsl 20
let minor_heap_sized = Domain.DLS.new_key (fun () -> false)

let size_minor_heap () =
  if not (Domain.DLS.get minor_heap_sized) then begin
    Domain.DLS.set minor_heap_sized true;
    let operator_set var =
      match Sys.getenv_opt var with
      | Some p -> List.exists (fun kv -> String.length kv >= 2 && kv.[0] = 's' && kv.[1] = '=') (String.split_on_char ',' p)
      | None -> false
    in
    let g = Gc.get () in
    if not (operator_set "OCAMLRUNPARAM" || operator_set "CAMLRUNPARAM") && g.Gc.minor_heap_size < minor_heap_words then
      Gc.set { g with Gc.minor_heap_size = minor_heap_words }
  end

let main serve = Open_files.allow_enough (); Eio_main.run serve

let has_too_many_files = function Eio.Io (Eio.Exn.X (Eio_unix.Unix_error ((Unix.EMFILE | Unix.ENFILE), _, _)), _) -> true | _ -> false

let run ?(timeout = 30.0) ?(request_timeout = 0.0) ?(grace = 10.0) ?(max_conns = 10_000) ?(held = []) ?parallelism ?dev ?https ?(on_error = default_on_error) ?on_access ?(on_listen = fun (_ : listening) -> ()) ~env (router : Endpoint.t Host_router.t) =
  let dev = match dev with Some d -> d | None -> Setting.is_dev () in
  (* every paw keyed by the app secret resolves it now: a missing production secret fails the boot *)
  Secret.check ();
  (* worker domains for true multicore (the nginx-worker model): each handles whole connections.
     Auto — 1 in dev (deterministic; the livereload relay is shared), all cores in prod — or set
     ~parallelism / PAW_PARALLELISM. (Named "parallelism", not "domains", which now means hosts.) *)
  let parallelism =
    match parallelism with
    | Some n -> max 1 n
    | None -> ( match Option.bind (Setting.get "PARALLELISM") int_of_string_opt with Some n -> max 1 n | None -> if dev then 1 else Domain.recommended_domain_count ())
  in
  size_minor_heap ();   (* before the worker domains spawn: each takes the size it starts with *)
  let domain_mgr = Eio.Stdenv.domain_mgr env in
  let clock = Eio.Stdenv.clock env in
  let now () = Eio.Time.now clock in
  let fs = Eio.Stdenv.fs env in
  let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock env) timeout in
  let places = Eio.Semaphore.make max_conns in
  let entries = Host_router.entries router in
  match place ~dev ~tls:(https <> None) entries with
  | Error msg -> Error (`Bad_plan msg)
  | Ok ((where, plan) as place) ->
  let exception Cannot_listen of [ `Bad_plan of string | `Port_in_use of int ] in
  (try
  (* compile EVERY endpoint's handler ONCE here — the route tables are built at boot, never per
     request — and look them up by physical identity (the same Endpoint.t objects the router returns). *)
  let compiled = List.map (fun (en : Endpoint.t Host_router.entry) -> (en.Host_router.ep, Endpoint.handler en.Host_router.ep)) entries in
  let handlers_for (eps : Endpoint.t list) : Pipeline.t list = List.filter_map (fun e -> List.assq_opt e compiled) eps in
  (* the Host-routed resolver: the precompiled handlers of every endpoint matching the Host,
     most-specific-first, with overlap handled by the dispatch (first to answer wins). *)
  let by_host ~(host : string) : Pipeline.t list = handlers_for (Host_router.route_all router ~host) in
  (* the parallel resolver consulted only AFTER every endpoint on the host declines: the methods the
     path is declared for, unioned across those endpoints, so the server can answer 405 / auto-OPTIONS
     instead of a blanket 404. Off the hot path entirely (a matched route never reaches it). *)
  let allowed_for ~(host : string) ~(path : string) : CH.meth list =
    Host_router.route_all router ~host |> List.concat_map (fun ep -> Endpoint.allowed_methods ep ~path) |> List.sort_uniq compare
  in
  (* a concrete host that matches an endpoint's first pattern, so its forced port can resolve EXACTLY
     as the gateway would for that host — including any same-domain overlap peers and the catch-all. *)
  let repr_host (e : Endpoint.t Host_router.entry) =
    let pick = function
      | Host_pattern.Exact h :: _ -> h
      | Host_pattern.Suffix s :: _ -> "app" ^ s (* ".acme.com" -> "app.acme.com", matches "*.acme.com" *)
      | Host_pattern.Any :: _ -> "localhost"
      | [] -> "localhost"
    in
    pick e.Host_router.patterns
  in
  (* (port, resolver) bindings: prod = one routed port; dev = the routed GATEWAY (prod-identical,
     at the base) plus ONE forced port per endpoint at base+1+i — contiguous, in declaration order,
     so the ports read cleanly: the base routes by Host, base+1.. are the named endpoints, no gaps.
     A forced port resolves AS THE GATEWAY WOULD for that endpoint's own host (route_all of a
     representative host), so same-domain overlap peers and catch-all fall-through behave exactly like
     prod — no /etc/hosts and no Host header needed. Several same-domain endpoints each get a port,
     and each shows the same full stack. Another base (--port) moves the whole block, so that several
     instances never collide. *)
  let binds =
    if not dev then [ (Port_plan.gateway plan, by_host, allowed_for) ]
    else
      let forced =
        List.mapi
          (fun i (e : Endpoint.t Host_router.entry) ->
            let host = repr_host e in
            ( Port_plan.endpoint_port plan ~index:i,
              (fun ~host:(_ : string) -> handlers_for (Host_router.route_all router ~host)),
              fun ~host:(_ : string) ~path -> allowed_for ~host ~path ))
          entries
      in
      (Port_plan.gateway plan, by_host, allowed_for) :: forced
  in
  Eio.Switch.run @@ fun sw ->
  (* graceful shutdown ({!Drain}): SIGINT/SIGTERM stops accepting, lets the requests being answered
     finish (each bounded by [request_timeout]) for at most [grace] seconds, then closes what is left —
     idle keep-alive connections and websockets, whose clients reconnect to the next process. What a
     zero-downtime deploy / k8s rolling update needs, and what makes a dev restart take milliseconds.
     The signal reaches Eio through a self-pipe: the handler writes one byte (async-signal-safe) and a
     fiber blocked on the pipe begins the drain at once — no polling interval in the way. *)
  let drain = Drain.create () in
  let wake_r, wake_w = Unix.pipe ~cloexec:true () in
  let on_sig (_ : int) = try ignore (Unix.single_write_substring wake_w "!" 0 1) with Unix.Unix_error _ -> () in
  let prev_int = Sys.signal Sys.sigint (Sys.Signal_handle on_sig) in
  let prev_term = Sys.signal Sys.sigterm (Sys.Signal_handle on_sig) in
  let drained, resolve_drained = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      (* the handlers go back to what they were before the pipe closes, so a later signal can never
         write into an fd number reused by something else *)
      Fun.protect ~finally:(fun () -> Sys.set_signal Sys.sigint prev_int; Sys.set_signal Sys.sigterm prev_term; Unix.close wake_r; Unix.close wake_w) @@ fun () ->
      Eio.Fiber.first
        (fun () -> Eio_unix.await_readable wake_r; Drain.begin_stop drain)
        (fun () -> Eio.Promise.await (Drain.stopped drain));
      Drain.quiet drain ~clock ~grace;
      Eio.Promise.resolve resolve_drained ());
  (* whoever starts this server may hold its sockets across restarts ([held]):
     connections made while the previous server stops and this one boots wait in the kernel's backlog
     instead of being refused — a reload lands on the new server the moment it accepts. Dev only. *)
    (* an inherited socket for a port this plan no longer binds (an endpoint was removed) is closed, so
     the supervisor can release it — a held port nobody accepts on would hang its clients *)
  List.iter (fun (port, fd) -> if not (List.exists (fun (p, _, _) -> p = port) binds) then (try Unix.close fd with Unix.Unix_error _ -> ())) held;
  let sockets port =
    match List.filter_map (fun (its, fd) -> if its = port then Some fd else None) held with
    | _ :: _ as sockets -> sockets
    | [] -> (
      match Listener.open_ where ~port with
      | Error why -> raise (Cannot_listen why)
      | Ok sockets ->
        (* dev, sockets of its own (the supervisor did not know the ports yet — the first boot):
           opt into SO_REUSEPORT AFTER the bind, so the supervisor can bind the same port BEFORE
           stopping this server and new connections queue for the next one (on BSD/macOS the
           last-bound listener takes them). Set after the bind, so a plain second bind — another
           server, a stale one — is still refused: conflict detection is untouched. *)
        if dev then List.iter (fun socket -> try Unix.setsockopt socket Unix.SO_REUSEPORT true with Unix.Unix_error _ -> ()) sockets;
        sockets)
  in
  let handle ?https ?allowed ~resolve flow addr =
    size_minor_heap ();   (* once per worker domain; then one domain-local read *)
    no_delay flow;
    handle_conn ~now ~clock ~timeout ~request_timeout ~fs ~on_error ?on_access ~drain ?https ?allowed ~resolve flow addr
  in
  let on_error e =
    (* a client going away mid-request (reset / broken pipe / EOF) is normal (a reload abandons
       in-flight connections) — not a server error; only genuinely unexpected errors get a line *)
    let s = Printexc.to_string e in
    let client_gone = e = End_of_file || contains s "Connection reset" || contains s "Connection_reset" || contains s "Broken pipe" || contains s "EPIPE" in
    if not client_gone then Setting.tell "connection error: %s" s
  in
  let on_trouble e =
    if has_too_many_files e then
      Setting.tell "%d files are open, and this process may not have more, so nobody can connect until some are closed. Each connection is one: raise the limit (ulimit -n, LimitNOFILE for systemd), or have fewer of them (max_conns)." (Open_files.limit ())
    else Setting.tell "nobody can connect just now: %s" (Printexc.to_string e)
  in
  let door handle socket = (socket, ((Eio_unix.Net.import_socket_listening ~sw ~close_unix:true socket :> [ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t), handle)) in
  let opened = List.concat_map (fun (port, resolve, allowed) -> List.map (door (handle ?https ~allowed ~resolve)) (sockets port)) binds in
  (* beside https the port of plain HTTP. What it is for can be done without, so a server that cannot have it goes on. *)
  let beside https =
    let its_port = Port_plan.gateway plan in
    match Https.plain_port https ~dev ~https:its_port with
    | Error why -> raise (Cannot_listen (`Bad_plan why))
    | Ok None -> []
    | Ok (Some port) -> (
      let answer = Https.answer_plain https ~plain:port ~https:its_port in
      let handle flow addr = handle ~resolve:(fun ~host:_ -> [ answer ]) flow addr in
      match Listener.open_ ~set_by:(Setting.name "HTTP_PORT") where ~port with
      | Ok sockets -> List.map (door handle) sockets
      | Error why ->
        let why = match why with `Port_in_use port -> Printf.sprintf "port %d is in use by another program" port | `Bad_plan why -> why in
        Https.tell (why ^ ". So nobody who comes with plain HTTP is sent here, and no authority can look there whether a name is yours");
        [])
  in
  let plain = Option.fold ~none:[] ~some:beside https in
  (* stop accepting when the drain begins; once it is quiet, cancel the rest (idle connections,
     websockets) instead of waiting for clients that will never hang up *)
  let accept () = Acceptor.run ~domain_mgr ~domains:parallelism ~clock ~places ~stop:(Drain.stopped drain) ~on_error ~on_trouble (List.map snd (opened @ plain)) in
  Eio.Fiber.fork ~sw (fun () -> Eio.Fiber.first accept (fun () -> Eio.Promise.await drained));
  (* only here: it does listen (a failed bind has left above) *)
  let told doors = List.concat_map (fun (socket, _) -> Listener.told socket) doors in
  on_listen { addresses = told opened; plain = told plain; urls = (if dev then named_urls ~tls:(https <> None) place entries else []) };
  (* an authority can look now *)
  Option.iter (Https.keep ~sw) https;
  Ok ()
  with Cannot_listen why -> Error (why :> [ `Bad_plan of string | `Port_in_use of int ]))
