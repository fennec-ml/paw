(* The connection a request flows through — the single value every paw touches.
   Inspired by Plug's conn, with two deliberate departures that OCaml lets us make
   where the BEAM could not:

   1. TYPED assigns (see {!Assigns}) — no untyped map, no casts, and no need for
      Plug's separate [private] store (type identity already isolates keys).

   2. MUTABLE-backed, with the SAME [conn -> conn] API. A paw still returns a conn
      and pipelines still read as a |> chain, but a setter mutates in place and
      returns the same physical value, so a request flowing through N paws does not
      allocate N conn records. This is safe by construction under Eio: one conn per
      request, handled sequentially in its own fiber, never shared across fibers.
      (Caveat for contributors: because it mutates, a held reference to an "earlier"
      conn sees later changes. A linear pipeline never does this; the public type is
      abstract so callers can't depend on the fields.)

   Model: building the response (status / headers / cookies) does NOT answer — the
   pipeline keeps running; only an ANSWERER (a body, redirect, stream, halt, or
   upgrade) sets the [state] away from [Unset] and short-circuits the rest of the pipe.

   This file mirrors conn.mli's sections: consumption, readers, assigns, builders,
   answerers. Server-side only — conns never cross to the client. *)

module H = Http

(* The connection's lifecycle. [Unset] = still flowing (the pipeline continues);
   anything else = answered (downstream paws are skipped). A sum type instead of a
   handful of booleans makes [answered] one comparison and keeps illegal combinations
   (a body on an upgrade, say) unrepresentable. *)
type state =
  | Unset      (* no response yet — keep running paws *)
  | Set        (* a response body is set — answered *)
  | Halted     (* explicitly halted with no response — answered (=> 404 if nothing else) *)
  | Upgraded   (* a websocket upgrade is pending — answered *)
  | Streaming  (* a streamed response (file / chunks) is pending — answered *)

(* a response whose body the server streams rather than buffering into [resp_body] *)
type stream =
  | File of string * string                          (* path, content-type *)
  | Chunked of string * ((string -> unit) -> unit)   (* content-type, producer fed an [emit] *)

type websocket = { setup : Ws_channel.t -> unit; origins : Host_pattern.t list option; protocols : string list; max_message : int }

type t = {
  req : H.request;
  mutable incoming : Body.source option;                       (* the body, when the route takes it as it comes *)
  started_at : float;                                    (* request start stamp (epoch s), taken
                                                            once at [make] — the ONE request timer
                                                            shared by the logger, metrics, and the
                                                            response-time header (see {!Access}) *)
  mutable status : int;                                  (* response status (default 200) *)
  mutable resp_headers : (string * string) list;         (* accumulated, most-recent first *)
  mutable resp_body : string;
  mutable state : state;
  mutable upgrade : websocket option;
  mutable stream : stream option;                         (* a pending streamed response *)
  mutable before_send : (H.response -> H.response) list;  (* prepended (O(1)); applied FIFO *)
  mutable before_send_last : (H.response -> H.response) list;  (* the same, after every ordinary hook *)
  mutable assigns : Assigns.t;
  (* request views parsed on first read and cached (safe: one fiber per conn) *)
  mutable query_params : (string * string) list option;
  mutable cookies : (string * string) list option;
  mutable body_params : (string * string) list option;   (* form fields *)
  mutable files : Multipart.part list option; (* multipart uploads *)
  mutable meth_override : H.meth option;                   (* set by a method-override paw *)
  mutable ip_override : string option;                     (* real client IP, set by a trusted-proxy paw *)
  mutable scheme_override : string option;                 (* forwarded scheme, set by a trusted-proxy paw *)
  mutable path_params : (string * string) list;           (* captured by a :param / *splat route *)
  mutable route : string;                                 (* as it was declared, "" for none *)
  mutable guard : (t -> t) option;                         (* who is asked before a route's handler runs,
                                                              and has not been asked yet: see {!enter} *)
  mutable error : string option;                           (* a short error message when the request
                                                              failed through the funnel (handler
                                                              exception / timeout); read into the
                                                              {!Access} event for the log *)
  mutable access_sink : (Access.t -> unit) option;         (* a per-request access-log sink the
                                                              {!Logger} paw installs; the server calls
                                                              it with the FINAL (post-finalize)
                                                              {!Access} event, so the log line carries
                                                              the real post-gzip size even though the
                                                              paw itself runs before finalize *)
}

(* a fresh conn for an incoming request *)
let make ?body (req : H.request) : t =
  { req; incoming = body; started_at = Access.now (); status = 200; resp_headers = []; resp_body = ""; state = Unset;
    upgrade = None; stream = None; before_send = []; before_send_last = []; assigns = Assigns.empty; query_params = None;
    cookies = None; body_params = None; files = None; meth_override = None; ip_override = None;
    scheme_override = None; path_params = []; route = ""; guard = None; error = None; access_sink = None }

(* ============================ server-facing consumption ====================== *)
(* What the server reads off a finished conn to write the response. Not usually
   needed in userland, but part of the contract (the server is a legitimate caller). *)

let req (c : t) : H.request = c.req

(* the buffered response the conn answered with, if any *)
let resp (c : t) : H.response option =
  match c.state with
  | Set -> Some { H.status = c.status; headers = c.resp_headers; body = c.resp_body }
  | Unset | Halted | Upgraded | Streaming -> None

(* the status + headers with an empty body — for running before_send over a streamed
   or headers-only response *)
let resp_skeleton (c : t) : H.response = { H.status = c.status; headers = c.resp_headers; body = "" }

let resp_headers (c : t) = c.resp_headers
let websocket (c : t) = c.upgrade
let stream (c : t) : stream option = c.stream

(* apply all before_send hooks to a response, in registration order (FIFO) — the
   server calls this once the final response is materialized *)
let apply_before_send (c : t) (r : H.response) : H.response =
  let r = List.fold_left (fun r f -> f r) r (List.rev c.before_send) in
  match c.before_send_last with [] -> r | last -> List.fold_left (fun r f -> f r) r (List.rev last)

(* answered = anything but Unset; the runner stops feeding paws once answered *)
let answered (c : t) : bool = c.state <> Unset

(* ============================ request readers ================================ *)

let path (c : t) : string = c.req.H.path
let raw_path (c : t) : string = c.req.H.raw_path

(* the effective method — a method-override paw may have replaced it *)
let meth (c : t) : H.meth = match c.meth_override with Some m -> m | None -> c.req.H.meth

let host (c : t) : string = c.req.H.host

(* effective scheme/IP — a trusted-proxy paw may have rewritten them from X-Forwarded-* headers *)
let scheme (c : t) : string = match c.scheme_override with Some s -> s | None -> c.req.H.scheme
let remote_ip (c : t) : string option = match c.ip_override with Some _ as ip -> ip | None -> c.req.H.remote_ip
let version (c : t) : string = c.req.H.version

(* when this request started (epoch seconds), stamped at [make]. The single timer every timing
   paw + the access log read, instead of each grabbing its own clock at entry. *)
let started_at (c : t) : float = c.started_at

(* microseconds elapsed since the request started — the request's duration so far, computed from
   the one start stamp (see {!Access.elapsed_us}). *)
let elapsed_us (c : t) : int = Access.elapsed_us ~start:c.started_at

(* record / read a short error message for the access log (set by the server's error funnel when a
   handler raises or times out). Not an answerer — purely observational. *)
let set_error (c : t) (msg : string) : t = c.error <- Some msg; c
let error (c : t) : string option = c.error

(* install / read a per-request access-log sink. The {!Logger} paw sets one; the server invokes it
   with the final post-finalize {!Access} event (so the line gets the real post-gzip size). Setting
   it twice keeps the latest (a single logger per pipeline is the norm). Not an answerer. *)
let request_access_log (c : t) (sink : Access.t -> unit) : t = c.access_sink <- Some sink; c
let access_sink (c : t) : (Access.t -> unit) option = c.access_sink

(* a request header, case-insensitive (the first value if repeated) *)
let req_header (c : t) (k : string) : string option = Headers.get c.req.H.headers k

(* all values for a (possibly repeated) request header, in order *)
let req_headers (c : t) (k : string) : string list = Headers.get_all c.req.H.headers k

(* What somebody has written is a text, or it becomes one: a database refuses other bytes, and a browser that gets them over a
   websocket hangs up. *)
let texts pairs = List.map (fun (name, value) -> (H.utf_8 name, H.utf_8 value)) pairs

(* query params, percent-decoded, parsed + cached on first read *)
let query_params (c : t) : (string * string) list =
  match c.query_params with
  | Some p -> p
  | None ->
    let p = texts (H.parse_query c.req.H.query_string) in
    c.query_params <- Some p;
    p

let query (c : t) (k : string) : string option = List.assoc_opt k (query_params c)
let query_string (c : t) : string = c.req.H.query_string

(* request cookies, parsed + cached on first read *)
let cookies (c : t) : (string * string) list =
  match c.cookies with
  | Some ck -> ck
  | None ->
    let ck =
      match Headers.get c.req.H.headers "cookie" with
      | Some h -> Cookie.parse_header h
      | None -> []
    in
    c.cookies <- Some ck;
    ck

let cookie (c : t) (name : string) : string option = List.assoc_opt name (cookies c)

(* parse the body's form fields + file parts by content type, once, into the caches *)
let ensure_body (c : t) : unit =
  if c.body_params = None then begin
    let ct = Option.value (Headers.get c.req.H.headers "content-type") ~default:"" in
    let params, files =
      if String.starts_with ~prefix:"application/x-www-form-urlencoded" (String.lowercase_ascii ct) then
        (H.parse_query c.req.H.body, [])
      else if Multipart.is_form ct then
        match Multipart.boundary_of_content_type ct with
        | Some b ->
          let parts = Multipart.parse ~boundary:b c.req.H.body in
          let fields =
            List.filter_map
              (fun (p : Multipart.part) ->
                if p.filename = None then Some (p.name, p.data) else None)
              parts
          in
          let files =
            List.filter_map
              (fun (p : Multipart.part) ->
                Option.map (fun filename -> { p with name = H.utf_8 p.name; filename = Some (H.utf_8 filename) }) p.filename)
              parts
          in
          (fields, files)
        | None -> ([], [])
      else ([], [])
    in
    c.body_params <- Some (texts params);
    c.files <- Some files
  end

let body_params (c : t) : (string * string) list = ensure_body c; Option.value c.body_params ~default:[]
let body_param (c : t) (k : string) : string option = List.assoc_opt k (body_params c)

let files (c : t) : Multipart.part list = ensure_body c; Option.value c.files ~default:[]
let file (c : t) (name : string) : Multipart.part option =
  List.find_opt (fun (p : Multipart.part) -> p.name = name) (files c)

let body (c : t) : Body.source = match c.incoming with Some source -> source | None -> Body.of_string c.req.H.body

let each_part c f =
  match Option.bind (Headers.get c.req.headers "content-type") (fun said -> if Multipart.is_form said then Multipart.boundary_of_content_type said else None) with
  | Some boundary ->
    Multipart.each ~boundary (body c) (fun part -> f { part with name = H.utf_8 part.name; filename = Option.map H.utf_8 part.filename })
  | None -> raise (Body.Refused (415, "this takes a form with files, which is multipart/form-data"))

let limit_body c at_most =
  let refuse () = raise (Body.Refused (413, Printf.sprintf "it has more than %d bytes" at_most)) in
  match c.incoming with
  | None -> if String.length c.req.body > at_most then refuse () else c
  | Some source ->
    (match Option.bind (Headers.get c.req.headers "content-length") int_of_string_opt with Some length when length > at_most -> refuse () | _ -> ());
    let left = ref at_most in
    let read into =
      let n = Eio.Flow.single_read source into in
      left := !left - n;
      if !left < 0 then refuse () else n
    in
    c.incoming <- Some (Body.from read);
    c

let path_names (c : t) : string list = List.map Paw_path.utf_8 (Paw_path.names (path c))

let path_params (c : t) : (string * string) list = c.path_params
let path_param (c : t) (k : string) : string option = List.assoc_opt k c.path_params

(* a matched route's own segment is always there: asking for one it doesn't have is a typo *)
let segment (c : t) (k : string) : string =
  match List.assoc_opt k c.path_params with
  | Some v -> v
  | None ->
    invalid_arg
      (Printf.sprintf "Conn.segment: the matched route has no :%s (it has %s)" k
         (match c.path_params with [] -> "none" | ps -> String.concat ", " (List.map (fun (n, _) -> ":" ^ n) ps)))

(* of several proxies in a row each adds its own, and the first says how the client came *)
let over_https (c : t) : bool =
  let first said = String.lowercase_ascii (String.trim (List.hd (String.split_on_char ',' said))) in
  scheme c = "https" || Option.map first (req_header c "x-forwarded-proto") = Some "https"

(* the token of [Authorization: Bearer <token>] — the scheme is case-insensitive (RFC 7235) *)
let bearer (c : t) : string option =
  match req_header c "authorization" with
  | Some v when String.length v >= 7 && String.lowercase_ascii (String.sub v 0 7) = "bearer " ->
    Some (String.trim (String.sub v 7 (String.length v - 7)))
  | _ -> None

(* the value for [k], checked in order: path param, then query string, then form body *)
let param (c : t) (k : string) : string option =
  match List.assoc_opt k c.path_params with
  | Some v -> Some v
  | None -> ( match query c k with Some v -> Some v | None -> body_param c k)

(* ============================ typed assigns ================================== *)
(* request-scoped, type-safe key/value storage; no casts (see {!Assigns}) *)

let assign (c : t) (k : 'a Assigns.key) (v : 'a) : t =
  c.assigns <- Assigns.set c.assigns k v;
  c

let get (c : t) (k : 'a Assigns.key) : 'a option = Assigns.get c.assigns k
let get_exn (c : t) (k : 'a Assigns.key) : 'a = Assigns.get_exn c.assigns k

(* ============================ response builders ============================== *)
(* These mutate the response but do NOT answer (state stays Unset), so a middleware
   can set a header/cookie and let the pipeline keep running; the value survives a
   later answering paw. The sole exception is documented on [set_status]. *)

(* set/override the response status. With no prior response this DOES answer (an empty
   body) — the one set_* that's terminal; after an answering paw it just overrides. *)
let set_status code (c : t) : t =
  c.status <- code;
  if c.state = Unset then c.state <- Set;
  c

(* add a response header (assoc list; accumulates, most-recent first) *)
let set_header (c : t) (k : string) (v : string) : t =
  c.resp_headers <- (k, v) :: c.resp_headers;
  c

(* set a response cookie — a Set-Cookie header (does NOT answer) *)
let set_cookie (c : t) ?path ?domain ?max_age ?expires ?secure ?http_only ?same_site
    (name : string) (value : string) : t =
  let sc =
    Cookie.to_set_cookie ~name ~value ?path ?domain ?max_age ?expires ?secure
      ?http_only ?same_site ()
  in
  c.resp_headers <- ("set-cookie", sc) :: c.resp_headers;
  c

(* expire a cookie now (empty value, Max-Age=0, Expires in the past) *)
let delete_cookie (c : t) ?path ?domain (name : string) : t =
  let sc =
    Cookie.to_set_cookie ~name ~value:"" ?path ?domain ~max_age:0 ~expires:0.0 ()
  in
  c.resp_headers <- ("set-cookie", sc) :: c.resp_headers;
  c

(* override the effective method (used by a method-override paw) *)
let override_method (c : t) (m : H.meth) : t = c.meth_override <- Some m; c

(* override the effective client IP / scheme (used by a trusted-proxy paw from forwarded headers) *)
let override_remote_ip (c : t) (ip : string) : t = c.ip_override <- Some ip; c
let override_scheme (c : t) (s : string) : t = c.scheme_override <- Some s; c

(* set the captured path params (used by a :param/route) *)
let set_route c route = c.route <- route
let route c = if c.route = "" then None else Some c.route
let set_path_params (c : t) (ps : (string * string) list) : t = c.path_params <- ps; c

(* ---- between a route and its handler ---- *)

let guard (c : t) (paw : t -> t) : t = c.guard <- Some paw; c

(* a route has matched: what guards it is asked first, once *)
let enter (c : t) (handler : t -> t) : t =
  match c.guard with
  | None -> handler c
  | Some guard ->
    c.guard <- None;
    let c = guard c in
    if answered c then c else handler c

(* does the answer give away something? Not one that refuses or sends elsewhere, and not what a browser asks beforehand *)
let gives (c : t) : bool =
  match c.state with Set -> c.status < 300 && meth c <> H.OPTIONS | Streaming | Upgraded -> true | Unset | Halted -> false

(* somebody has answered without [enter]: the answer is kept back while the guard is asked *)
let check_answer (c : t) : t =
  if c.guard = None || not (gives c) then c
  else begin
    let status = c.status and headers = c.resp_headers and body = c.resp_body and state = c.state and upgrade = c.upgrade and stream = c.stream in
    c.status <- 200;
    c.resp_headers <- [];
    c.resp_body <- "";
    c.state <- Unset;
    c.upgrade <- None;
    c.stream <- None;
    enter c (fun c ->
        c.status <- status;
        c.resp_headers <- c.resp_headers @ headers;
        c.resp_body <- body;
        c.state <- state;
        c.upgrade <- upgrade;
        c.stream <- stream;
        c)
  end

(* register a hook run on the final response just before sending. O(1): we prepend and
   reverse on apply, so hooks run in registration order (FIFO). This is how a paw
   touches the RESPONSE (compression, security headers, logging) without answering. *)
let before_send ?(last = false) (c : t) (f : H.response -> H.response) : t =
  if last then c.before_send_last <- f :: c.before_send_last else c.before_send <- f :: c.before_send;
  c

(* ============================ answerers ===================================== *)
(* These set a response and short-circuit the rest of the pipeline (state <> Unset). *)

(* answer from a full {!H.response}. Pre-set headers (from set_header) are preserved;
   the answer's content-type wins so exactly one ships. *)
let respond (c : t) (r : H.response) : t =
  c.status <- r.H.status;
  let prior =
    if Headers.mem r.H.headers "content-type" then
      Headers.delete c.resp_headers "content-type"
    else c.resp_headers
  in
  c.resp_headers <- r.H.headers @ prior;
  c.resp_body <- r.H.body;
  c.state <- Set;
  c

let fail ?error (c : t) (r : H.response) : t =
  c.error <- error;
  c.resp_headers <- (if Headers.mem r.H.headers "cache-control" then [] else [ ("cache-control", "no-store") ]);
  c.stream <- None;
  c.upgrade <- None;
  respond c r

(* without a status of its own an answer has the one that was set before it: 200, unless [set_status] was there *)
let send ?status ?headers ~content_type (c : t) (body : string) : t =
  respond c (H.respond ~status:(Option.value status ~default:c.status) ?headers ~content_type body)

let text ?status ?headers = send ?status ?headers ~content_type:"text/plain; charset=utf-8"
let html ?status ?headers = send ?status ?headers ~content_type:"text/html; charset=utf-8"
let json ?status ?headers = send ?status ?headers ~content_type:"application/json"

(* answer with a redirect: a Location header + a 3xx status (302 by default) *)
(* the default status follows the request: after a POST (or any unsafe method) it is 303 See Other —
   "GET this next", the post-redirect-get status; after a GET/HEAD, 302 Found *)
let redirect ?status (c : t) (location : string) : t =
  let status =
    match status with
    | Some s -> s
    | None when c.status / 100 = 3 -> c.status
    | None -> ( match c.req.H.meth with H.GET | H.HEAD -> 302 | _ -> 303)
  in
  c.resp_headers <- ("location", Paw_path.address location) :: c.resp_headers;
  c.status <- status;
  if c.state = Unset then (c.resp_body <- ""; c.state <- Set);
  c

(* RFC 6266 Content-Disposition for an attachment: a sanitized ASCII [filename="…"] (control chars,
   quotes and backslashes neutralized so a crafted name can't inject a header) PLUS an RFC 5987
   [filename*=UTF-8''…] so non-ASCII names survive in modern browsers. Only the basename is used. *)
let attachment_disposition (filename : string) : string =
  let base = Filename.basename filename in
  let ascii = String.map (fun ch -> if ch = '"' || ch = '\\' || Char.code ch < 0x20 || Char.code ch > 0x7e then '_' else ch) base in
  Printf.sprintf "attachment; filename=\"%s\"; filename*=UTF-8''%s" ascii (H.percent_encode base)

(* stream a file from disk; the content type defaults to the path's MIME type. [download:name] serves
   it as an attachment (the browser saves it as [name] instead of rendering it). *)
let send_file (c : t) ?content_type ?download ~(path : string) () : t =
  let ct = match content_type with Some t -> t | None -> Mime.of_path path in
  let c = match download with Some name -> set_header c "content-disposition" (attachment_disposition name) | None -> c in
  c.stream <- Some (File (path, ct));
  c.state <- Streaming;
  c

(* answer with in-memory bytes as a downloadable attachment (a generated CSV / PDF / report). The
   content type defaults to [filename]'s MIME type. *)
let download (c : t) ?content_type ~(filename : string) (body : string) : t =
  let ct = match content_type with Some t -> t | None -> Mime.of_path filename in
  send (set_header c "content-disposition" (attachment_disposition filename)) ~content_type:ct body

(* stream a chunked (Transfer-Encoding: chunked) body: [produce emit] is run by the
   server, calling [emit] for each chunk. Use content-type "text/event-stream" for SSE. *)
let send_chunked (c : t) ?(content_type = "application/octet-stream")
    (produce : (string -> unit) -> unit) : t =
  c.stream <- Some (Chunked (content_type, produce));
  c.state <- Streaming;
  c

(* answer by upgrading to a websocket; [setup] receives the live channel *)
let upgrade (c : t) ?origins ?(protocols = []) ?(max_message = Ws.max_message_size) setup : t =
  c.upgrade <- Some { setup; origins = Option.map (List.map Origin.pattern) origins; protocols; max_message };
  c.state <- Upgraded;
  c

(* explicitly halt without a response — rare; mostly answering implies a halt *)
let halt (c : t) : t =
  if c.state = Unset then c.state <- Halted;
  c

(* a compact toplevel rendering — method, path, and the response status once one is set — so a [Conn.t]
   shows as e.g. [<conn GET /users → 200>] in the REPL instead of [<abstr>]. *)
let pp fmt (c : t) =
  let status = match resp c with Some r -> Printf.sprintf " \xe2\x86\x92 %d" r.H.status | None -> "" in
  Format.fprintf fmt "<conn %s %s%s>" (H.string_of_meth (meth c)) (path c) status

(* The conn a RENDER is serving — bound around an SSR app's render (Endpoint.app), so a page's
   server-only data fetcher can read the session / a cookie / the signed-in user the way a Next server
   component reads cookies(). Fiber-local (concurrent renders never share it; forked fetch fibers inherit
   it); a plain ref when no Eio scheduler runs (unit tests). Only renders pay for the binding — a plain
   route never touches it. *)
let _current_key : t Eio.Fiber.key = Eio.Fiber.create_key ()
let _current_fallback : t option ref = ref None

let current () =
  match (try Eio.Fiber.get _current_key with Stdlib.Effect.Unhandled _ -> None) with
  | Some c -> Some c
  | None -> !_current_fallback

let with_current c f =
  match (try `Eio (ignore (Eio.Fiber.get _current_key : t option)) with Stdlib.Effect.Unhandled _ -> `Plain) with
  | `Eio () -> Eio.Fiber.with_binding _current_key c f
  | `Plain ->
    let saved = !_current_fallback in
    _current_fallback := Some c;
    Fun.protect f ~finally:(fun () -> _current_fallback := saved)
