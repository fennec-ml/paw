(* A request on its way through the paws, and what has become of its answer.

   It looks like a value that each paw gives on, and is one that they change: a request passes many paws, and none of them has to copy it.
   That is safe since a request belongs to one fiber. Whoever changes this has to know that somebody with an "earlier" one sees what
   happens later. *)

(* what has become of it: as long as it is open, paws are asked *)
type state = Open | Answered | Halted | Upgraded | Streaming

type stream = File of string * string | Chunked of string * ((string -> unit) -> unit)
type websocket = { setup : Ws_channel.t -> unit; origins : Origin.rule list option; protocols : string list; max_message : int }

type t = {
  req : Http.request;
  started_at : float;
  mutable incoming : Body.source option;  (* when the route takes the body while it comes in *)
  (* the answer *)
  mutable state : state;
  mutable status : int;
  mutable resp_headers : (string * string) list;
  mutable resp_body : string;
  mutable stream : stream option;
  mutable upgrade : websocket option;
  mutable before_send : (Http.response -> Http.response) list;  (* the last one first *)
  mutable before_send_last : (Http.response -> Http.response) list;
  (* what is read of the request when somebody asks for it *)
  mutable query_params : (string * string) list option;
  mutable cookies : (string * string) list option;
  mutable form : ((string * string) list * Multipart.part list) option;
  (* what paws have found out *)
  mutable assigns : Assigns.t;
  mutable meth_override : Http.meth option;
  mutable ip_override : string option;
  mutable scheme_override : string option;
  mutable route : string;  (* as it was declared, or "" *)
  mutable path_params : (string * string) list;
  mutable guard : (t -> t) option;  (* who is to be asked before a handler, and was not yet *)
  (* for the log *)
  mutable error : string option;
  mutable access_sink : (Access.t -> unit) option;
}

let make ?body req =
  { req; started_at = Access.now (); incoming = body; state = Open; status = 200; resp_headers = []; resp_body = ""; stream = None; upgrade = None;
    before_send = []; before_send_last = []; query_params = None; cookies = None; form = None; assigns = Assigns.empty; meth_override = None;
    ip_override = None; scheme_override = None; route = ""; path_params = []; guard = None; error = None; access_sink = None }

(* the request *)

let req c = c.req
let path c = c.req.path
let raw_path c = c.req.raw_path
let path_names c = List.map Paw_path.utf_8 (Paw_path.names (path c))
let meth c = match c.meth_override with Some meth -> meth | None -> c.req.meth
let host c = c.req.host
let scheme c = match c.scheme_override with Some scheme -> scheme | None -> c.req.scheme
let remote_ip c = match c.ip_override with Some _ as ip -> ip | None -> c.req.remote_ip
let version c = c.req.version
let started_at c = c.started_at
let elapsed_us c = Access.elapsed_us ~start:c.started_at
let req_header c name = Headers.get c.req.headers name
let req_headers c name = Headers.get_all c.req.headers name

let bearer c =
  match req_header c "authorization" with
  | Some said when String.length said >= 7 && Headers.ci_equal (String.sub said 0 7) "bearer " -> Some (String.trim (String.sub said 7 (String.length said - 7)))
  | _ -> None

(* of several proxies in a row each adds its own, and the first says how the client came *)
let over_https c =
  let first said = String.lowercase_ascii (String.trim (List.hd (String.split_on_char ',' said))) in
  scheme c = "https" || Option.map first (req_header c "x-forwarded-proto") = Some "https"

(* What somebody has written is a text, or it becomes one: a database refuses other bytes, and a browser that gets them over a
   websocket hangs up. *)
let texts pairs = List.map (fun (name, value) -> (Http.utf_8 name, Http.utf_8 value)) pairs

let query_string c = c.req.query_string

let query_params c =
  match c.query_params with
  | Some params -> params
  | None ->
    let params = texts (Http.parse_query c.req.query_string) in
    c.query_params <- Some params;
    params

let query c name = List.assoc_opt name (query_params c)

let cookies c =
  match c.cookies with
  | Some cookies -> cookies
  | None ->
    let cookies = Option.fold (req_header c "cookie") ~none:[] ~some:Cookie.parse_header in
    c.cookies <- Some cookies;
    cookies

let cookie c name = List.assoc_opt name (cookies c)

(* the body *)

let body c = match c.incoming with Some source -> source | None -> Body.of_string c.req.body
let content_type c = Option.value (req_header c "content-type") ~default:""
let boundary c = let said = content_type c in if Multipart.is_form said then Multipart.boundary_of_content_type said else None

let form c =
  match c.form with
  | Some form -> form
  | None ->
    let form =
      if String.starts_with ~prefix:"application/x-www-form-urlencoded" (String.lowercase_ascii (content_type c)) then (texts (Http.parse_query c.req.body), [])
      else
        let sort (part : Multipart.part) =
          match part.filename with
          | None -> Either.Left (part.name, part.data)
          | Some name -> Right { part with name = Http.utf_8 part.name; filename = Some (Http.utf_8 name) }
        in
        let fields, files = List.partition_map sort (Option.fold (boundary c) ~none:[] ~some:(fun boundary -> Multipart.parse ~boundary c.req.body)) in
        (texts fields, files)
    in
    c.form <- Some form;
    form

let body_params c = fst (form c)
let body_param c name = List.assoc_opt name (body_params c)
let files c = snd (form c)
let file c name = List.find_opt (fun (part : Multipart.part) -> part.name = name) (files c)

let each_part c f =
  match boundary c with
  | Some boundary -> Multipart.each ~boundary (body c) (fun part -> f { part with name = Http.utf_8 part.name; filename = Option.map Http.utf_8 part.filename })
  | None -> raise (Body.Refused (415, "this takes a form with files, which is multipart/form-data"))

let limit_body c at_most =
  let refuse () = raise (Body.Refused (413, Printf.sprintf "it has more than %d bytes" at_most)) in
  match c.incoming with
  | None -> if String.length c.req.body > at_most then refuse () else c
  | Some source ->
    (match Option.bind (req_header c "content-length") int_of_string_opt with Some length when length > at_most -> refuse () | _ -> ());
    let left = ref at_most in
    let read into =
      let n = Eio.Flow.single_read source into in
      left := !left - n;
      if !left < 0 then refuse () else n
    in
    c.incoming <- Some (Body.from read);
    c

(* the route *)

let set_route c route = c.route <- route
let route c = if c.route = "" then None else Some c.route
let set_path_params c params = c.path_params <- params; c
let path_params c = c.path_params
let path_param c name = List.assoc_opt name c.path_params

let segment c name =
  match path_param c name with
  | Some value -> value
  | None ->
    let there = match c.path_params with [] -> "none" | several -> String.concat ", " (List.map (fun (name, _) -> ":" ^ name) several) in
    invalid_arg (Printf.sprintf "Conn.segment: the matched route has no :%s (it has %s)" name there)

let param c name =
  match path_param c name with
  | Some _ as value -> value
  | None -> ( match query c name with Some _ as value -> value | None -> body_param c name)

(* what paws tell each other *)

let assign c key value = c.assigns <- Assigns.set c.assigns key value; c
let get c key = Assigns.get c.assigns key
let get_exn c key = Assigns.get_exn c.assigns key
let override_method c meth = c.meth_override <- Some meth; c
let override_remote_ip c ip = c.ip_override <- Some ip; c
let override_scheme c scheme = c.scheme_override <- Some scheme; c
let set_error c why = c.error <- Some why; c
let error c = c.error
let request_access_log c sink = c.access_sink <- Some sink; c
let access_sink c = c.access_sink

(* for the answer to come *)

let set_header c name value = c.resp_headers <- (name, value) :: c.resp_headers; c

let set_cookie c ?path ?domain ?max_age ?expires ?secure ?http_only ?same_site name value =
  set_header c "set-cookie" (Cookie.to_set_cookie ~name ~value ?path ?domain ?max_age ?expires ?secure ?http_only ?same_site ())

let delete_cookie c ?path ?domain name = set_cookie c ?path ?domain ~max_age:0 ~expires:0. name ""

let before_send ?(last = false) c hook =
  if last then c.before_send_last <- hook :: c.before_send_last else c.before_send <- hook :: c.before_send;
  c

let apply_before_send c resp =
  let apply hooks resp = match hooks with [] -> resp | _ -> List.fold_left (fun resp hook -> hook resp) resp (List.rev hooks) in
  apply c.before_send_last (apply c.before_send resp)

(* the answer *)

let set_status code c =
  c.status <- code;
  if c.state = Open then c.state <- Answered;
  c

let respond c (r : Http.response) =
  c.status <- r.status;
  (* there is one content type, and it is that of the answer *)
  c.resp_headers <- r.headers @ (if Headers.mem r.headers "content-type" then Headers.delete c.resp_headers "content-type" else c.resp_headers);
  c.resp_body <- r.body;
  c.state <- Answered;
  c

let fail ?error c (r : Http.response) =
  c.error <- error;
  c.resp_headers <- (if Headers.mem r.headers "cache-control" then [] else [ ("cache-control", "no-store") ]);
  c.stream <- None;
  c.upgrade <- None;
  respond c r

(* without a status of its own an answer has the one that was set before it, or 200 *)
let send ?status ?headers ~content_type c body = respond c (Http.respond ~status:(Option.value status ~default:c.status) ?headers ~content_type body)
let text ?status ?headers = send ?status ?headers ~content_type:"text/plain; charset=utf-8"
let html ?status ?headers = send ?status ?headers ~content_type:"text/html; charset=utf-8"
let json ?status ?headers = send ?status ?headers ~content_type:"application/json"

let redirect ?status c location =
  let usual () = if c.status / 100 = 3 then c.status else match c.req.meth with GET | HEAD -> 302 | _ -> 303 in
  c.status <- (match status with Some status -> status | None -> usual ());
  if c.state = Open then c.state <- Answered;
  set_header c "location" (Paw_path.address location)

(* the name twice: in letters that every browser knows, and as it is (RFC 6266) *)
let to_keep c name =
  let name = Filename.basename name in
  let plain = String.map (function ('"' | '\\') -> '_' | ' ' .. '~' as letter -> letter | _ -> '_') name in
  set_header c "content-disposition" (Printf.sprintf "attachment; filename=\"%s\"; filename*=UTF-8''%s" plain (Http.percent_encode name))

let download c ?content_type ~filename body = send (to_keep c filename) ~content_type:(Option.value content_type ~default:(Mime.of_path filename)) body
let streaming c stream = c.stream <- Some stream; c.state <- Streaming; c

let send_file c ?content_type ?download ~path () =
  let c = Option.fold download ~none:c ~some:(to_keep c) in
  streaming c (File (path, Option.value content_type ~default:(Mime.of_path path)))

let send_chunked c ?(content_type = "application/octet-stream") produce = streaming c (Chunked (content_type, produce))

let upgrade c ?origins ?(protocols = []) ?(max_message = Ws.max_message_size) setup =
  c.upgrade <- Some { setup; origins = Option.map (List.map Origin.rule) origins; protocols; max_message };
  c.state <- Upgraded;
  c

let halt c = if c.state = Open then c.state <- Halted; c

(* what the server asks for *)

let answered c = c.state <> Open
let resp_skeleton c = { Http.status = c.status; headers = c.resp_headers; body = "" }
let resp c = if c.state = Answered then Some { Http.status = c.status; headers = c.resp_headers; body = c.resp_body } else None
let resp_headers c = c.resp_headers
let stream c = c.stream
let websocket c = c.upgrade

(* between a route and its handler *)

let guard c paw = c.guard <- Some paw; c

let enter c handler =
  match c.guard with
  | None -> handler c
  | Some guard ->
    c.guard <- None;
    let c = guard c in
    if answered c then c else handler c

(* does the answer give away something? Not one that refuses or sends elsewhere, and not what a browser asks beforehand *)
let gives c = match c.state with Answered -> c.status < 300 && meth c <> OPTIONS | Streaming | Upgraded -> true | Open | Halted -> false

(* somebody has answered without [enter]: the answer is kept back while the guard is asked *)
let check_answer c =
  if Option.is_none c.guard || not (gives c) then c
  else begin
    let { status; resp_headers; resp_body; state; upgrade; stream; _ } = c in
    c.status <- 200;
    c.resp_headers <- [];
    c.resp_body <- "";
    c.state <- Open;
    c.upgrade <- None;
    c.stream <- None;
    enter c (fun c ->
        c.status <- status;
        c.resp_headers <- c.resp_headers @ resp_headers;
        c.resp_body <- resp_body;
        c.state <- state;
        c.upgrade <- upgrade;
        c.stream <- stream;
        c)
  end

(* The connection for which a page is rendered. Each fiber has its own, and those that it starts have it, too. A test without an event loop
   has no fibers. *)
let rendered : t Eio.Fiber.key = Eio.Fiber.create_key ()
let rendered_without_eio = ref None
let of_fiber () = match Eio.Fiber.get rendered with found -> Some found | exception Stdlib.Effect.Unhandled _ -> None
let current () = match of_fiber () with Some (Some c) -> Some c | Some None | None -> !rendered_without_eio

let with_current c f =
  match of_fiber () with
  | Some _ -> Eio.Fiber.with_binding rendered c f
  | None ->
    let before = !rendered_without_eio in
    rendered_without_eio := Some c;
    Fun.protect f ~finally:(fun () -> rendered_without_eio := before)

let pp out c =
  Format.fprintf out "<conn %s %s%s>" (Http.string_of_meth (meth c)) (path c) (if c.state = Answered then Printf.sprintf " → %d" c.status else "")
