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
  on_error : (t -> Request_error.t -> Http.response) option;  (* of the endpoint that is asked *)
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
  mutable path_override : string option;
  mutable ip_override : string option;
  mutable scheme_override : string option;
  mutable route : string;  (* as it was declared, or "" *)
  mutable path_params : (string * string) list;
  mutable guard : (t -> t) option;  (* who is to be asked before a handler, and was not yet *)
  (* for the log *)
  mutable error : string option;
  mutable access_sink : (Access.t -> unit) option;
}

let make ?body ?on_error req =
  { req; started_at = Access.now (); on_error; incoming = body; state = Open; status = 200; resp_headers = []; resp_body = ""; stream = None; upgrade = None;
    before_send = []; before_send_last = []; query_params = None; cookies = None; form = None; assigns = Assigns.empty; meth_override = None; path_override = None;
    ip_override = None; scheme_override = None; route = ""; path_params = []; guard = None; error = None; access_sink = None }

(* the request *)

let req c = c.req
let%test_unit "req returns the request" =
  let base = Http.make_request ~meth:Http.GET ~path:"/p" ~query_string:"a=1" ~host:"h" ~scheme:"https"
               ~remote_ip:(Some "1.2.3.4") ~version:"HTTP/1.1"
               ~headers:[ ("X-M", "a"); ("X-M", "b"); ("Cookie", "c=1") ] () in
  Hunt_unit.check_eq "req returns the request" ~expected:"/p" ~got:(req (make base)).Http.path

let path c = match c.path_override with Some path -> path | None -> c.req.path
let%test_unit "path" =
  let base = Http.make_request ~meth:Http.GET ~path:"/p" () in
  Hunt_unit.check_eq "path" ~expected:"/p" ~got:(path (make base))

let raw_path c = c.req.raw_path
let path_names c = List.map Path.utf_8 (Path.names (path c))
let meth c = match c.meth_override with Some meth -> meth | None -> c.req.meth
let host c = c.req.host
let%test_unit "conn host" =
  let c = make (Http.make_request ~meth:Http.GET ~path:"/" ~host:"example.com" ~scheme:"https"
                  ~remote_ip:(Some "1.2.3.4") ()) in
  Hunt_unit.check_eq "conn host" ~expected:"example.com" ~got:(host c)

let scheme c = match c.scheme_override with Some scheme -> scheme | None -> c.req.scheme
let%test_unit "conn scheme" =
  let c = make (Http.make_request ~meth:Http.GET ~path:"/" ~host:"example.com" ~scheme:"https"
                  ~remote_ip:(Some "1.2.3.4") ()) in
  Hunt_unit.check_eq "conn scheme" ~expected:"https" ~got:(scheme c)

let remote_ip c = match c.ip_override with Some _ as ip -> ip | None -> c.req.remote_ip
let%test "conn remote_ip" =
  let c = make (Http.make_request ~meth:Http.GET ~path:"/" ~host:"example.com" ~scheme:"https"
                  ~remote_ip:(Some "1.2.3.4") ()) in
  remote_ip c = Some "1.2.3.4"

let version c = c.req.version
let%test_unit "version" =
  let base = Http.make_request ~meth:Http.GET ~path:"/p" ~version:"HTTP/1.1" () in
  Hunt_unit.check_eq "version" ~expected:"HTTP/1.1" ~got:(version (make base))

let started_at c = c.started_at
let elapsed_us c = Access.elapsed_us ~start:c.started_at
let req_header c name = Headers.get c.req.headers name
let%fixture req_ ?(meth = Http.GET) path = Http.make_request ~meth ~path ()

let%test "req_header ci" =
  let c = make { (req_ "/") with Http.headers = [ ("X-Foo", "bar") ] } in
  req_header c "x-foo" = Some "bar"

let req_headers c name = Headers.get_all c.req.headers name
let%test "req_headers (all values)" =
  let base = Http.make_request ~meth:Http.GET ~path:"/p"
               ~headers:[ ("X-M", "a"); ("X-M", "b") ] () in
  req_headers (make base) "x-m" = [ "a"; "b" ]

let bearer c =
  match req_header c "authorization" with
  | Some said when String.length said >= 7 && Headers.ci_equal (String.sub said 0 7) "bearer " -> Some (String.trim (String.sub said 7 (String.length said - 7)))
  | _ -> None

(* of several proxies in a row each adds its own, and the first says how the client came *)
let over_https c =
  let first said = String.lowercase_ascii (String.trim (List.hd (String.split_on_char ',' said))) in
  scheme c = "https" || Option.map first (req_header c "x-forwarded-proto") = Some "https"

let%test "who came over https: the connection says so or a proxy, and a header takes nothing away" =
  let came scheme said = over_https (make (Http.make_request ~meth:Http.GET ~path:"/" ~scheme ~headers:(match said with "" -> [] | said -> [ ("X-Forwarded-Proto", said) ]) ())) in
  List.for_all (came "https") [ ""; "http"; "nonsense" ]
  && List.for_all (came "http") [ "https"; "HTTPS"; " https , http" ]
  && not (List.exists (came "http") [ ""; "http"; "http, https"; ","; "wss" ])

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

let%test "query_params (list)" =
  let base = Http.make_request ~meth:Http.GET ~path:"/p" ~query_string:"a=1" () in
  query_params (make base) = [ ("a", "1") ]

let query c name = List.assoc_opt name (query_params c)
let%test "conn query decoded" =
  let c = make (Http.make_request ~meth:Http.GET ~path:"/s" ~query_string:"q=a+b&n=2" ()) in
  query c "q" = Some "a b"

let%test "conn query other" =
  let c = make (Http.make_request ~meth:Http.GET ~path:"/s" ~query_string:"q=a+b&n=2" ()) in
  query c "n" = Some "2"

let%test "conn query missing" =
  let c = make (Http.make_request ~meth:Http.GET ~path:"/s" ~query_string:"q=a+b&n=2" ()) in
  query c "z" = None

let cookies c =
  match c.cookies with
  | Some cookies -> cookies
  | None ->
    let cookies = Option.fold (req_header c "cookie") ~none:[] ~some:Cookie.parse_header in
    c.cookies <- Some cookies;
    cookies

let%test "cookies (list)" =
  let base = Http.make_request ~meth:Http.GET ~path:"/p"
               ~headers:[ ("Cookie", "c=1") ] () in
  cookies (make base) = [ ("c", "1") ]

let cookie c name = List.assoc_opt name (cookies c)
let%test "conn cookie read" =
  let c = make { (req_ "/") with Http.headers = [ ("Cookie", "sid=abc; theme=dark") ] } in
  cookie c "sid" = Some "abc"

let%test "conn cookie other" =
  let c = make { (req_ "/") with Http.headers = [ ("Cookie", "sid=abc; theme=dark") ] } in
  cookie c "theme" = Some "dark"

let%test "conn cookie missing" =
  let c = make { (req_ "/") with Http.headers = [ ("Cookie", "sid=abc; theme=dark") ] } in
  cookie c "nope" = None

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
let%test "body_params (list)" =
  let c = make (Http.make_request ~meth:Http.POST ~path:"/"
                  ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body:"k=v" ()) in
  body_params c = [ ("k", "v") ]

let body_param c name = List.assoc_opt name (body_params c)
let%test "body_param decoded" =
  let c = make (Http.make_request ~meth:Http.POST ~path:"/"
                  ~headers:[ ("content-type", "application/x-www-form-urlencoded") ]
                  ~body:"a=1&b=hello+world" ()) in
  body_param c "b" = Some "hello world"

let files c = snd (form c)
let%test "files (list, none)" =
  let c = make (Http.make_request ~meth:Http.POST ~path:"/"
                  ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body:"k=v" ()) in
  files c = []

let file c name = List.find_opt (fun (part : Multipart.part) -> part.name = name) (files c)
let%test "what comes in is a text, or it becomes one" =
  let conn content_type body = make (Http.make_request ~meth:Http.POST ~path:"/" ~query_string:"q=%FF" ~headers:[ ("content-type", content_type) ] ~body ()) in
  let upload =
    conn "multipart/form-data; boundary=B"
      "--B\r\nContent-Disposition: form-data; name=\"t\"\r\n\r\na\xff\r\n--B\r\nContent-Disposition: form-data; name=\"f\"; filename=\"\xe4.txt\"\r\n\r\n\xff\x00\r\n--B--\r\n"
  in
  query upload "q" = Some "\u{FFFD}"
  && body_param (conn "application/x-www-form-urlencoded" "t=a%FF&u=gr%C3%BCn") "t" = Some "a\u{FFFD}"
  && body_param upload "t" = Some "a\u{FFFD}"
  && match file upload "f" with Some f -> f.filename = Some "\u{FFFD}.txt" && f.data = "\xff\x00" | None -> false

let%test_unit "uploaded file" =
  let mp =
    "--B\r\nContent-Disposition: form-data; name=\"f\"; filename=\"x.txt\"\r\n\
     Content-Type: text/plain\r\n\r\nDATA\r\n--B--\r\n"
  in
  let c = make (Http.make_request ~meth:Http.POST ~path:"/"
                  ~headers:[ ("content-type", "multipart/form-data; boundary=B") ] ~body:mp ()) in
  match file c "f" with
  | Some p ->
    Hunt_unit.check "uploaded filename" (p.Multipart.filename = Some "x.txt");
    Hunt_unit.check_eq "uploaded data" ~expected:"DATA" ~got:p.Multipart.data
  | None -> Hunt_unit.check "uploaded file present" false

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
let%test "set_path_params + path_params" =
  let c = set_path_params (make (req_ "/")) [ ("id", "7") ] in
  path_params c = [ ("id", "7") ]

let path_param c name = List.assoc_opt name c.path_params

let segment c name =
  match path_param c name with
  | Some value -> value
  | None ->
    let there = match c.path_params with [] -> "none" | several -> String.concat ", " (List.map (fun (name, _) -> ":" ^ name) several) in
    invalid_arg (Printf.sprintf "Conn.segment: the matched route has no :%s (it has %s)" name there)

let%test "segment: the matched route's own value; a name it lacks is a typo, named as such" =
  let c = set_path_params (make (req_ "/")) [ ("slug", "dune-loop") ] in
  segment c "slug" = "dune-loop"
  && (match segment c "id" with _ -> false | exception Invalid_argument m -> m = "Conn.segment: the matched route has no :id (it has :slug)")

let param c name =
  match path_param c name with
  | Some _ as value -> value
  | None -> ( match query c name with Some _ as value -> value | None -> body_param c name)

let%test "param falls back to the body" =
  let c = make (Http.make_request ~meth:Http.POST ~path:"/"
                  ~headers:[ ("content-type", "application/x-www-form-urlencoded") ]
                  ~body:"a=1&b=hello+world" ()) in
  param c "a" = Some "1"

let%test "param prefers the query string" =
  let c = make (Http.make_request ~meth:Http.POST ~path:"/" ~query_string:"a=q"
                  ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body:"a=b" ()) in
  param c "a" = Some "q"

(* what paws tell each other *)

let assign c key value = c.assigns <- Assigns.set c.assigns key value; c
let get c key = Assigns.get c.assigns key
let%test "conn assign/get" =
  let k : int Assigns.key = Assigns.key "k" in
  let c = assign (make (req_ "/")) k 5 in
  get c k = Some 5

let get_exn c key = Assigns.get_exn c.assigns key
let%test "get_exn returns the value" =
  let k : int Assigns.key = Assigns.key "n" in
  get_exn (assign (make (req_ "/")) k 9) k = 9

let%test "get_exn raises on a missing key" =
  let k : int Assigns.key = Assigns.key "n" in
  try ignore (get_exn (make (req_ "/")) k); false with Invalid_argument _ -> true

let override_method c meth = c.meth_override <- Some meth; c
let%test "override_method changes the effective method" =
  let c = override_method (make (req_ "/")) Http.DELETE in
  meth c = Http.DELETE

let override_path c path = c.path_override <- Some path; c
let%test "override_path changes what the path says, and not what the client wrote" =
  let c = override_path (make (req_ "/dachse")) "/badgers" in
  path c = "/badgers" && raw_path c = "/dachse" && path_names c = [ "badgers" ]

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
  set_header c "location" (Path.address location)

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
let on_error c = c.on_error
let%test "fresh not answered" =
  not (answered (make (req_ "/x")))

let%test "text answers" =
  answered (text (make (req_ "/x")) "hi")

let%test "explicit halt answers" =
  answered (halt (make (req_ "/z")))

let%test "set_cookie does not answer" =
  not (answered (set_cookie (make (req_ "/")) "sid" "xyz"))

let%test "set_header does not answer" =
  not (answered (set_header (make (req_ "/")) "X-A" "1"))

let%test "answered after json" =
  answered (json (set_header (make (req_ "/")) "X-A" "1") "{}")

let%test "status answers" =
  answered (set_status 204 (make (req_ "/")))

let%test "halt answers" =
  answered (halt (make (req_ "/")))

let resp_skeleton c = { Http.status = c.status; headers = c.resp_headers; body = "" }
let%test "resp_skeleton keeps headers, empties the body" =
  let c = set_header (make (req_ "/")) "X-S" "1" in
  let sk = resp_skeleton c in
  sk.Http.body = "" && List.mem ("X-S", "1") sk.Http.headers

let%test "send_file ~download adds an attachment Content-Disposition" =
  let c = send_file (make (req_ "/")) ~download:"report.csv" ~path:"/tmp/x.csv" () in
  match Headers.get (resp_skeleton c).Http.headers "content-disposition" with Some v -> Hunt_unit.contains v {|filename="report.csv"|} | None -> false

let resp c = if c.state = Answered then Some { Http.status = c.status; headers = c.resp_headers; body = c.resp_body } else None
let%fixture contains hay sub =
  let n = String.length hay and m = String.length sub in
  let rec go i = i + m <= n && (String.sub hay i m = sub || go (i + 1)) in
  m = 0 || go 0

let%test_unit "text body" =
  let c = text (make (req_ "/x")) "hi" in
  Hunt_unit.check_eq "text body"
    ~expected:"hi" ~got:(match resp c with Some r -> r.Http.body | None -> "")

let%test "json status" =
  let c = json ~status:201 (make (req_ "/y")) "{}" in
  (match resp c with Some r -> r.Http.status | None -> 0) = 201

let%test "one Set-Cookie emitted" =
  let c = json (set_cookie (make (req_ "/")) "sid" "xyz") "{}" in
  let setcs = match resp c with
    | Some r -> Headers.get_all r.Http.headers "set-cookie"
    | None -> []
  in
  List.length setcs = 1

let%test "Set-Cookie carries the value" =
  let c = json (set_cookie (make (req_ "/")) "sid" "xyz") "{}" in
  let setcs = match resp c with
    | Some r -> Headers.get_all r.Http.headers "set-cookie"
    | None -> []
  in
  match setcs with [ s ] -> contains s "sid=xyz" | _ -> false

let%test "pre-set header preserved through the answer" =
  let c = json (set_header (make (req_ "/")) "X-A" "1") "{}" in
  let hdrs = match resp c with Some r -> r.Http.headers | None -> [] in
  List.mem ("X-A", "1") hdrs

let%test "answer's content-type merged in too" =
  let c = json (set_header (make (req_ "/")) "X-A" "1") "{}" in
  let hdrs = match resp c with Some r -> r.Http.headers | None -> [] in
  List.exists (fun (k, _) -> String.lowercase_ascii k = "content-type") hdrs

let%test "before_send FIFO order" =
  let order = ref [] in
  let c = make (req_ "/") in
  let c = before_send c (fun r -> order := "a" :: !order; r) in
  let c = before_send c (fun r -> order := "b" :: !order; r) in
  let c = text c "x" in
  let _ = apply_before_send c (Option.value (resp c) ~default:(Http.text "")) in
  List.rev !order = [ "a"; "b" ]

let%test "a ~last hook sees the response after every ordinary one, even those registered later" =
  let order = ref [] in
  let c = make (req_ "/") in
  let c = before_send ~last:true c (fun r -> order := "last" :: !order; r) in
  let c = before_send c (fun r -> order := "a" :: !order; r) in
  let c = before_send c (fun r -> order := "b" :: !order; r) in
  let c = text c "x" in
  let _ = apply_before_send c (Option.value (resp c) ~default:(Http.text "")) in
  List.rev !order = [ "a"; "b"; "last" ]

let%test "a redirect has letters that every client can read" =
  match resp (redirect (make (Http.make_request ~meth:GET ~path:"/" ())) "/tags/gr\195\188n") with
  | Some { headers; _ } -> Headers.get headers "location" = Some "/tags/gr%C3%BCn"
  | None -> false

let%test "a redirect after a POST is 303 See Other, after a GET 302; an explicit status wins" =
  let r meth = Option.get (resp (redirect (make (Http.make_request ~meth ~path:"/" ())) "/next")) in
  (r Http.POST).Http.status = 303 && (r Http.DELETE).Http.status = 303 && (r Http.GET).Http.status = 302
  && (Option.get (resp (redirect ~status:301 (make (Http.make_request ~meth:Http.POST ~path:"/" ())) "/x"))).Http.status = 301

let%test "status code" =
  let c = set_status 204 (make (req_ "/")) in
  (match resp c with Some r -> r.Http.status | None -> 0) = 204

let%test_unit "an answer has the status that was set before it, unless it names one itself" =
  let sent what expected build = Hunt_unit.check_eq what ~expected:(string_of_int expected) ~got:(string_of_int (Option.get (resp (build (make (req_ "/"))))).status) in
  sent "a text" 200 (fun c -> text c "hi");
  sent "a created one" 201 (fun c -> json (set_status 201 c) "{}");
  sent "its own" 202 (fun c -> json ~status:202 (set_status 201 c) "{}");
  sent "a page" 404 (fun c -> html (set_status 404 c) "<h1>lost</h1>");
  sent "a download" 206 (fun c -> download (set_status 206 c) ~filename:"a.csv" "a,b");
  sent "a redirect for good" 301 (fun c -> redirect (set_status 301 c) "/new");
  sent "a redirect is one" 302 (fun c -> redirect (set_status 200 c) "/new")

let%test "halt has no response" =
  resp (halt (make (req_ "/"))) = None

let%test "header added post-answer is present" =
  let c = set_header (text (make (req_ "/")) "body") "X-Late" "y" in
  match resp c with Some r -> List.mem ("X-Late", "y") r.Http.headers | None -> false

let%test "exactly one content-type after answer" =
  let c = json (set_header (make (req_ "/")) "content-type" "text/plain") "{}" in
  let cts = match resp c with
    | Some r -> List.filter (fun (k, _) -> String.lowercase_ascii k = "content-type") r.Http.headers
    | None -> []
  in
  List.length cts = 1

let%test "the answerer's content-type wins" =
  let c = json (set_header (make (req_ "/")) "content-type" "text/plain") "{}" in
  let cts = match resp c with
    | Some r -> List.filter (fun (k, _) -> String.lowercase_ascii k = "content-type") r.Http.headers
    | None -> []
  in
  List.assoc_opt "content-type" cts = Some "application/json"

let%test "respond sets status + body" =
  let c = respond (make (req_ "/")) (Http.text ~status:418 "teapot") in
  (match resp c with Some r -> (r.Http.status, r.Http.body) | None -> (0, "")) = (418, "teapot")

let%test "redirect: 301 + Location + answered" =
  let c = redirect ~status:301 (make (req_ "/")) "/new" in
  answered c
  && (match resp c with Some r -> r.Http.status = 301 && List.mem ("location", "/new") r.Http.headers | None -> false)

let%test "delete_cookie expires the cookie (Max-Age=0)" =
  let c = text (delete_cookie (make (req_ "/")) "sid") "x" in
  match resp c with
  | Some r ->
    (match Headers.get_all r.Http.headers "set-cookie" with
     | [ s ] -> contains s "Max-Age=0"
     | _ -> false)
  | None -> false

let%test "download answers with the body + attachment header + MIME content-type" =
  let r = Option.get (resp (download (make (req_ "/")) ~filename:"export.csv" "a,b\n1,2\n")) in
  r.Http.body = "a,b\n1,2\n" && (match Headers.get r.Http.headers "content-type" with Some ct -> Hunt_unit.contains ct "text/csv" | None -> false) && (match Headers.get r.Http.headers "content-disposition" with Some v -> Hunt_unit.contains v {|filename="export.csv"|} | None -> false)

let%test "download sanitizes a quote in the filename (no header injection) + unicode filename*" =
  let r = Option.get (resp (download (make (req_ "/")) ~filename:"a\"b.txt" "x")) in
  match Headers.get r.Http.headers "content-disposition" with
  | Some v -> (not (Hunt_unit.contains v "\"a\"b.txt\"")) && Hunt_unit.contains v "filename*=UTF-8''"
  | None -> false

let%test "download strips a path to its basename" =
  let r = Option.get (resp (download (make (req_ "/")) ~filename:"/etc/passwd" "x")) in
  match Headers.get r.Http.headers "content-disposition" with Some v -> Hunt_unit.contains v {|filename="passwd"|} && not (Hunt_unit.contains v "/etc/") | None -> false

let resp_headers c = c.resp_headers
let stream c = c.stream
let%test "send_file sets a File stream + answers" =
  let c = send_file (make (req_ "/")) ~path:"/tmp/x.txt" () in
  answered c && (match stream c with Some (File (p, _)) -> p = "/tmp/x.txt" | _ -> false)

let%test_unit "send_chunked content-type" =
  let c = send_chunked (make (req_ "/")) ~content_type:"text/event-stream" (fun emit -> emit "a"; emit "b") in
  match stream c with
  | Some (Chunked (ct, _produce)) ->
    Hunt_unit.check_eq "send_chunked content-type" ~expected:"text/event-stream" ~got:ct
  | _ -> Hunt_unit.check "send_chunked sets a Chunked stream" false

let%test "send_chunked producer emits in order" =
  let c = send_chunked (make (req_ "/")) ~content_type:"text/event-stream" (fun emit -> emit "a"; emit "b") in
  let got = ref [] in
  (match stream c with
   | Some (Chunked (_ct, produce)) -> produce (fun s -> got := s :: !got)
   | _ -> ());
  List.rev !got = [ "a"; "b" ]

let websocket c = c.upgrade
let%test "upgrade: handler set, answered, no buffered resp" =
  let c = upgrade (make (req_ "/")) (fun _ -> ()) in
  websocket c <> None && answered c && resp c = None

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

let%test "pp renders method and path compactly (the REPL printer)" =
  Format.asprintf "%a" pp (make (req_ ~meth:Http.POST "/users")) = "<conn POST /users>"
