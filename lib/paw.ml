(* The public surface: what stands here is what a program can use. *)

type t = Pipeline.t

let seq = Pipeline.seq
let pass = Pipeline.pass

(* is a request at one of these paths, or below it? *)
let at prefixes =
  let prefixes = List.map Path.plain prefixes in
  fun c -> List.exists (fun above -> Path.covers above (Conn.path c)) prefixes

let under prefixes = let is_there = at prefixes in fun paw c -> if is_there c then paw c else c
let except prefixes = let is_there = at prefixes in fun paw c -> if is_there c then c else paw c

let run = Pipeline.run
let run_conn = Pipeline.run_conn
let fallthrough = Pipeline.fallthrough

module Route = struct
  let on = Pipeline.on
  let get = Pipeline.get
  let post = Pipeline.post
  let put = Pipeline.put
  let delete = Pipeline.delete
  let patch = Pipeline.patch
end

let tell_where listening =
  (* a program that is started from the build directory on a server listens for nobody else, and says why *)
  let guessed = Setting.is_dev () && Setting.get "ENV" = None in
  Setting.tell "%s%s" (Places.in_words listening) (if guessed then Printf.sprintf ". This is development; %s=production is for everybody" (Setting.name "ENV") else "")

(* Builds the router of the hosts and runs the server, with an event loop of its own. What cannot work ends it before it listens: two
   handlers for one route, a port that somebody else has, a setting that nobody can understand. For an event loop or a router that is
   there already, there are Host_router.build and Server.run. *)
let serve ?tls ?acme ?on_error ?(on_listen = tell_where) endpoints =
  let refuse why = Setting.tell "%s" why; exit 1 in
  (match List.concat_map Endpoint.conflicts endpoints with [] -> () | several -> refuse (String.concat "\n" several));
  match Host_router.build (List.map (fun e -> (Endpoint.name e, Endpoint.hosts e, e)) endpoints) with
  | Error several -> refuse (Host_router.describe_errors several)
  | Ok router -> (
    Server.main @@ fun env ->
    match Https.choose ~dev:(Setting.is_dev ()) ~net:(Eio.Stdenv.net env) ~clock:(Eio.Stdenv.clock env) ?tls ?acme endpoints with
    | Error why -> refuse why
    | Ok https -> (
      match Server.run ?https ?on_error ~on_listen ~env router with
      | Ok () -> ()
      | Error (`Port_in_use port) -> refuse (Printf.sprintf "port %d is already in use" port)
      | Error (`Bad_plan why) -> refuse why))

let env = Server.env
let json_errors = Request_error.as_json

(* reading takes the connection first, and writing takes it last, so that answers are piped *)
let param = Conn.param
let segment = Conn.segment
let bearer = Conn.bearer
let query = Conn.query
let cookie = Conn.cookie
let header = Conn.req_header
let body_param = Conn.body_param
let file = Conn.file
let files = Conn.files
let body = Conn.body

let set_status = Conn.set_status
let set_header k v c = Conn.set_header c k v

let set_cookie ?path ?domain ?max_age ?expires ?secure ?http_only ?same_site name value c =
  Conn.set_cookie c ?path ?domain ?max_age ?expires ?secure ?http_only ?same_site name value

let delete_cookie ?path ?domain name c = Conn.delete_cookie c ?path ?domain name
let respond resp c = Conn.respond c resp
let html ?status ?headers body c = Conn.html ?status ?headers c body
let json ?status ?headers body c = Conn.json ?status ?headers c body
let text ?status ?headers body c = Conn.text ?status ?headers c body
let send ?status ?headers ~content_type body c = Conn.send ?status ?headers ~content_type c body

let redirect ?status url c = Conn.redirect ?status c url
let send_file ?content_type ?download ~path c = Conn.send_file c ?content_type ?download ~path ()
let download ?content_type ~filename body c = Conn.download c ?content_type ~filename body

let sse (producer : push:(?event:string -> ?id:string -> ?retry:int -> string -> unit) -> unit) c =
  Sse.stream c (fun ~push -> producer ~push:(fun ?event ?id ?retry data -> push (Sse.data ?event ?id ?retry data)))

let endpoint ?(name = "app") ?(hosts = [ "*" ]) () = Endpoint.make ~name ~hosts ()

let use = Endpoint.use
let use_matched = Endpoint.use_matched
let prepend = Endpoint.prepend
let pipe = Endpoint.pipe
let pipe_matched = Endpoint.pipe_matched
let get = Endpoint.get
let post = Endpoint.post
let put = Endpoint.put
let delete = Endpoint.delete
let patch = Endpoint.patch
let describe = Endpoint.describe
let max_body = Endpoint.max_body
let read_paths = Endpoint.read_paths
let on_error = Endpoint.on_error
let form = Endpoint.form
let app = Endpoint.app

module Conn = Conn
module Assigns = Assigns
module Http = Http
let%test "under: a prefix covers itself and below, on segment boundaries only" =
  let covers above path = at [ above ] (Conn.make (Http.make_request ~meth:Http.GET ~path ())) in
  covers "/admin" "/admin" && covers "/admin" "/admin/x" && covers "/admin/" "/admin/x" && covers "/admin/" "/admin"
  && (not (covers "/admin" "/administrator")) && (not (covers "/admin" "/")) && covers "/" "/anything" && covers "" "/anything"

let%test "except: everything but the named prefixes" =
  let hits = ref 0 in
  let tag : t = fun c -> incr hits; c in
  let ran path =
    let before = !hits in
    ignore (except [ "/login"; "/invite" ] tag (Conn.make (Http.make_request ~meth:Http.GET ~path ())));
    !hits > before
  in
  ran "/" && ran "/dens/7" && ran "/invitee" && (not (ran "/login")) && not (ran "/invite/abc")

let%test "send: the one content type it names, the headers beside it" =
  let c = send ~content_type:"application/rss+xml" ~headers:[ ("cache-control", "max-age=60") ] "<rss/>"
      (Conn.make (Http.make_request ~meth:Http.GET ~path:"/feed.xml" ())) in
  match Conn.resp c with
  | Some r ->
    List.filter (fun (k, _) -> String.lowercase_ascii k = "content-type") r.Http.headers = [ ("content-type", "application/rss+xml") ]
    && List.mem ("cache-control", "max-age=60") r.Http.headers && r.Http.body = "<rss/>" && r.Http.status = 200
  | None -> false

module Headers = Headers
module Cookie = Cookie
module Mime = Mime
module Multipart = Multipart
module Csv = Csv
module Http_date = Http_date
module Http_semantics = Http_semantics
module Ws_channel = Ws_channel
module Body = Body
module Request_error = Request_error
module Places = Places
module Server = Server
module Listener = Listener
module Endpoint = Endpoint
module Host_router = Host_router
module Host_pattern = Host_pattern
module Url = Url
module Path = Path
module Pattern = Pattern
module Sitemap = Sitemap
module Session = Session
module Secret = Secret
module Token = Token
module Same_origin = Same_origin
module Origin = Origin
module Csrf = Csrf
module Cors = Cors
module Security_headers = Security_headers
module Force_https = Force_https
module Basic_auth = Basic_auth
module Bearer_auth = Bearer_auth
module Webhook = Webhook
module Rate_limit = Rate_limit
module Body_limit = Body_limit
module Access = Access
module Logger = Logger
module Request_id = Request_id
module Metrics = Metrics
module Response_time = Response_time
module Method_override = Method_override
module Normalize_path = Normalize_path
module Trusted_proxy = Trusted_proxy
module Accepts = Accepts
module Ip_filter = Ip_filter
module Ip = Ip
module Static = Static
module Cache_control = Cache_control
module Set_header = Set_header
module Status_pages = Status_pages
module Health = Health
module Sse = Sse
module Websocket = Websocket
module Tls_termination = Tls_termination
module Https = Https
module Cert_store = Cert_store
module Acme = Acme
module Dial = Dial
module Client = Client
module Setting = Setting

module Parts = struct
  module Http_parse = Http_parse
  module Hpack = Hpack
  module Request_head = Request_head
  module Patience = Patience
  module Responder = Responder
  module Gzip = Gzip
  module Port_plan = Port_plan
  module Ws = Ws
  module Sni = Sni
  module Acme_client = Acme_client
end

let%test_unit "a name in a path is what it means to whoever serves it" =
  let app =
    endpoint ~name:"app" ()
    |> use (under [ "/files/private" ] (fun c -> Conn.text ~status:403 c "no"))
    |> get "/tags/:tag" (fun c -> Conn.text c (Conn.segment c "tag"))
    |> get "/files/*rest" (fun c -> Conn.text c (Conn.segment c "rest"))
    |> use (Route.get "/paw/:tag" (fun c -> Conn.text c (Conn.segment c "tag")))
    |> get "/names/*" (fun c -> Conn.text c (String.concat "|" (Conn.path_names c)))
  in
  let says path expected = Hunt_unit.check_eq path ~show:Fun.id ~expected ~got:((run (Endpoint.handler app) (Http.make_request ~meth:GET ~path ())).body) in
  says "/tags/gr%C3%BCn" "gr\195\188n";
  says "/tags/AC%2FDC" "AC/DC";
  says "/paw/AC%2FDC" "AC/DC";
  says "/names/AC%2FDC/%C3%BC" "names|AC/DC|\195\188";
  says "/files/private/x" "no";
  (* it is not below the guarded path, and does not look so either *)
  says "/files/private%2Fx" "private%2Fx"
