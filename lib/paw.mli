(** A fast web server for OCaml 5 on Eio, and all that belongs to it: HTTP/1.1, HTTP/2, websockets, routes, sessions, automatic HTTPS, and a client.

    {[
      let app =
        Paw.endpoint ()
        |> Paw.use (Paw.Logger.make ())
        |> Paw.get "/" (Paw.html "<h1>Hello</h1>")
        |> Paw.get "/users/:id" (fun c -> Paw.text ("This is user " ^ Paw.segment c "id") c)

      let () = Paw.serve [ app ]
    ]}

    There is one thing to know: a {b paw} is a function from a connection to a connection. It answers the request, or it passes the
    connection on. A handler, a guard, the files of a folder, a log and a websocket are all paws, so all of them go together. The first
    one that answers is the last one that is asked. *)

type t = Conn.t -> Conn.t

(** {1 The server} *)

(** Serves these endpoints until the process is told to stop (SIGTERM or SIGINT), and lets the requests that have begun come to their end.
    It speaks HTTP/1.1, HTTP/2 and websockets, compresses responses for whoever takes gzip, and uses all cores.

    In development it is there for this machine only, at port 4000, where the host of a request counts as in production. Behind that
    each endpoint has a port of its own, which needs no host. In production
    ([PAW_ENV=production]) it listens at every address, at the port in [PAW_PORT] or [PORT], or else at 80. With a certificate that is 443,
    and whoever comes to port 80 is sent on.

    What is wrong with the endpoints, such as the same route twice, or with the port, is told on stderr, and the process ends.
    {!Server.run} is for a program that has more to say, or an event loop of its own.
    @param tls a certificate that you have, or several, of which each visitor gets the one for the name that is asked for
    @param acme orders certificates of Let's Encrypt for the hosts of the endpoints, and renews them
    @param on_error the answers to what goes wrong: {!Request_error.as_text} without it, and {!json_errors} for an API
    @param on_listen gets the addresses, which are told on stderr otherwise *)
val serve :
  ?tls:Tls_termination.t ->
  ?acme:Acme.config ->
  ?on_error:(Request_error.t -> Http.response) ->
  ?on_listen:(Places.listening -> unit) ->
  Endpoint.t list ->
  unit

(** What Eio has for a program, the network, files and a clock, from when the server runs. So a handler gets to them:

    {[
      let app =
        Paw.endpoint ()
        |> Paw.get "/rates" (fun c -> Paw.json (Paw.Client.request ~net:(Paw.env ())#net "https://rates.example.com/v1/eur").body c)
    ]} *)
val env : unit -> Eio_unix.Stdenv.base

(** [{"error":"Not Found","status":404}] and the like. *)
val json_errors : Request_error.t -> Http.response

(** {1 An endpoint}

    An app begins with {!endpoint}, and all else is added to it with [|>]. *)

(** Nothing yet.
    @param name for the log, and for {!Url}
    @param hosts which it answers for: ["example.com"], ["*.example.com"], or all of them (["*"]), as it is without this *)
val endpoint : ?name:string -> ?hosts:string list -> unit -> Endpoint.t

(** {2 Routes}

    [:name] stands for one part of the path, and [*rest] at the end for all that follow; {!segment} has what they stand for. How many routes
    there are makes no difference to a request. A path that is there for other methods only is a 405.
    @param doc what it is for, see {!describe}
    @param body how large a body it takes, and whether the handler gets it whole or reads it while it comes in: {!Body.policy} *)

(** Adds a route for GET: its path, and the handler. *)
val get : ?doc:string -> string -> t -> Endpoint.t -> Endpoint.t

(** Adds a route for POST, and so do the others for their methods. *)
val post : ?doc:string -> ?body:Body.policy -> string -> t -> Endpoint.t -> Endpoint.t

(** A route for PUT. *)
val put : ?doc:string -> ?body:Body.policy -> string -> t -> Endpoint.t -> Endpoint.t

(** A route for DELETE. *)
val delete : ?doc:string -> ?body:Body.policy -> string -> t -> Endpoint.t -> Endpoint.t

(** A route for PATCH. *)
val patch : ?doc:string -> ?body:Body.policy -> string -> t -> Endpoint.t -> Endpoint.t

(** GET and POST in one: a form, and what is done with it. *)
val form : ?body:Body.policy -> string -> t -> Endpoint.t -> Endpoint.t

(** A route that tells of all routes, so that what is said of an API is always what it has.

    {[
      Paw.endpoint ()
      |> Paw.post "/orders" ~doc:"a new order" create
      |> Paw.describe "/" (fun routes ->
             Paw.text (String.concat "\n" (List.map (fun (r : Paw.Endpoint.route_info) -> r.path ^ ": " ^ r.doc) routes)))
    ]} *)
val describe : ?doc:string -> string -> (Endpoint.route_info list -> t) -> Endpoint.t -> Endpoint.t

(** The pages of something that has routes of its own, below [at]. It gets the path, with [?query] if there is one, and says [None] if that
    is none of its pages. The page is rendered when all who guard the endpoint have let the request in.

    {[ Paw.endpoint () |> Paw.app (function "/" -> Some (fun () -> `Html (200, "<h1>Hello</h1>")) | _ -> None) ]} *)
val app : ?at:string -> (string -> Endpoint.page option) -> Endpoint.t -> Endpoint.t

(** How many bytes a body has at most, for all routes that say nothing about it themselves. Without it that is 8 MB. *)
val max_body : int -> Endpoint.t -> Endpoint.t

(** How the paths of requests are read, before any paw or route sees one, see {!Endpoint.read_paths}. *)
val read_paths : (string -> string) -> Endpoint.t -> Endpoint.t

(** Its own answers to what goes wrong: an address that there is not, a handler that raises, a body that is too large. They come before the
    [~on_error] of {!serve}, and know the connection.

    {[ Paw.endpoint ~name:"api" () |> Paw.on_error (fun _ what -> Paw.json_errors what) ]} *)
val on_error : (Conn.t -> Request_error.t -> Http.response) -> Endpoint.t -> Endpoint.t

(** {2 Paws for all routes} *)

(** Adds middleware: a paw that is asked for every request, before the routes. Several are asked in the order in which they are added. *)
val use : t -> Endpoint.t -> Endpoint.t

(** Asked when a route has matched, before its handler: the place for who may do what. What is not there stays a 404, and nobody is asked
    for a password for it.

    {[ Paw.endpoint () |> Paw.get "/" home |> Paw.use_matched (Paw.Basic_auth.make ~username:"admin" ~password:secret ()) ]} *)
val use_matched : t -> Endpoint.t -> Endpoint.t

(** {!use}, before all that were added so far. *)
val prepend : t -> Endpoint.t -> Endpoint.t

(** {!use} for several. *)
val pipe : t list -> Endpoint.t -> Endpoint.t

(** {!use_matched} for several. *)
val pipe_matched : t list -> Endpoint.t -> Endpoint.t

(** {1 What a request says}

    More of it is in {!Conn}. *)

(** What [:name] in the route stands for. A name that the route does not have is a mistake in the program, and raises [Invalid_argument]. *)
val segment : Conn.t -> string -> string

(** A value of this name, from the route, or else from the query, or else from the form. *)
val param : Conn.t -> string -> string option

(** Reads a value of the query: of [?page=2] it is ["2"] for ["page"]. *)
val query : Conn.t -> string -> string option

(** Reads a field of the form that was sent. *)
val body_param : Conn.t -> string -> string option

(** Reads a header of the request. *)
val header : Conn.t -> string -> string option

(** Reads a cookie of the request. *)
val cookie : Conn.t -> string -> string option

(** The token of [Authorization: Bearer …]. *)
val bearer : Conn.t -> string option

(** The body. It can be read once. *)
val body : Conn.t -> Body.source

(** A file of a form, by the name of its field. {!Conn.each_part} is for those that are too large for the memory. *)
val file : Conn.t -> string -> Multipart.part option

(** All files of a form. *)
val files : Conn.t -> Multipart.part list

(** {1 The answer}

    The connection comes last, so an answer is put together with [|>]:

    {[
      let create c =
        match Paw.body_param c "title" with
        | None -> c |> Paw.text ~status:422 "It needs a title."
        | Some title -> c |> Paw.set_status 201 |> Paw.set_header "Location" ("/tasks/" ^ title) |> Paw.json "{}"
    ]} *)

(** Sends an HTML response: a page. *)
val html : ?status:int -> ?headers:(string * string) list -> string -> t

(** Sends plain text. *)
val text : ?status:int -> ?headers:(string * string) list -> string -> t

(** Sends a JSON response, as a handler of an API does. The text is JSON already: which library makes it is up to you. *)
val json : ?status:int -> ?headers:(string * string) list -> string -> t

(** Sends anything else, with its content type. *)
val send : ?status:int -> ?headers:(string * string) list -> content_type:string -> string -> t

(** Sends the browser to another address. Without [status] it is a 303 after a form, so that the browser goes on with GET, and a 302 after a GET. *)
val redirect : ?status:int -> string -> t

(** Sends a file, streamed as it is read, so that a large one takes no memory. With [download] the browser keeps it under this
    name. The path is one of the program's own: for names that come from a visitor there is {!Static}. *)
val send_file : ?content_type:string -> ?download:string -> path:string -> t

(** Serves something that was made here, or was stored elsewhere, as a download: the browser keeps it as a file of this name. *)
val download : ?content_type:string -> filename:string -> string -> t

(** Sends events as they happen (server-sent events, SSE), for the [EventSource] of a browser: see {!Sse}.

    {[ Paw.get "/news" (Paw.sse (fun ~push -> Seq.iter (fun line -> push ~event:"news" line) (rows_of "news"))) ]} *)
val sse : (push:(?event:string -> ?id:string -> ?retry:int -> string -> unit) -> unit) -> t

(** Sends an answer that is complete already. *)
val respond : Http.response -> t

(** These are for the answer that follows. *)

(** Sets the status code of the response. Alone it is an answer without a body. *)
val set_status : int -> t

(** Adds a header to the response. *)
val set_header : string -> string -> t

(** Sets a cookie. Only the server reads it and other sites do not send it along, unless you say otherwise: see {!Conn.set_cookie}. For what
    the app wants to know of a visitor there is {!Session}. *)
val set_cookie :
  ?path:string ->
  ?domain:string ->
  ?max_age:int ->
  ?expires:float ->
  ?secure:bool ->
  ?http_only:bool ->
  ?same_site:Cookie.same_site ->
  string ->
  string ->
  t

(** Deletes a cookie, with the [path] and [domain] that it was set with. *)
val delete_cookie : ?path:string -> ?domain:string -> string -> t

(** {1 Paws of paws} *)

(** One after the other, until one has answered. *)
val seq : t list -> t

(** Passes everything on. *)
val pass : t

(** Only for these paths and all below them. ["/admin"] is [/admin] and [/admin/users], and not [/administrator]. No way to write a path
    gets past it.

    {[ Paw.use (Paw.under [ "/admin"; "/account" ] (Paw.Session.make ())) ]} *)
val under : string list -> t -> t

(** For all but these. *)
val except : string list -> t -> t

(** From a function that may have an answer. It is asked before anybody knows whether the request may have it, so it changes nothing. *)
val fallthrough : (Http.request -> Http.response option) -> t

(** Routes that are paws by themselves, for whoever offers one to several endpoints: each answers its own method and path, and passes on all
    else. {!use} adds one to an endpoint. *)
module Route : sig
  val on : Http.meth -> string -> t -> t
  val get : string -> t -> t
  val post : string -> t -> t
  val put : string -> t -> t
  val delete : string -> t -> t
  val patch : string -> t -> t
end

(** {2 In a test}

    No server is needed to see what an app answers:

    {[
      let answer = Paw.run (Paw.Endpoint.handler web) (Paw.Http.make_request ~meth:GET ~path:"/users/7" ())
      let () = assert (answer.body = "This is user 7")
    ]} *)

(** The answer of a paw to this request: a 404 if there is none. *)
val run : t -> Http.request -> Http.response

(** The same, with all that the paws have left on the connection. *)
val run_conn : t -> Http.request -> Conn.t

(** {1 The parts} *)

(** {2 Requests and answers} *)

module Conn = Conn
module Assigns = Assigns
module Body = Body
module Multipart = Multipart
module Sse = Sse
module Websocket = Websocket
module Ws_channel = Ws_channel
module Request_error = Request_error

(** {2 Who a visitor is, and what they may do} *)

module Session = Session
module Secret = Secret
module Token = Token
module Same_origin = Same_origin
module Origin = Origin
module Csrf = Csrf
module Basic_auth = Basic_auth
module Bearer_auth = Bearer_auth
module Webhook = Webhook
module Ip_filter = Ip_filter
module Rate_limit = Rate_limit
module Body_limit = Body_limit
module Cors = Cors
module Security_headers = Security_headers
module Force_https = Force_https

(** {2 Files, and what is said of answers} *)

module Static = Static
module Cache_control = Cache_control
module Set_header = Set_header
module Status_pages = Status_pages
module Accepts = Accepts
module Sitemap = Sitemap

(** {2 To see what goes on} *)

module Logger = Logger
module Access = Access
module Metrics = Metrics
module Request_id = Request_id
module Response_time = Response_time
module Health = Health

(** {2 Before the routes} *)

module Trusted_proxy = Trusted_proxy
module Method_override = Method_override
module Normalize_path = Normalize_path

(** {2 The server} *)

module Endpoint = Endpoint
module Server = Server
module Host_router = Host_router
module Host_pattern = Host_pattern
module Places = Places
module Listener = Listener
module Url = Url
module Path = Path
module Pattern = Pattern
module Setting = Setting

(** {2 Certificates} *)

module Tls_termination = Tls_termination
module Acme = Acme
module Cert_store = Cert_store
module Https = Https

(** {2 Other servers} *)

module Client = Client
module Dial = Dial

(** {2 Text and numbers} *)

module Http = Http
module Headers = Headers
module Cookie = Cookie
module Csv = Csv
module Http_date = Http_date
module Http_semantics = Http_semantics
module Ip = Ip
module Mime = Mime

(** {1 What it is made of}

    For benchmarks, for tests, and for whoever builds a server of another kind out of these. An app needs none of them, and they may change
    with any version. *)
module Parts : sig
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
