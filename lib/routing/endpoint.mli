(** An app: the hosts that it is for (a domain, a subdomain, or all), its routes, and the paws around them. {!Paw} has the verbs of this module, too.

    {[
      let admin =
        Endpoint.make ~name:"admin" ~hosts:[ "admin.example.com" ] ()
        |> Endpoint.use (Logger.make ())
        |> Endpoint.get "/" home
        |> Endpoint.use_matched (Basic_auth.make ~username:"admin" ~password:secret ())
    ]}

    There are two places for paws. Those of {!use} are asked for every request. Those of {!use_matched} are asked when a route has matched,
    before its handler: what nobody has a route for stays a 404. *)

type t

(** @param hosts such as ["example.com"] and ["*.example.com"], see {!Host_pattern}. Without them it is for all hosts. *)
val make : name:string -> ?hosts:string list -> unit -> t

(** What it was named. *)
val name : t -> string

(** The hosts that it is for. *)
val hosts : t -> string list

(** {1 Routes} *)

(** What an endpoint says of one of them. *)
type route_info = { meth : Http.meth; path : string; doc : string }

(** [doc] says what a route is for, see {!describe}, and [body] how large a body it takes and whether it reads that while it comes in. *)

(** Adds a route for GET. *)
val get : ?doc:string -> string -> Pipeline.t -> t -> t

(** For POST. *)
val post : ?doc:string -> ?body:Body.policy -> string -> Pipeline.t -> t -> t

(** For PUT. *)
val put : ?doc:string -> ?body:Body.policy -> string -> Pipeline.t -> t -> t

(** For DELETE. *)
val delete : ?doc:string -> ?body:Body.policy -> string -> Pipeline.t -> t -> t

(** For PATCH. *)
val patch : ?doc:string -> ?body:Body.policy -> string -> Pipeline.t -> t -> t

(** GET and POST in one. What it renders can look at the request with {!Conn.current}. *)
val form : ?body:Body.policy -> string -> Pipeline.t -> t -> t

(** A page, with its status. What a browser asks for by itself, [`Json] and [`Text], is kept by nobody. *)
type page = unit -> [ `Html of int * string | `Json of int * string | `Text of int * string ]

(** The pages of something that has routes of its own, below [at]. It gets the path, with [?query] if there is one, and says [None] if that
    is none of its pages. The page is rendered when all who guard the endpoint have let the request in, with it as {!Conn.current}. A page
    that says that there is no such page has a 404. *)
val app : ?at:string -> (string -> page option) -> t -> t

(** How the paths of requests are read, before any paw or route sees one: an old way to write an address, or a second one in another language, becomes the
    one that the routes have. It gets a plain path and gives one. {!Conn.raw_path} stays what the client wrote.
    {[
      let german = function "/ueber-uns" -> "/about" | path -> path
      let site = Endpoint.make ~name:"site" () |> Endpoint.read_paths german |> Endpoint.get "/about" (fun c -> Conn.text c "We are foxes")
    ]} *)
val read_paths : (string -> string) -> t -> t

(** How many bytes a body has at most, for all routes that say nothing about it themselves. Without it that is what the server says. *)
val max_body : int -> t -> t

(** Its own answers to what goes wrong: for its hosts these come before the [~on_error] of the whole server. The connection has what the paws have found
    out until then, so a page for an error knows who is there; one whose body was refused comes before all paws. An address that there is not is then
    in its log, too, with the headers of its paws. If the function fails itself, the server answers. *)
val on_error : (Conn.t -> Request_error.t -> Http.response) -> t -> t

(** All of them, in the order in which they were added. *)
val routes : t -> route_info list

(** A route that tells of all routes, itself among them. *)
val describe : ?doc:string -> string -> (route_info list -> Pipeline.t) -> t -> t

(** {1 Paws for all routes} *)

(** Asked for every request. *)
val use : Pipeline.t -> t -> t

(** {!use} for several. *)
val pipe : Pipeline.t list -> t -> t

(** {!use}, before all that were added so far. *)
val prepend : Pipeline.t -> t -> t

(** Asked when something is there for the path, before that is run, and instead of it if they answer. They know the {!Conn.path_params}, and what
    they {!Conn.assign} is there for the handler. That goes for the routes, {!form}, {!app}, {!Static}, {!Websocket}, and for a paw of your
    own that uses {!Conn.enter}. One that answers without it is looked at afterwards: its answer is kept back, but what it did is done. *)
val use_matched : Pipeline.t -> t -> t

(** {!use_matched} for several. *)
val pipe_matched : Pipeline.t list -> t -> t

(** {1 For the server} *)

(** All of it as one paw. The routes are made into tables here, so this is done once, and not for each request. *)
val handler : t -> Pipeline.t

(** What it says of the body of such a request. Give it the endpoint once, as with {!handler}. *)
val body : t -> Http.meth -> string -> Body.policy option

(** What {!on_error} was given. *)
val errors : t -> (Conn.t -> Request_error.t -> Http.response) option

(** The routes that are there twice, one sentence for each. *)
val conflicts : t -> string list

(** For which methods this path is there. *)
val allowed_methods : t -> path:string -> Http.meth list
