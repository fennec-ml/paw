(** A request on its way through the paws, and what has become of its answer.

    A handler reads from it, and gives it back with an answer. {!Paw} has the functions that nearly every handler needs, with the connection as
    the last argument where they answer. Here it is always the first one.

    {[
      let show c =
        match Hashtbl.find_opt users (Conn.segment c "id") with
        | None -> Conn.text ~status:404 c "nobody has this number"
        | Some name -> Conn.text (Conn.set_header c "Cache-Control" "max-age=60") name
    ]}

    It belongs to the fiber of its request. A function that gives it back has changed it, and not made another one. *)

type t

(** {1 The request} *)

(** The request itself. *)
val req : t -> Http.request

(** The method, or the one that {!Method_override} has found in a form. *)
val meth : t -> Http.meth

(** The path of the address, without the query. It has one form, however a client writes it: no empty names, no ["."] and
    [".."], no slash at the end, nothing escaped that need not be. So [//admin/./users/%35/] is ["/admin/users/5"] here, and
    a rule can compare it as it is; whether it is below another one is what {!Paw.under} asks. *)
val path : t -> string

(** The path as the client wrote it. No rule may go by this one, for there are many ways to write the same path: it is for
    a signature that was made over it. *)
val raw_path : t -> string

(** The names in the path, as they are meant, for whoever reads it without a route: [/tags/AC%2FDC] has
    [["tags"; "AC/DC"]]. *)
val path_names : t -> string list

(** In small letters, and without a port. *)
val host : t -> string

(** ["http"] or ["https"], as the client came to this server, or to the proxy that {!Trusted_proxy} believes. *)
val scheme : t -> string

(** Whether the client came over HTTPS: to this server, or to a proxy in front of it which says so in [X-Forwarded-Proto]. Anybody
    can write that header, so this is for what a client who lies only does to itself: a cookie that is marked [Secure], no redirect
    to where the client is already. For anything else ask {!scheme}, behind {!Trusted_proxy}. *)
val over_https : t -> bool

(** The address of the client, or of the proxy in front of this server, unless {!Trusted_proxy} has found out who is behind it. [None] for
    one that came over a socket that is a file. *)
val remote_ip : t -> string option

(** ["HTTP/1.1"], ["HTTP/1.0"] or ["HTTP/2.0"]. *)
val version : t -> string

(** Reads a header of the request, whether its name is written in large or in small letters. If it is there more than once, the first one. *)
val req_header : t -> string -> string option

(** All headers of this name. *)
val req_headers : t -> string -> string list

(** The token of [Authorization: Bearer …]. *)
val bearer : t -> string option

(** All cookies of the request, by name. *)
val cookies : t -> (string * string) list

(** Reads a cookie of the request. *)
val cookie : t -> string -> string option

(** {2 The route} *)

(** What [:name] or [*name] in the route stands for. A name that the route does not have is a mistake in the program, and raises
    [Invalid_argument].

    It is the text as it is meant: of [/tags/gr%C3%BCn] it is ["gr\195\188n"], and of [/tags/AC%2FDC] it is ["AC/DC"]. A visitor has written it, and it can be
    [../..]: a file is found by what a database says of it, or in a folder with {!Static}. What [*name] stands for has each of its names so, with a
    slash between two of them; one that belongs to a name stays [%2F] there. *)
val segment : t -> string -> string

(** Reads a parameter of the path, as {!segment} does, for whoever does not know the route. *)
val path_param : t -> string -> string option

(** All of them, by name. *)
val path_params : t -> (string * string) list

(** The route that has matched, as it was declared: [/users/:id]. For counting and for a log, where [/users/42] and [/users/43] are one. *)
val route : t -> string option

(** {2 The query}

    What a visitor has written is always a text: U+FFFD stands for bytes that are none, here and in forms. *)

(** Reads a value of the query: of [?page=2] it is ["2"] for ["page"]. *)
val query : t -> string -> string option

(** All of them, in their order. *)
val query_params : t -> (string * string) list

(** As it came, still encoded, and without the question mark. *)
val query_string : t -> string

(** {2 A form, and other bodies} *)

(** Reads a field of the form that was sent. *)
val body_param : t -> string -> string option

(** All of them, in their order. *)
val body_params : t -> (string * string) list

(** A file, by the name of its field, all of it in memory. *)
val file : t -> string -> Multipart.part option

(** All files of the form. *)
val files : t -> Multipart.part list

(** A value of this name, from the route, or else from the query, or else from the form. *)
val param : t -> string -> string option

(** The body, to be read once. For a route with [~body:(`Stream n)] it is still on its way: see {!Body}. *)
val body : t -> Body.source

(** The parts of a form with files, one after the other, while they come in. For a route with [~body:(`Stream n)], which can take files
    of any size with little memory:
    {[
      Paw.post "/albums" ~body:(`Stream (1024 * 1024 * 1024)) (fun c ->
          Conn.each_part c (fun part ->
              if part.filename <> None then
                Eio.Path.with_open_out ~create:(`Exclusive 0o600) Eio.Path.(folder / Token.fresh ()) (fun file -> Eio.Flow.copy part.body file)
              else Hashtbl.replace fields part.name (Body.to_string ~at_most:1000 part.body));
          Paw.text ~status:201 "stored" c)
    ]}
    Raises {!Body.Refused} for what is no such form, or breaks off, and the client gets that as an answer. *)
val each_part : t -> (Multipart.incoming -> unit) -> unit

(** The same connection, whose body may have at most so many bytes: raises {!Body.Refused} with 413 for more, also later when it is read.
    {!Body_limit} is the paw for it. *)
val limit_body : t -> int -> t

(** {1 The answer}

    Once there is one, no other paw is asked. *)

(** Sends plain text.
    @param status without it the one of {!set_status}, or else 200 *)
val text : ?status:int -> ?headers:(string * string) list -> t -> string -> t


(** Sends an HTML response: a page. *)
val html : ?status:int -> ?headers:(string * string) list -> t -> string -> t

(** Sends a JSON response. The text is JSON already. *)
val json : ?status:int -> ?headers:(string * string) list -> t -> string -> t

(** Sends anything else, with its content type. *)
val send : ?status:int -> ?headers:(string * string) list -> content_type:string -> t -> string -> t

(** Sends an answer that is complete already. Its headers are added to those that were set before, but for the content type, of which there is one. *)
val respond : t -> Http.response -> t

(** Sends the browser to another address. Letters that none can have are escaped; a name that may have a slash or a question mark in it goes through
    {!Http.percent_encode} first.
    @param status without it a 303 after a form, so that the browser goes on with GET, and a 302 after a GET *)
val redirect : ?status:int -> t -> string -> t

(** Sends a file, streamed as it is read, so that a large one takes no memory. If there is none it is a 404. So it is for a path
    with [..] in it, and the log says why: no name that a visitor has written may lead out of a folder.
    @param download the name under which the browser keeps it, instead of showing it *)
val send_file : t -> ?content_type:string -> ?download:string -> path:string -> unit -> t

(** Serves something that was made here, or was stored elsewhere, as a download: the browser keeps it as a file of this name. *)
val download : t -> ?content_type:string -> filename:string -> string -> t

(** Streams a response in chunks, which are made while it is sent: the function gets another one, which sends a piece and waits until the
    client takes it. What it raises cuts the answer off, so that the client sees that something is missing, and stands in the log. {!Sse}
    has events.

    {[
      let numbers c = Conn.send_chunked c ~content_type:"text/plain" (fun send -> for n = 1 to 1_000_000 do send (string_of_int n ^ "\n") done)
    ]} *)
val send_chunked : t -> ?content_type:string -> ((string -> unit) -> unit) -> t

(** The request becomes a websocket, and the function gets its channel. For one at a path of its own there is {!Websocket.make}, which
    says what the others are for. *)
val upgrade : t -> ?origins:string list -> ?protocols:string list -> ?max_message:int -> (Ws_channel.t -> unit) -> t

(** No answer, and no other paw is asked: a 404. *)
val halt : t -> t

(** What goes wrong. What the paws around the handler have set up stays, so the answer is logged, counted and has their headers; what the handler had
    prepared for an answer of its own goes. Nobody keeps it, unless it says so itself.
    @param error for the log *)
val fail : ?error:string -> t -> Http.response -> t

(** {2 Before the answer} *)

(** Sets the status code of the response: the answer that follows has it, unless it names one itself. After an answer it takes the
    place of its status, and alone it is an answer without a body.
    {[ let created c body = Conn.json (Conn.set_status 201 c) body ]} *)
val set_status : int -> t -> t

(** Adds a header to the response, whichever it will be. *)
val set_header : t -> string -> string -> t

(** Sets a cookie: the browser keeps it and sends it along from then on. For what the app wants to know of a visitor there
    is {!Session}, whose cookie nobody can change.
    @param path only below this one: ["/"] without it
    @param domain for all hosts below this one
    @param max_age so many seconds, or else until the browser is closed
    @param http_only no script can read it, unless this is [false]
    @param same_site [Lax] without it: pages of others do not send it along with a form *)
val set_cookie :
  t ->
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
val delete_cookie : t -> ?path:string -> ?domain:string -> string -> t

(** Looks at the answer before it is sent, whoever gives it, and may change it: in the order in which they are added. Of an answer that is
    made while it is sent it gets the status and the headers, with an empty body.
    @param last after all others *)
val before_send : ?last:bool -> t -> (Http.response -> Http.response) -> t

(** {1 From paw to paw}

    What one has found out, for those that come later, under a key that knows its type: {!Assigns}. *)

(** Leaves a value for the paws that come later. *)
val assign : t -> 'a Assigns.key -> 'a -> t

(** What an earlier paw has left. *)
val get : t -> 'a Assigns.key -> 'a option

(** For what a paw before this one has surely assigned: raises [Invalid_argument] if it has not. *)
val get_exn : t -> 'a Assigns.key -> 'a

(** {1 A page that is rendered} *)

(** The connection for which a page is rendered at the moment, and [None] where none is: so whatever is deep in the page can look at a
    cookie, the session, or who has signed in. {!Paw.app} and {!Endpoint.form} see to it.
    {[
      Paw.app (fun _ -> Some (fun () ->
          let theme = Option.bind (Conn.current ()) (fun c -> Conn.cookie c "theme") in
          `Html (200, render ~dark:(theme = Some "dark"))))
    ]}
    It is only to be looked at: the answer is what the page gives. *)
val current : unit -> t option

(** For whoever renders in another way. The fibers that the function starts have it, too. *)
val with_current : t -> (unit -> 'a) -> 'a

(** {1 For a paw that answers paths of its own}

    Routes do this themselves. *)

(** This request is ours: whoever guards the endpoint ({!Endpoint.use_matched}) is asked first, and the function runs if they do not answer.
    {[
      let version c = if Conn.path c = "/version" then Conn.enter c (fun c -> Conn.text c "1.4") else c
    ]} *)
val enter : t -> (t -> t) -> t

(** What {!route} says from now on. *)
val set_route : t -> string -> unit

(** What {!path_params} says from now on. *)
val set_path_params : t -> (string * string) list -> t

(** {1 For a paw that corrects the request} *)

(** What {!meth} says from now on. *)
val override_method : t -> Http.meth -> t

(** What {!path} says from now on, a plain one. For all rules of an endpoint there is {!Endpoint.read_paths}. *)
val override_path : t -> string -> t

(** What {!remote_ip} says from now on. *)
val override_remote_ip : t -> string -> t

(** What {!scheme} says from now on. *)
val override_scheme : t -> string -> t

(** {1 For the log} *)

(** When the request was there, in seconds since 1970. All who tell how long something took go by this. *)
val started_at : t -> float

(** How long ago that is, in microseconds. *)
val elapsed_us : t -> int

(** What went wrong, for the line of this request. *)
val set_error : t -> string -> t

(** What {!set_error} was told. *)
val error : t -> string option

(** Calls the function when the answer was sent, with all that is known then. {!Logger} is made of it. The last one that is set is called. *)
val request_access_log : t -> (Access.t -> unit) -> t

(** What {!request_access_log} was given. *)
val access_sink : t -> (Access.t -> unit) option

(** {1 For the server} *)

(** @param body to read it from, for a route that takes it as it comes: that of the request is empty then
    @param on_error see {!Endpoint.on_error} *)
val make : ?body:Body.source -> ?on_error:(t -> Request_error.t -> Http.response) -> Http.request -> t

(** What {!make} was given. *)
val on_error : t -> (t -> Request_error.t -> Http.response) option

(** Whether there is an answer. *)
val answered : t -> bool

(** The answer, if it is one that is in memory. *)
val resp : t -> Http.response option

(** Its status and headers, and an empty body. *)
val resp_skeleton : t -> Http.response

(** Its headers. *)
val resp_headers : t -> Headers.t

(** A file with its content type, or a content type with the function that makes the rest. *)
type stream = File of string * string | Chunked of string * ((string -> unit) -> unit)

(** What is sent as it is made or read, if that is the answer. *)
val stream : t -> stream option

(** What {!upgrade} was given. *)
type websocket = { setup : Ws_channel.t -> unit; origins : Origin.rule list option; protocols : string list; max_message : int }

(** What it was, if this becomes a websocket. *)
val websocket : t -> websocket option

(** The answer after all of {!before_send}. *)
val apply_before_send : t -> Http.response -> Http.response

(** This paw is asked by {!enter}, once. *)
val guard : t -> (t -> t) -> t

(** If somebody has answered without {!enter}, the guard is asked now, before the answer goes out: what was done is done, but what they do not
    let through is not told. Nobody is asked about an answer that refuses, redirects or is one to [OPTIONS]. *)
val check_answer : t -> t

(** [<conn GET /users → 200>], for a toplevel. *)
val pp : Format.formatter -> t -> unit [@@ocaml.toplevel_printer]
