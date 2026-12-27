(** The routes of an endpoint, made into tables once, when the server starts, so that how many there are makes no difference to a request.

    A path without holes comes before one with them, and among those the one that was declared first. A route for GET answers HEAD, too.

    {[
      let table = Route_table.build [ (GET, "/users/:id", Pattern.of_string "/users/:id", fun c -> Conn.text c (Conn.segment c "id")) ]
      let answered = Route_table.dispatch table (Conn.make (Http.make_request ~meth:GET ~path:"/users/5" ()))
    ]} *)

(** Routes, each with something of its own: its handler, for example. *)
type 'a t

(** From the method, the path as it was declared, the same path read, and what the route has of its own. *)
val build : (Http.meth * string * Pattern.t * 'a) list -> 'a t

(** Answers with the route that fits, or leaves the connection as it is. *)
val dispatch : (Conn.t -> Conn.t) t -> Conn.t -> Conn.t

type 'a route

(** The route for a plain path ({!Http.request}). *)
val find : 'a t -> Http.meth -> string -> 'a route option

val value : 'a route -> 'a

(** For which methods a path is there. *)
val methods : 'a t -> string -> Http.meth list

(** The routes that can never be reached, since one before them takes the same paths, one sentence for each. *)
val conflicts : (Http.meth * string * Pattern.t) list -> string list
