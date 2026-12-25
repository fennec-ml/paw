(** All routes of an endpoint, made into tables once, when the server starts. How many there are makes no difference to a request: a path
    without parameters is looked up, and only then those with parameters are tried in their order.

    {[
      let table = Route_table.build [ { meth = GET; path = "/users/:id"; handler = (fun c -> Conn.text c (Conn.segment c "id")) } ]
      let answered = Route_table.dispatch table (Conn.make (Http.make_request ~meth:GET ~path:"/users/5" ()))
    ]} *)

type route = { meth : Http.meth; path : string; handler : Conn.t -> Conn.t }
type t

(** Of two for the same method and path the first one counts. *)
val build : route list -> t

(** Says which there are twice, one sentence for each. *)
val conflicts : route list -> string list

(** Answers with the route that fits, or leaves the connection as it is. *)
val dispatch : t -> Conn.t -> Conn.t
