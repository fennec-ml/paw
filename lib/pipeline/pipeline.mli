(** A paw, and how several of them become one. {!Paw} has all of this, too.

    {[
      let app = Pipeline.(seq [ get "/" (fun c -> Conn.html c "<h1>Hello</h1>"); post "/ping" (fun c -> Conn.json c {|{"pong":true}|}) ])
      let answer = Pipeline.run app (Http.make_request ~meth:GET ~path:"/" ())
    ]} *)

type t = Conn.t -> Conn.t

(** One after the other, until one has answered. *)
val seq : t list -> t

(** Passes everything on. *)
val pass : t

(** What has become of the connection, for whoever wants to see more than the answer. *)
val run_conn : t -> Http.request -> Conn.t

(** The answer, which is a 404 if there is none. *)
val run : t -> Http.request -> Http.response

(** {1 Routes} *)

(** Answers this method at paths like this one. [:name] stands for one part of the path, and [*rest] at the end for all that follow:
    {!Conn.path_param} has them. *)
val on : Http.meth -> string -> t -> t

(** A paw that answers this route for GET, and passes on all else. *)
val get : string -> t -> t

(** The same for POST. *)
val post : string -> t -> t

(** For PUT. *)
val put : string -> t -> t

(** For DELETE. *)
val delete : string -> t -> t

(** For PATCH. *)
val patch : string -> t -> t

(** From a function that may have an answer. It is asked before anybody knows whether the request may have it, so it changes nothing. *)
val fallthrough : (Http.request -> Http.response option) -> t
