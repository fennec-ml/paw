(** The errors that are no answer of the app itself: no route, a handler that raises, a body that is too large. All of them take one way, so
    an app says in one place what its error pages look like:

    {[
      let on_error = function
        | Request_error.No_route req -> Http.html ~status:404 ("<p>Nothing is at " ^ Http.escape_html req.path)
        | other -> Request_error.as_text other
    ]} *)

type t =
  | Handler_exception of exn * Http.request  (** a paw has raised: 500 *)
  | Handler_timeout of Http.request  (** it took longer than [request_timeout]: 503 *)
  | No_route of Http.request  (** nobody has answered: 404 *)
  | Method_not_allowed of Http.request * Http.meth list  (** the path is there, but only for these methods: 405, with an [Allow] header *)
  | Refused of int * Http.request
      (** its body cannot be taken: 413 for one that is too large, 408 for one that does not come, 400 for one that nobody can read *)

(** The status that it is usually answered with. *)
val status : t -> int

(** The answer as plain text: ["Not Found"]. *)
val as_text : t -> Http.response

(** The answer for an API: [{"error":"Not Found","status":404}]. *)
val as_json : t -> Http.response

(** Nobody has answered a request, and these are the methods that its path is there for: none is a 404, OPTIONS gets the list, and
    any other method a 405 with it, also when [on_error] has forgotten it. *)
val no_answer : on_error:(t -> Http.response) -> Http.request -> Http.meth list -> Http.response
