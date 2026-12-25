(** Logs every request: a line for each, when its answer was sent.

    {[
      let app = Paw.endpoint () |> Paw.use (Logger.make ())
      let of_errors = Logger.make ~format:(Own (fun a -> if Access.is_error a then a.path else "")) ()
    ]} *)

type format =
  | Pretty  (** in columns and with colours, for whoever sits in front of it: what a server in development does *)
  | Json  (** an object on each line, for a program that collects them: what a server in production does *)
  | Logfmt  (** [key=value], with quotes around a value that needs them *)
  | Apache  (** the combined format, which most tools for logs know *)
  | Own of (Access.t -> string)

(** Tells of the requests that come past it.
    @param sink gets each line without its end, and without colours. Otherwise {!Pretty} goes to stderr, with colours if that is a
    terminal and [NO_COLOR] is not set, and all others to stdout. *)
val make : ?format:format -> ?sink:(string -> unit) -> unit -> Pipeline.t

(** The same for [on_access] of {!Server.run}, which tells of all requests of a server. *)
val sink : ?format:format -> ?sink:(string -> unit) -> unit -> Access.t -> unit

(** The line, without its end. Only {!Pretty} has colours, and none unless they are asked for. *)
val render : ?color:bool -> format -> Access.t -> string

(** What {!make} and {!sink} do without a [format], for a framework that shows the requests in its own way. *)
val prefer : format -> unit
