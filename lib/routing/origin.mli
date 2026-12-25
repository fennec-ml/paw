(** The page that a request comes from: a browser says it in the header [Origin], as ["https://app.example.com:8443"], and a page cannot
    change that. Programs that are no browser say none.

    {[ let () = assert (Origin.is_among [ Origin.rule "*.example.com" ] "https://app.example.com:8443") ]} *)

(** What the browser says in [Origin]. *)
val of_request : Http.request -> string option

(** Its host, as {!Host_pattern.normalize} writes it, and without the port: cookies do not tell ports apart, either. [None] for ["null"],
    which a page says that has no place of its own. *)
val host : string -> string option

(** Whose pages may do something: those of a host, such as ["app.example.com"], ["*.example.com"], or ["*"] for all; or of one place exactly, with
    its scheme and port, ["https://app.example.com:8443"]. *)
type rule = Exactly of string | Host of Host_pattern.t

(** Raises [Invalid_argument] for what is none. *)
val rule : string -> rule

(** As it was written. *)
val to_string : rule -> string

(** Whether one of the rules has this origin in it. Only ["*"] has ["null"]. *)
val is_among : rule list -> string -> bool
