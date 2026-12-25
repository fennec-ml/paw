(** The page that a request comes from: a browser says it in the header [Origin], as ["https://app.example.com:8443"], and a page cannot
    change that. Programs that are no browser say none.

    {[ let () = assert (Origin.is_among [ Origin.pattern "*.example.com" ] "https://app.example.com:8443") ]} *)

val of_request : Http.request -> string option

(** Its host, as {!Host_pattern.normalize} writes it, and without the port: cookies do not tell ports apart, either. [None] for ["null"],
    which a page says that has no place of its own. *)
val host : string -> string option

(** Whether one of these hosts is its. Only ["*"] has ["null"] in it. *)
val is_among : Host_pattern.t list -> string -> bool

(** Raises [Invalid_argument] for what is no {!Host_pattern}. *)
val pattern : string -> Host_pattern.t
