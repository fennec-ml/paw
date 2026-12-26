(** Addresses with a secret in them, as a log may have them: whoever reads [/invite/8f1c…] in one can accept the invitation. *)

type t

val none : t

(** [of_patterns ["/invite/:token"; "/teams/*/join/:token"]]: a part with a name is the secret, and [*] is any part that may be read, or at the end all of the rest.
    @raise Invalid_argument for one that does not begin with [/] *)
val of_patterns : string list -> t

(** [/invite/:token] for [/invite/8f1c], and every other path as it is. *)
val hide : t -> string -> string

(** Where somebody came from, without the query, and hidden like a path of our own. *)
val hide_url : t -> string -> string
