(** The headers of a request or an answer. Their names mean the same in large and in small letters, and some may be there more than once.

    {[
      let headers = Headers.put [ ("Content-Type", "text/html") ] "Cache-Control" "no-store"
      let () = assert (Headers.get headers "content-type" = Some "text/html")
    ]} *)

(** Each with its name, in the order in which they are sent. *)
type t = (string * string) list

(** Whether two names are the same. *)
val ci_equal : string -> string -> bool

(** The first one of this name. *)
val get : t -> string -> string option

(** All of this name, in their order. *)
val get_all : t -> string -> string list

(** Whether there is one of this name. *)
val mem : t -> string -> bool

(** Without all of this name. *)
val delete : t -> string -> t

(** In place of all of this name. *)
val put : t -> string -> string -> t

(** Beside those of this name, such as another [Set-Cookie]. *)
val add : t -> string -> string -> t

(** Whether a header that is a list, such as [Connection] or [Upgrade], has this token in one of its lines. The token is in small
    letters, and those of the header may be either.
    {[ let () = assert (Headers.has_token [ ("Connection", "keep-alive, Upgrade") ] "connection" "upgrade") ]} *)
val has_token : t -> string -> string -> bool

(** The number that a value of digits is, as that of [Content-Length]. What has anything else in it, or is larger than an [int], is none. *)
val number : string -> int option
