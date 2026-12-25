(** What {!Client} asks of another server, and where.

    {[ let place = Client_request.place "https://example.com:8443/a?b=c" in assert (place.port = 8443 && place.target = "/a?b=c") ]} *)

(** Where a URL leads to. [authority] is what [Host] says, and [target] what stands in the first line. *)
type place = { secure : bool; host : string; port : int; authority : string; target : string }

(** Raises [Failure] for a URL that leads nowhere. The sentence has nothing of what stands behind the host. *)
val place : string -> place

(** The URL that a [Location] means which this place has answered with. *)
val follow : place -> string -> string

type body =
  | Text of string
  | Source of { length : int option; source : Body.source }  (** goes out as it is read, in chunks if nobody knows how long it is *)

(** All up to the body. Raises [Failure] for a header or a method that would say more than one thing.
    @param connection what [Connection] says, if anything *)
val head : place -> meth:string -> headers:Headers.t -> connection:string -> body:body -> string

val send_body : _ Eio.Flow.sink -> body -> unit

(** The text up to the first of these letters, and the rest from there on. *)
val split_at : string -> string -> string * string
