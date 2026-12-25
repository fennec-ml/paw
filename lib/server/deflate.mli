(** permessage-deflate (RFC 7692): the messages of a websocket, compressed.

    {[ let () = assert (Deflate.decompress (Deflate.compress "hare hare") = "hare hare") ]} *)

(** Whether it is offered to clients. For tests that read what goes over the wire. *)
val enabled : bool ref

(** The payload of one message. With [~first:false] it may refer to the messages before it, which makes small ones much smaller, and is
    quicker. That is for a client that keeps them, and only as long as nobody else on this domain has compressed anything: the messages
    of one go have to follow each other without a pause. *)
val compress : ?first:bool -> string -> string

(** [compress] for one that goes to many clients: each domain remembers its last text. *)
val once : string -> string

(** Back again. Raises [Failure] for what is no such message.
    @param at_most raises {!Flate.Too_large} for more than that *)
val decompress : ?at_most:int -> string -> string

(**/**)

val tail : string
val new_deflater : unit -> Zlib.deflate Zlib.t
