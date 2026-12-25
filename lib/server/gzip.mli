(** Compressed bodies, for [Content-Encoding].

    {[ let () = assert (Gzip.gunzip (Gzip.gzip "hare hare hare") = "hare hare hare") ]} *)

(** As fast as is sensible for a page that is made for one request. *)
val gzip : string -> string

(** The same for [deflate], which hardly anybody asks for. *)
val deflate : string -> string

(** As small as it gets, for what is sent many times. *)
val smallest : string -> string

(** Back again, for either of the two. Raises [Failure] for something else.
    @param at_most raises {!Flate.Too_large} for more than that *)
val gunzip : ?at_most:int -> string -> string

(** {1 While it is made} *)

type stream

(** A gzip of several pieces. *)
val stream : unit -> stream

(** The next one. The client can read all of it at once, before anything follows. *)
val piece : stream -> string -> string

(** What ends it. *)
val ending : stream -> string

(** What is in this, gzip or zlib, unpacked as it is read. [broken] is told why it cannot be, and raises. *)
val unpacked : broken:(string -> unit) -> Body.source -> Body.source
