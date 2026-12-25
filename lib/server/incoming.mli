(** The body of a request of HTTP/1, read from behind its head: whole, or as it comes. What cannot be, or does not come, raises
    {!Body.Refused}.

    {[
      let body ~patience r headers = Incoming.(whole (make ~patience ~at_most:1_000_000 ~go_ahead:None r (framing ~version:"HTTP/1.1" headers)))
    ]} *)

(** How its end is told. *)
type framing = Nothing | Length of int | Chunks

(** What the headers say of it. What could be read in two ways is refused. *)
val framing : version:string -> Headers.t -> framing

type t

(** [go_ahead] is called before the first time that something has to be waited for: a client that has sent [Expect: 100-continue] waits
    itself until then. [flow] is what the buffer is filled from: large bodies do not take the way through it. *)
val make : ?flow:Body.source -> patience:Patience.t -> at_most:int -> go_ahead:(unit -> unit) option -> Eio.Buf_read.t -> framing -> t

(** All of it at once. *)
val whole : t -> string

(** Piece by piece. Both raise at once if it says itself that it has more than [at_most]. *)
val source : t -> Body.source

(** All of it was read, so that the next request can be. *)
val ended : t -> bool

(** So little is left that it is sooner read than a new connection made. *)
val is_nearly_over : t -> bool

(** Reads what is left, for nobody. *)
val pass_over : t -> unit
