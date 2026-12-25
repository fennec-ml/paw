(** What is about to be sent. It is put together in a buffer, and leaves when whoever writes says so, in as few pieces as it can.

    Whoever writes also sends, and there is no fiber for that. A long text is not copied, but sent from
    where it is, together with what stands before it.

    {[
      let out = Out.make (Peer.write peer) in
      Out.string out "HTTP/1.1 200 OK\r\n\r\n";
      Out.flush out
    ]} *)

type t

(** What sends the first [len] bytes of a buffer and then a text, and returns when the system has taken all of it: {!Peer.write}, or
    {!Tls_flow.write}. *)
val make : (Bytes.t -> len:int -> string -> unit) -> t

val string : t -> string -> unit

(** Lets [write] put something into the buffer, from this place on. It says where it has ended, or, as a negative number, that there is
    not enough room, and then it is called again when there is so much. *)
val with_room : t -> (Bytes.t -> int -> int) -> unit

(** What waits to be sent. *)
val pending : t -> int

(** Sends it, and returns when the system has taken all of it. *)
val flush : t -> unit

(** Runs this while nobody else does so: for several fibers that write to the same one. *)
val exclusively : t -> (unit -> unit) -> unit

(** Gives its memory to others until something is written again. Nothing may be pending. *)
val rest : t -> unit
