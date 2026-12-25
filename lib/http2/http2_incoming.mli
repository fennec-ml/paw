(** The frames that a client sends, and the requests that come of them. Each is answered in a fiber of its own as soon as it is complete, or as
    soon as its head is there if its route takes the body while it comes.

    {[ let read_all t next = while true do Http2_incoming.take t next (next ()) done ]} *)

(** The settings with which each side begins. *)
val settings : Http2_connection.t -> Frame.t -> unit

(** Any frame. [next] reads another one, for headers that take several. What the whole connection cannot go on after raises {!Http2_connection.Ends}. *)
val take : Http2_connection.t -> (unit -> Frame.t) -> Frame.t -> unit

(** Whose body has not gone on for as long as a timeout is told so. *)
val look_for_who_is_late : Http2_connection.t -> unit
