(** How long a client is waited for that does not go on: see {!Server.run} for what it gets that time for. *)

type t = { timeout : Eio.Time.Timeout.t; seconds : float; now : unit -> float  (** of a clock that only goes on *) }

(** For ever. *)
val none : t

val seconds : _ Eio.Time.Mono.t -> float -> t

(** Raises [Eio.Time.Timeout] when this takes longer. *)
val wait : t -> (unit -> 'a) -> 'a
