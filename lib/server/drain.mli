(** How a server comes to its end: nobody new is let in, the requests that have begun are answered, and what is open then is closed. Most
    connections of browsers only wait for the next request, and a websocket would never end by itself.

    {[
      let drain = Drain.create () in
      Drain.begin_stop drain;
      Drain.quiet drain ~clock ~grace:10.;
      Drain.close_websockets drain ~clock
    ]}

    A request costs one atomic addition at its beginning and one at its end, and each domain has a number of its own for that. *)

(** What one server has open. *)
type t

val create : unit -> t

(** A connection is there, and nothing has come from it yet. *)
val arrive : t -> unit

(** Its first request has come, after {!enter} for that, or it has ended without one. *)
val depart : t -> unit

(** A request is being answered. *)
val enter : t -> unit

(** Its answer was sent, or it has become a websocket. *)
val leave : t -> unit

(** {1 The end} *)

val begin_stop : t -> unit
val stopping : t -> bool

(** Resolved when it begins. *)
val stopped : t -> unit Eio.Promise.t

(** Waits until no request is being answered, but not longer than [grace] seconds. *)
val quiet : t -> clock:_ Eio.Time.clock -> grace:float -> unit

(** So long a new connection is waited for: most have a request on its way, but browsers also open some that they may never use. *)
val first_request_grace : float

(** How many requests are being answered. *)
val in_flight : t -> int

(** From how many connections nothing has come yet. *)
val fresh : t -> int

(** {1 Websockets} *)

(** One lasts as long as this function. *)
val websocket : t -> (unit -> 'a) -> 'a

(** Resolved when they are to end. *)
val over : t -> unit Eio.Promise.t

(** Ends them, and waits a moment until each has told its client so. *)
val close_websockets : t -> clock:_ Eio.Time.clock -> unit
