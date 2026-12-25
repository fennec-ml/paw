(** How long a client is waited for that does not go on: see {!Server.run} for what it gets that time for.

    {[ let line env r = Patience.wait (Patience.seconds (Eio.Stdenv.mono_clock env) 30.) (fun () -> Eio.Buf_read.line r) ]} *)

type t = {
  timeout : Eio.Time.Timeout.t;
  seconds : float;
  now : unit -> float;  (** of a clock that only goes on *)
  run : 'a. (unit -> 'a) -> 'a;  (** see {!wait} *)
}

(** For ever. *)
val none : t

val seconds : _ Eio.Time.Mono.t -> float -> t

val make : Eio.Time.Timeout.t -> seconds:float -> now:(unit -> float) -> t

(** Raises [Eio.Time.Timeout] when this takes longer. *)
val wait : t -> (unit -> 'a) -> 'a
