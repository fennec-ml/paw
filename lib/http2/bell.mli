(** To wait for something that another fiber of this domain does. Whoever is woken looks for himself whether it is so.

    {[ while Queue.is_empty letters do Bell.await arrived done ]} *)

type t

val make : unit -> t
val await : t -> unit

(** Wakes all who wait now, in their order. *)
val ring : t -> unit
