(** To wait for something that another fiber of this domain does. Whoever is woken has to look whether it is so.

    {[
      let letters = Queue.create () and arrived = Bell.make ()
      let rec next () = match Queue.take_opt letters with Some letter -> letter | None -> Bell.await arrived; next ()
      let send letter = Queue.add letter letters; Bell.ring arrived
    ]} *)

type t

val make : unit -> t
val await : t -> unit

(** Wakes all who wait now, in their order. *)
val ring : t -> unit
