(** Gives the calling domain room for what requests make and leave behind, since each time that it is full all domains stop. *)

(** To 8 MB, unless it has more already, or OCAMLRUNPARAM says another size. Each domain has its own, so each calls it.
    {[ Domain.spawn (fun () -> Minor_heap.enlarge (); serve ()) ]} *)
val enlarge : unit -> unit

(** That many words. *)
val words : int
