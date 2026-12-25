(** What is worked out when it is asked for the first time.

    {[ let config = Memo.make (fun () -> read "config") ]} *)

(** Any domain can ask, and while one works it out, the others wait. If [f] raises, the next one tries again. *)
val make : (unit -> 'a) -> unit -> 'a
