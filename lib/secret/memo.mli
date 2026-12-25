(** What is worked out when it is asked for the first time.

    {[ let config = Memo.make (fun () -> In_channel.with_open_bin "config" In_channel.input_all) ]} *)

(** Any domain can ask, and while one works it out, the others wait. If [f] raises, the next one tries again. *)
val make : (unit -> 'a) -> unit -> 'a
