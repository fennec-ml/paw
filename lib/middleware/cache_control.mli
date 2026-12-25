(** Says of all answers how long they may be kept. One that says it itself has the last word.

    {[ Paw.endpoint () |> Paw.use (Cache_control.make "no-store") |> Paw.get "/" home ]} *)

(** Says how long a response may be kept: ["max-age=60"], ["no-store"]. *)
val make : string -> Pipeline.t
