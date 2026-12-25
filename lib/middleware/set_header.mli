(** Sets headers for all answers. An answer that has one of them already keeps its own.

    {[ Paw.endpoint () |> Paw.use (Set_header.make [ ("X-Version", "1.4") ]) |> Paw.get "/" home ]} *)

(** Adds these headers to every response. *)
val make : (string * string) list -> Pipeline.t
