(** Content negotiation: only for clients that can read one of these types, by their [Accept]. The others get a 406 before anything is done
    for them. Who says nothing takes everything.

    {[ Paw.endpoint () |> Paw.use (Accepts.make [ "application/json" ]) |> Paw.post "/orders" create ]} *)
val make : string list -> Pipeline.t
