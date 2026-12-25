(** Lets a form of HTML say PUT, PATCH or DELETE, in a field of its own: a browser sends a POST for all of them. It has to come before the routes.

    {[ Paw.endpoint () |> Paw.prepend (Method_override.make ()) |> Paw.put "/orders/:id" create ]}

    The form has [<input type="hidden" name="_method" value="PUT">] then. A program can say it in a header. *)
val make : ?field:string -> ?header:string -> unit -> Pipeline.t
