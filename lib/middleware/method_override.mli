(** Method override — lets an HTML form POST act as PUT/PATCH/DELETE, via a [_method] form
    field or the [X-HTTP-Method-Override] header. Only POST requests are rewritten.

    Place it early in an endpoint pipeline so later route matching sees the effective method:
    {[ Paw.endpoint () |> Paw.prepend (Method_override.make ()) |> Paw.put "/orders/:id" create ]}
    Then a form posting [_method=PUT] is routed as a PUT. *)

(** Build the method-override paw. [field] (default ["_method"]) is the form field consulted
    when the [header] (default ["x-http-method-override"]) is absent. *)
val make : ?field:string -> ?header:string -> unit -> Pipeline.t
