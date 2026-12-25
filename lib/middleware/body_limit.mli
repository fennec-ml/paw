(** Limits the size of a request body: it may have at most so many bytes, and for more the answer is 413.

    {[ Paw.endpoint () |> Paw.use (Paw.under [ "/import" ] (Body_limit.make ~max_bytes:(2 * 1024 * 1024) ())) ]}

    This is for what stands behind other paws. A route that says it itself, with [~body] or {!Endpoint.max_body}, is better off: there the
    client is told before it has sent anything. And only those can allow more than the server does, which is 8 MB. *)
val make : max_bytes:int -> unit -> Pipeline.t
