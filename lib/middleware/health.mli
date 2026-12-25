(** A health check: it says that the server is there, for a load balancer, or for whoever else watches over it.

    {[ Paw.endpoint () |> Paw.prepend (Health.make ()) |> Paw.get "/" home ]}

    Whoever asks has no password: on an endpoint whose matched phase wants one, let the path pass,
    [Paw.use_matched (Paw.except [ "/healthz" ] auth)]. *)

(** Build the health paw. [path] (default ["/healthz"]) is answered for GET/HEAD with [status]
    (default 200) and [body] (default ["OK"]); all other requests pass through. *)
val make : ?path:string -> ?status:int -> ?body:string -> unit -> Pipeline.t
