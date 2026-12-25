(** Shows the response time: each answer says how long it took to make. The tools of a browser show it with the request ([Server-Timing]).

    {[ Paw.endpoint () |> Paw.prepend (Response_time.make ()) |> Paw.get "/" home ]} *)

(** @param metric what it is called there, ["app"] without it
    @param x_header [X-Response-Time: 12.3ms], too *)
val make : ?metric:string -> ?x_header:bool -> unit -> Pipeline.t
