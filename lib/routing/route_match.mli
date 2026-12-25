(** Which method a route answers, the same for {!Pipeline.on} and for {!Route_table}. What path it answers is {!Paw_pattern}'s.

    {[ assert (Route_match.meth_matches Http.GET Http.HEAD) ]} *)

(** [meth_matches wanted got]: a route for GET answers HEAD, too, and only the head of that is sent. *)
val meth_matches : Http.meth -> Http.meth -> bool
