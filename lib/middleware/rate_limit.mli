(** Limits the rate of requests, so many for each client and no more: whoever comes too often gets a 429, with a [Retry-After].

    {[
      Paw.endpoint ()
      |> Paw.post "/login" create
      |> Paw.use_matched (Paw.under [ "/login" ] (Rate_limit.make ~capacity:5 ~per_second:0.1 ()))
    ]}

    It counts what comes to this process, in memory. *)

(** @param key who counts as one: without it an address, and of IPv6 the network that it is in ({!Ip.counts_as}). Behind a proxy {!Trusted_proxy} has to
    come before, or else all are one.
    @param capacity so many at once: 100
    @param per_second and so many go on for ever: 10
    @param deny the answer, which gets the number of seconds after which it is worth to come again
    @param now for a test, in seconds *)
val make :
  ?key:(Conn.t -> string) ->
  ?capacity:int ->
  ?per_second:float ->
  ?now:(unit -> float) ->
  ?deny:(int -> Conn.t -> Conn.t) ->
  unit ->
  Pipeline.t
