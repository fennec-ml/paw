(* Set a [Cache-Control] directive on responses — ["no-store"] for an API, ["public, max-age=3600"]
   for cacheable assets. Registers a before_send hook (built ONCE in [make], so per request it costs
   only the registration); the hook adds the header unless the handler already set its own, so a more
   specific route still wins. *)

module H = Http

let make (directive : string) : Pipeline.t =
  let hook (r : H.response) = if Headers.mem r.H.headers "cache-control" then r else { r with H.headers = ("cache-control", directive) :: r.H.headers } in
  fun c -> Conn.before_send c hook
