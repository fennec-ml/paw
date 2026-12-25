(* Health-check endpoint — answers a fixed path (default [/healthz]) with 200 for liveness/readiness
   probes (k8s, load balancers, uptime monitors). Declines every other request, so it slots in
   before the app's routes with zero cost on the hot path (one path compare). *)

module H = Http

let make ?(path = "/healthz") ?(status = 200) ?(body = "OK") () : Pipeline.t =
 let path = Paw_path.plain path in
 fun c -> if (Conn.meth c = H.GET || Conn.meth c = H.HEAD) && Conn.path c = path then Conn.text ~status c body else c
