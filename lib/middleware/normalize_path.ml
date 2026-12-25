(* Whoever writes a path with too many slashes, a "." or a ".." finds it all the same: a request has the one form of its path. This
   sends them on to that form, with a 308 (permanent, method- and body-preserving, so a POST to ["/x/"] comes again as a POST to
   ["/x"]), for caches and search engines, to which two addresses are two pages. How a letter is escaped is no reason: a proxy on the
   way may write that as it likes, and the browser would go in a circle. *)

let slashes = String.fold_left (fun n c -> if c = '/' then n + 1 else n) 0

let make ?(status = 308) () : Pipeline.t =
 fun c ->
  let path = Conn.path c and raw = Conn.raw_path c in
  (* nearly always the same string *)
  if raw == path || slashes raw <= slashes path then c
  else match Conn.query_string c with "" -> Conn.redirect ~status c path | query -> Conn.redirect ~status c (path ^ "?" ^ query)
