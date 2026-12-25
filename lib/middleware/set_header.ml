(* Add fixed response headers to every response the endpoint answers (a [X-Powered-By], a custom
   [X-App-Version], …). Registers a before_send hook built ONCE in [make]; each header is added only
   if absent, so a handler that set its own value still wins and no duplicates appear. *)

module H = Http

let make (headers : (string * string) list) : Pipeline.t =
  let hook (r : H.response) = List.fold_left (fun (r : H.response) (k, v) -> if Headers.mem r.H.headers k then r else { r with H.headers = (k, v) :: r.H.headers }) r headers in
  fun c -> Conn.before_send c hook
