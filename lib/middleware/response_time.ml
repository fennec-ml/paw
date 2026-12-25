(* How long an answer took, for whoever gets it. *)

let make ?(metric = "app") ?(x_header = false) () : Pipeline.t =
 fun c ->
  Conn.before_send c (fun r ->
      let ms = float_of_int (Conn.elapsed_us c) /. 1000. in
      let headers = ("Server-Timing", Printf.sprintf "%s;dur=%.1f" metric ms) :: r.Http.headers in
      let headers = if x_header && not (Headers.mem headers "x-response-time") then ("X-Response-Time", Printf.sprintf "%.1fms" ms) :: headers else headers in
      { r with headers })
