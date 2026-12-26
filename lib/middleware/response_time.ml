(* How long an answer took, for whoever gets it. *)

let make ?(metric = "app") ?(x_header = false) () : Pipeline.t =
 fun c ->
  Conn.before_send c (fun r ->
      let ms = float_of_int (Conn.elapsed_us c) /. 1000. in
      let headers = ("Server-Timing", Printf.sprintf "%s;dur=%.1f" metric ms) :: r.Http.headers in
      let headers = if x_header && not (Headers.mem headers "x-response-time") then ("X-Response-Time", Printf.sprintf "%.1fms" ms) :: headers else headers in
      { r with headers })

let%fixture req () = Http.make_request ~meth:Http.GET ~path:"/" ()
let%fixture finalize c = Conn.apply_before_send c (Option.value (Conn.resp c) ~default:(Http.text "x"))

let%test "adds a Server-Timing entry" =
  let c = Conn.text (make () (Conn.make (req ()))) "ok" in
  match Headers.get (finalize c).Http.headers "server-timing" with Some v -> Hunt_unit.contains v "app;dur=" | None -> false

let%test "X-Response-Time only when enabled" =
  let off = finalize (Conn.text (make () (Conn.make (req ()))) "ok") in
  let on = finalize (Conn.text (make ~x_header:true () (Conn.make (req ()))) "ok") in
  Headers.get off.Http.headers "x-response-time" = None && (match Headers.get on.Http.headers "x-response-time" with Some v -> Hunt_unit.contains v "ms" | None -> false)

let%test "custom metric name" =
  let c = finalize (Conn.text (make ~metric:"total" () (Conn.make (req ()))) "ok") in
  match Headers.get c.Http.headers "server-timing" with Some v -> Hunt_unit.contains v "total;dur=" | None -> false
