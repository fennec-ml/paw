(* Response_time. *)
open Response_time
module H = Http

let req_ () = H.make_request ~meth:H.GET ~path:"/" ()
let finalize_ c = Conn.apply_before_send c (Option.value (Conn.resp c) ~default:(H.text "x"))

let%test "adds a Server-Timing entry" =
  let c = Conn.text (make () (Conn.make (req_ ()))) "ok" in
  match Headers.get (finalize_ c).H.headers "server-timing" with Some v -> Hunt_unit.contains v "app;dur=" | None -> false
let%test "X-Response-Time only when enabled" =
  let off = finalize_ (Conn.text (make () (Conn.make (req_ ()))) "ok") in
  let on = finalize_ (Conn.text (make ~x_header:true () (Conn.make (req_ ()))) "ok") in
  Headers.get off.H.headers "x-response-time" = None && (match Headers.get on.H.headers "x-response-time" with Some v -> Hunt_unit.contains v "ms" | None -> false)
let%test "custom metric name" =
  let c = finalize_ (Conn.text (make ~metric:"total" () (Conn.make (req_ ()))) "ok") in
  match Headers.get c.H.headers "server-timing" with Some v -> Hunt_unit.contains v "total;dur=" | None -> false
