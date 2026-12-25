(* Cache_control. *)
open Cache_control
module H = Http

let req_ () = H.make_request ~meth:H.GET ~path:"/" ()
let finalize_ c = Conn.apply_before_send c (Option.value (Conn.resp c) ~default:(H.text "x"))

let%test "sets cache-control when absent" =
  let c = make "no-store" (Conn.text (Conn.make (req_ ())) "x") in
  Headers.get (finalize_ c).H.headers "cache-control" = Some "no-store"
let%test "does not override a handler's explicit value" =
  let c = make "no-store" (Conn.text ~headers:[ ("cache-control", "max-age=60") ] (Conn.make (req_ ())) "x") in
  Headers.get (finalize_ c).H.headers "cache-control" = Some "max-age=60"
