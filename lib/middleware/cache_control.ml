(* How long an answer may be kept. *)

let make directive = Set_header.make [ ("Cache-Control", directive) ]
let%fixture req () = Http.make_request ~meth:Http.GET ~path:"/" ()
let%fixture finalize c = Conn.apply_before_send c (Option.value (Conn.resp c) ~default:(Http.text "x"))

let%test "sets cache-control when absent" =
  let c = make "no-store" (Conn.text (Conn.make (req ())) "x") in
  Headers.get (finalize c).Http.headers "cache-control" = Some "no-store"

let%test "does not override a handler's explicit value" =
  let c = make "no-store" (Conn.text ~headers:[ ("cache-control", "max-age=60") ] (Conn.make (req ())) "x") in
  Headers.get (finalize c).Http.headers "cache-control" = Some "max-age=60"
