(* Set_header. *)
open Set_header
module H = Http

let req_ () = H.make_request ~meth:H.GET ~path:"/" ()
let finalize_ c = Conn.apply_before_send c (Option.value (Conn.resp c) ~default:(H.text "x"))

let%test "adds the headers" =
  let c = make [ ("x-powered-by", "paw"); ("x-app", "site") ] (Conn.text (Conn.make (req_ ())) "x") in
  let h = (finalize_ c).H.headers in
  Headers.get h "x-powered-by" = Some "paw" && Headers.get h "x-app" = Some "site"
let%test "does not override an existing header (no duplicate)" =
  let c = make [ ("x-powered-by", "paw") ] (Conn.text ~headers:[ ("x-powered-by", "custom") ] (Conn.make (req_ ())) "x") in
  Headers.get_all (finalize_ c).H.headers "x-powered-by" = [ "custom" ]
