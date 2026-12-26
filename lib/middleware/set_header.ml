(* Headers for all answers. *)

let make headers : Pipeline.t =
  let add r = List.fold_left (fun r (name, value) -> if Headers.mem r.Http.headers name then r else { r with Http.headers = (name, value) :: r.headers }) r headers in
  fun c -> Conn.before_send c add

let%fixture req () = Http.make_request ~meth:Http.GET ~path:"/" ()
let%fixture finalize c = Conn.apply_before_send c (Option.value (Conn.resp c) ~default:(Http.text "x"))

let%test "adds the headers" =
  let c = make [ ("x-powered-by", "paw"); ("x-app", "site") ] (Conn.text (Conn.make (req ())) "x") in
  let h = (finalize c).Http.headers in
  Headers.get h "x-powered-by" = Some "paw" && Headers.get h "x-app" = Some "site"

let%test "does not override an existing header (no duplicate)" =
  let c = make [ ("x-powered-by", "paw") ] (Conn.text ~headers:[ ("x-powered-by", "custom") ] (Conn.make (req ())) "x") in
  Headers.get_all (finalize c).Http.headers "x-powered-by" = [ "custom" ]
