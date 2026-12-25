(* Method_override. *)
open Method_override
module H = Http

let%test "POST + _method=PUT -> PUT" =
  let mo = make () in
  let c = mo (Conn.make (H.make_request ~meth:H.POST ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body:"_method=PUT" ~path:"/" ())) in
  Conn.meth c = H.PUT

let%test "header override -> DELETE" =
  let mo = make () in
  let c = mo (Conn.make (H.make_request ~meth:H.POST ~headers:[ ("x-http-method-override", "DELETE") ] ~path:"/" ())) in
  Conn.meth c = H.DELETE

let%test "GET is untouched" =
  let mo = make () in
  let c = mo (Conn.make (H.make_request ~meth:H.GET ~path:"/" ())) in
  Conn.meth c = H.GET
