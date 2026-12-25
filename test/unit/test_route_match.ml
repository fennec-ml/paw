(* Route_match. *)
open Route_match

let%test "head matches get" = meth_matches Http.GET Http.HEAD
let%test "get not post" = not (meth_matches Http.GET Http.POST)
