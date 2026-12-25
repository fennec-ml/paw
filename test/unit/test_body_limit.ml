(* Body_limit. *)
open Body_limit

module H = Http

let req_ ?(body = "") () = H.make_request ~meth:H.POST ~path:"/" ~body ()
let resp_of_ c = Option.value (Conn.resp c) ~default:(H.text ~status:404 "")

let%test "under the limit declines" = not (Conn.answered (make ~max_bytes:16 () (Conn.make (req_ ~body:"small" ()))))
let%test "at the limit declines" = not (Conn.answered (make ~max_bytes:5 () (Conn.make (req_ ~body:"hello" ()))))
let%test "over the limit -> 413" = (resp_of_ (make ~max_bytes:4 () (Conn.make (req_ ~body:"hello" ())))).H.status = 413
let%test "empty body declines" = not (Conn.answered (make ~max_bytes:0 () (Conn.make (req_ ()))))
