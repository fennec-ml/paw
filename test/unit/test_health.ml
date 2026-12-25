(* Health. *)
open Health
module H = Http

let req_ ?(meth = H.GET) path = H.make_request ~meth ~path ()
let resp_of_ c = Option.value (Conn.resp c) ~default:(H.text ~status:404 "")
let h_ = make ()

let%test "GET /healthz -> 200" = (resp_of_ (h_ (Conn.make (req_ "/healthz")))).H.status = 200
let%test "HEAD /healthz answered" = Conn.answered (h_ (Conn.make (req_ ~meth:H.HEAD "/healthz")))
let%test "other path declines" = not (Conn.answered (h_ (Conn.make (req_ "/"))))
let%test "POST /healthz declines (probes are GET/HEAD)" = not (Conn.answered (h_ (Conn.make (req_ ~meth:H.POST "/healthz"))))
let%test "custom path + body" =
  let h = make ~path:"/livez" ~body:"ready" () in
  (resp_of_ (h (Conn.make (req_ "/livez")))).H.body = "ready"
