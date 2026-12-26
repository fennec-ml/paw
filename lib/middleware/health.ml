(* Says that the server is there. *)

let make ?(path = "/healthz") ?(status = 200) ?(body = "OK") () : Pipeline.t =
  let path = Path.plain path in
  fun c -> if Conn.path c = path && (Conn.meth c = GET || Conn.meth c = HEAD) then Conn.text ~status c body else c

let%fixture req ?(meth = Http.GET) path = Http.make_request ~meth ~path ()
let%fixture resp_of c = Option.value (Conn.resp c) ~default:(Http.text ~status:404 "")
let%fixture h_ () = make ()
let%test "GET /healthz -> 200" = (resp_of ((h_ ()) (Conn.make (req "/healthz")))).Http.status = 200
let%test "HEAD /healthz answered" = Conn.answered ((h_ ()) (Conn.make (req ~meth:Http.HEAD "/healthz")))
let%test "other path declines" = not (Conn.answered ((h_ ()) (Conn.make (req "/"))))
let%test "POST /healthz declines (probes are GET/HEAD)" = not (Conn.answered ((h_ ()) (Conn.make (req ~meth:Http.POST "/healthz"))))

let%test "custom path + body" =
  let h = make ~path:"/livez" ~body:"ready" () in
  (resp_of (h (Conn.make (req "/livez")))).Http.body = "ready"
