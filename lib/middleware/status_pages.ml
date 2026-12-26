(* Words for an error that has none. *)

let make ?(content_type = "text/plain; charset=utf-8") ?(render = fun (_ : int) -> None) () : Pipeline.t =
  let fill r =
    if r.Http.status < 400 || r.Http.body <> "" then r
    else
      let body = match render r.status with Some page -> page | None -> Printf.sprintf "%d %s" r.status (Http.reason_phrase r.status) in
      { r with body; headers = Headers.put r.headers "content-type" content_type }
  in
  fun c -> Conn.before_send c fill

let%fixture req () = Http.make_request ~meth:Http.GET ~path:"/" ()
let%fixture finalize c = Conn.apply_before_send c (Option.value (Conn.resp c) ~default:(Http.text "x"))

let%test "fills an empty error body with code + reason" =
  let c = make () (Conn.text ~status:403 (Conn.make (req ())) "") in
  (finalize c).Http.body = "403 Forbidden"

let%test "leaves a non-empty error body alone" =
  let c = make () (Conn.text ~status:403 (Conn.make (req ())) "nope") in
  (finalize c).Http.body = "nope"

let%test "leaves success responses alone" =
  let c = make () (Conn.text ~status:200 (Conn.make (req ())) "") in
  (finalize c).Http.body = ""

let%test "custom render wins" =
  let c = make ~render:(fun s -> Some (Printf.sprintf "<h1>%d</h1>" s)) () (Conn.text ~status:404 (Conn.make (req ())) "") in
  (finalize c).Http.body = "<h1>404</h1>"

let%test "default content-type is text/plain" =
  let c = make () (Conn.set_status 500 (Conn.make (req ()))) in
  Headers.get (finalize c).Http.headers "content-type" = Some "text/plain; charset=utf-8"

let%test "custom content-type for branded pages" =
  let c = make ~content_type:"text/html; charset=utf-8" ~render:(fun _ -> Some "<h1>oops</h1>") () (Conn.set_status 500 (Conn.make (req ()))) in
  let r = finalize c in
  r.Http.body = "<h1>oops</h1>" && Headers.get r.Http.headers "content-type" = Some "text/html; charset=utf-8"

let%test "the page it writes carries its own content type, over whatever the empty answer had" =
  let c = make ~content_type:"text/html; charset=utf-8" ~render:(fun _ -> Some "<h1>no</h1>") () (Conn.text ~status:403 (Conn.make (req ())) "") in
  let r = finalize c in
  r.Http.body = "<h1>no</h1>" && Headers.get r.Http.headers "content-type" = Some "text/html; charset=utf-8"
