(* Status_pages. *)
open Status_pages
module H = Http

let req_ () = H.make_request ~meth:H.GET ~path:"/" ()
let finalize_ c = Conn.apply_before_send c (Option.value (Conn.resp c) ~default:(H.text "x"))

let%test "fills an empty error body with code + reason" =
  let c = make () (Conn.text ~status:403 (Conn.make (req_ ())) "") in
  (finalize_ c).H.body = "403 Forbidden"
let%test "leaves a non-empty error body alone" =
  let c = make () (Conn.text ~status:403 (Conn.make (req_ ())) "nope") in
  (finalize_ c).H.body = "nope"
let%test "leaves success responses alone" =
  let c = make () (Conn.text ~status:200 (Conn.make (req_ ())) "") in
  (finalize_ c).H.body = ""
let%test "custom render wins" =
  let c = make ~render:(fun s -> Some (Printf.sprintf "<h1>%d</h1>" s)) () (Conn.text ~status:404 (Conn.make (req_ ())) "") in
  (finalize_ c).H.body = "<h1>404</h1>"
let%test "default content-type is text/plain" =
  let c = make () (Conn.set_status 500 (Conn.make (req_ ()))) in
  Headers.get (finalize_ c).H.headers "content-type" = Some "text/plain; charset=utf-8"
let%test "custom content-type for branded pages" =
  let c = make ~content_type:"text/html; charset=utf-8" ~render:(fun _ -> Some "<h1>oops</h1>") () (Conn.set_status 500 (Conn.make (req_ ()))) in
  let r = finalize_ c in
  r.H.body = "<h1>oops</h1>" && Headers.get r.H.headers "content-type" = Some "text/html; charset=utf-8"
let%test "the page it writes carries its own content type, over whatever the empty answer had" =
  let c = make ~content_type:"text/html; charset=utf-8" ~render:(fun _ -> Some "<h1>no</h1>") () (Conn.text ~status:403 (Conn.make (req_ ())) "") in
  let r = finalize_ c in
  r.H.body = "<h1>no</h1>" && Headers.get r.H.headers "content-type" = Some "text/html; charset=utf-8"
