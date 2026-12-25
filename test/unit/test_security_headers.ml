(* Security_headers. *)
open Security_headers
module H = Http

module Headers_ = Headers
let req_ path = H.make_request ~meth:H.GET ~path ()
let finalize_ c = Conn.apply_before_send c (Option.value (Conn.resp c) ~default:(H.text ~status:404 ""))

let%test_unit "default nosniff + extra CSP + extra X-Frame-Options" =
  let sh = make ~extra:[ ("Content-Security-Policy", "default-src 'self'"); ("X-Frame-Options", "DENY") ] () in
  let r = finalize_ (Conn.text (sh (Conn.make (req_ "/"))) "x") in
  Hunt_unit.check "nosniff present" (Headers_.get r.H.headers "x-content-type-options" = Some "nosniff");
  Hunt_unit.check "extra CSP added" (Headers_.get r.H.headers "content-security-policy" = Some "default-src 'self'");
  Hunt_unit.check "extra overrides X-Frame-Options" (Headers_.get r.H.headers "x-frame-options" = Some "DENY")

let%test "default nosniff present" =
  let sh = make () in
  let r = finalize_ (Conn.text (sh (Conn.make (req_ "/"))) "x") in
  Headers_.get r.H.headers "x-content-type-options" = Some "nosniff"

let%test "extra CSP added" =
  let sh = make ~extra:[ ("Content-Security-Policy", "default-src 'self'") ] () in
  let r = finalize_ (Conn.text (sh (Conn.make (req_ "/"))) "x") in
  Headers_.get r.H.headers "content-security-policy" = Some "default-src 'self'"
