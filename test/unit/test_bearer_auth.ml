(* Bearer_auth. *)
open Bearer_auth

module H_ = Http
module Headers_ = Headers
let req_ ?(headers = []) path = H_.make_request ~meth:H_.GET ~path ~headers ()
let resp_of_ c = Option.value (Conn.resp c) ~default:(H_.text ~status:404 "")
let ba_ = make ~verify:(fun t -> t = "s3cret") ~realm:"API" ()

let%test "valid token declines (passes through)" = not (Conn.answered (ba_ (Conn.make (req_ ~headers:[ ("authorization", "Bearer s3cret") ] "/"))))
let%test "lowercase scheme accepted" = not (Conn.answered (ba_ (Conn.make (req_ ~headers:[ ("authorization", "bearer s3cret") ] "/"))))
let%test "wrong token -> 401" = (resp_of_ (ba_ (Conn.make (req_ ~headers:[ ("authorization", "Bearer nope") ] "/")))).H_.status = 401
let%test "missing header -> 401" = (resp_of_ (ba_ (Conn.make (req_ "/")))).H_.status = 401
let%test "non-bearer scheme -> 401" = (resp_of_ (ba_ (Conn.make (req_ ~headers:[ ("authorization", "Basic abc") ] "/")))).H_.status = 401
let%test_unit "401 carries a Bearer challenge" =
  Hunt_unit.check "www-authenticate present" (Headers_.mem (resp_of_ (ba_ (Conn.make (req_ "/")))).H_.headers "www-authenticate")

let%test "Conn.bearer: the token, whatever the scheme's case; none for another scheme" =
  let tok h = Conn.bearer (Conn.make (req_ ~headers:[ ("authorization", h) ] "/")) in
  tok "Bearer  abc " = Some "abc" && tok "BEARER x" = Some "x" && tok "Basic Zm9v" = None
  && Conn.bearer (Conn.make (req_ "/")) = None
