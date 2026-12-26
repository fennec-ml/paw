(* The token of a program (RFC 6750). *)

let make ~verify ?(realm = "Restricted") () : Pipeline.t =
 fun c -> match Conn.bearer c with Some token when verify token -> c | _ -> Challenge.answer "Bearer" ~realm c

let%fixture req ?(headers = []) path = Http.make_request ~meth:Http.GET ~path ~headers ()
let%fixture resp_of c = Option.value (Conn.resp c) ~default:(Http.text ~status:404 "")
let%fixture ba () = make ~verify:(fun t -> t = "s3cret") ~realm:"API" ()
let%test "valid token declines (passes through)" = not (Conn.answered ((ba ()) (Conn.make (req ~headers:[ ("authorization", "Bearer s3cret") ] "/"))))
let%test "lowercase scheme accepted" = not (Conn.answered ((ba ()) (Conn.make (req ~headers:[ ("authorization", "bearer s3cret") ] "/"))))
let%test "wrong token -> 401" = (resp_of ((ba ()) (Conn.make (req ~headers:[ ("authorization", "Bearer nope") ] "/")))).Http.status = 401
let%test "missing header -> 401" = (resp_of ((ba ()) (Conn.make (req "/")))).Http.status = 401
let%test "non-bearer scheme -> 401" = (resp_of ((ba ()) (Conn.make (req ~headers:[ ("authorization", "Basic abc") ] "/")))).Http.status = 401

let%test_unit "401 carries a Bearer challenge" =
  Hunt_unit.check "www-authenticate present" (Headers.mem (resp_of ((ba ()) (Conn.make (req "/")))).Http.headers "www-authenticate")

let%test "Conn.bearer: the token, whatever the scheme's case; none for another scheme" =
  let tok h = Conn.bearer (Conn.make (req ~headers:[ ("authorization", h) ] "/")) in
  tok "Bearer  abc " = Some "abc" && tok "BEARER x" = Some "x" && tok "Basic Zm9v" = None
  && Conn.bearer (Conn.make (req "/")) = None
