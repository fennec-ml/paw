(* Request_id. *)
open Request_id

let req_ ?(headers = []) path = Http.make_request ~meth:Http.GET ~path ~headers ()

let%test "sets the assign" =
  let c = make () (Conn.make (req_ "/")) in
  current c <> None

let%test_unit "sets the response header" =
  let c = make () (Conn.make (req_ "/")) in
  let has = match Conn.resp (Conn.text c "x") with
    | Some r -> Headers.mem r.Http.headers "x-request-id"
    | None -> false in
  Hunt_unit.check "response header present" has

let%test "reuses an inbound id" =
  let c2 = make () (Conn.make (req_ ~headers:[ ("X-Request-Id", "abc123") ] "/")) in
  current c2 = Some "abc123"

let%test "minted request ids are unique" =
  let id_of c = Option.value (current c) ~default:"" in
  let a = id_of (make () (Conn.make (req_ "/"))) in
  let b = id_of (make () (Conn.make (req_ "/"))) in
  a <> "" && a <> b

let%test "control-char inbound id rejected (minted instead)" =
  let id_of c = Option.value (current c) ~default:"" in
  let ctrl = id_of (make () (Conn.make (req_ ~headers:[ ("X-Request-Id", "bad\r\nInjected: 1") ] "/"))) in
  ctrl <> "" && ctrl <> "bad\r\nInjected: 1"

let%test "over-long inbound id rejected" =
  let id_of c = Option.value (current c) ~default:"" in
  let long = String.make 200 'a' in
  let lc = id_of (make () (Conn.make (req_ ~headers:[ ("X-Request-Id", long) ] "/"))) in
  lc <> long
