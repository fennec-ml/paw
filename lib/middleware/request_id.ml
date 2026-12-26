(* One id for all that is said of a request, here and in the servers behind this one. *)

(* no two processes have the same one, and the number is another one each time, in whatever domain *)
let prefix = Token.fresh ()
let count = Atomic.make 0
let key : string Assigns.key = Assigns.key "paw.request_id"

(* what a client sends stands in the log and in the answer *)
let is_harmless id = id <> "" && String.length id <= 128 && String.for_all (fun c -> c >= ' ' && c < '\127') id

let make ?(header = "x-request-id") () : Pipeline.t =
 fun c ->
  let id =
    match Conn.req_header c header with
    | Some id when is_harmless id -> id
    | _ -> prefix ^ "-" ^ string_of_int (Atomic.fetch_and_add count 1)
  in
  Conn.set_header (Conn.assign c key id) header id

let%fixture req ?(headers = []) path = Http.make_request ~meth:Http.GET ~path ~headers ()

let%test_unit "sets the response header" =
  let c = make () (Conn.make (req "/")) in
  let has = match Conn.resp (Conn.text c "x") with
    | Some r -> Headers.mem r.Http.headers "x-request-id"
    | None -> false in
  Hunt_unit.check "response header present" has

let current c = Conn.get c key
let%test "sets the assign" =
  let c = make () (Conn.make (req "/")) in
  current c <> None

let%test "reuses an inbound id" =
  let c2 = make () (Conn.make (req ~headers:[ ("X-Request-Id", "abc123") ] "/")) in
  current c2 = Some "abc123"

let%test "minted request ids are unique" =
  let id_of c = Option.value (current c) ~default:"" in
  let a = id_of (make () (Conn.make (req "/"))) in
  let b = id_of (make () (Conn.make (req "/"))) in
  a <> "" && a <> b

let%test "control-char inbound id rejected (minted instead)" =
  let id_of c = Option.value (current c) ~default:"" in
  let ctrl = id_of (make () (Conn.make (req ~headers:[ ("X-Request-Id", "bad\r\nInjected: 1") ] "/"))) in
  ctrl <> "" && ctrl <> "bad\r\nInjected: 1"

let%test "over-long inbound id rejected" =
  let id_of c = Option.value (current c) ~default:"" in
  let long = String.make 200 'a' in
  let lc = id_of (make () (Conn.make (req ~headers:[ ("X-Request-Id", long) ] "/"))) in
  lc <> long
