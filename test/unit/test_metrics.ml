(* Metrics. *)
open Metrics
module H = Http

let req_ ?(meth = H.GET) path = H.make_request ~meth ~path ()
let finalize_ c = Conn.apply_before_send c (Option.value (Conn.resp c) ~default:(H.text ~status:404 ""))

let%test "reports method/path/status at send" =
  let seen = ref None in
  let mp = make (fun ~meth ~path ~status ~duration_ms:_ -> seen := Some (meth, path, status)) in
  let c = mp (Conn.make (req_ ~meth:H.POST "/m")) in
  let c = Conn.text ~status:201 c "ok" in
  let _ = finalize_ c in
  !seen = Some ("POST", "/m", 201)
