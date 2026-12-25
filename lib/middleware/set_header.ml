(* Headers for all answers. *)

let make headers : Pipeline.t =
  let add r = List.fold_left (fun r (name, value) -> if Headers.mem r.Http.headers name then r else { r with Http.headers = (name, value) :: r.headers }) r headers in
  fun c -> Conn.before_send c add
