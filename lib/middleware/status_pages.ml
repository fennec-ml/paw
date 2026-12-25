(* Words for an error that has none. *)

let make ?(content_type = "text/plain; charset=utf-8") ?(render = fun (_ : int) -> None) () : Pipeline.t =
  let fill r =
    if r.Http.status < 400 || r.Http.body <> "" then r
    else
      let body = match render r.status with Some page -> page | None -> Printf.sprintf "%d %s" r.status (Http.reason_phrase r.status) in
      { r with body; headers = Headers.put r.headers "content-type" content_type }
  in
  fun c -> Conn.before_send c fill
