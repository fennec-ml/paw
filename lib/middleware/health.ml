(* Says that the server is there. *)

let make ?(path = "/healthz") ?(status = 200) ?(body = "OK") () : Pipeline.t =
  let path = Paw_path.plain path in
  fun c -> if Conn.path c = path && (Conn.meth c = GET || Conn.meth c = HEAD) then Conn.text ~status c body else c
