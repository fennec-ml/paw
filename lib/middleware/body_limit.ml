(* The limit of a body for a part of the app. *)

let make ~max_bytes () : Pipeline.t = fun c -> Conn.limit_body c max_bytes
