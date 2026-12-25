(* The token of a program (RFC 6750). *)

let make ~verify ?(realm = "Restricted") () : Pipeline.t =
 fun c -> match Conn.bearer c with Some token when verify token -> c | _ -> Challenge.answer "Bearer" ~realm c
