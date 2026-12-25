(* A form of HTML knows GET and POST only. *)

let make ?(field = "_method") ?(header = "x-http-method-override") () : Pipeline.t =
 fun c ->
  if Conn.meth c <> POST then c
  else
    let meant = match Conn.req_header c header with Some meth -> Some meth | None -> Conn.body_param c field in
    match Option.map String.uppercase_ascii meant with
    | Some (("PUT" | "PATCH" | "DELETE") as meth) -> Conn.override_method c (Http.meth_of_string meth)
    | _ -> c
