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

let current c = Conn.get c key
