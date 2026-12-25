(* See http_parse_stubs.c. *)

external parse : Bigstringaf.t -> int -> int -> int array -> int -> int = "paw_http_parse" [@@noalloc]

let incomplete = -1
let malformed = -2
let too_many = -3

let max_headers = 100
let make_out () = Array.make (7 + (4 * max_headers)) 0
