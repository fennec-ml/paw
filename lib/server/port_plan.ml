(* Which port is whose in development. *)

type t = { base : int; count : int }

let of_base ~base ~count =
  if base < 1 || base > 65535 then Error (Printf.sprintf "base port %d is out of range (1..65535)" base)
  else if count < 0 then Error (Printf.sprintf "endpoint count %d is negative" count)
  else if count > 1 && base + count > 65535 then Error (Printf.sprintf "%d endpoints from base %d would need port %d, past 65535. Pick a lower --port" count base (base + count))
  else Ok { base; count }

let gateway t = t.base
(* one that is alone needs no door behind the shared one *)
let endpoint_port t ~index = if t.count = 1 then t.base else t.base + 1 + index
let count t = t.count
