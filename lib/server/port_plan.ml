(* Which port is whose in development. *)

type t = { base : int; count : int; alone : bool }

let of_base ?(alone = false) ~base ~count () =
  let alone = alone && count = 1 in
  if base < 1 || base > 65535 then Error (Printf.sprintf "base port %d is out of range (1..65535)" base)
  else if count < 0 then Error (Printf.sprintf "endpoint count %d is negative" count)
  else if (not alone) && base + count > 65535 then Error (Printf.sprintf "%d endpoints from base %d would need port %d, past 65535. Pick a lower --port" count base (base + count))
  else Ok { base; count; alone }

let gateway t = t.base
let is_alone t = t.alone
let endpoint_port t ~index = if t.alone then t.base else t.base + 1 + index
let count t = t.count
