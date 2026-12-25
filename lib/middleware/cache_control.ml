(* How long an answer may be kept. *)

let make directive = Set_header.make [ ("Cache-Control", directive) ]
