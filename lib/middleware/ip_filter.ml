(* Only for some addresses. A rule that is none is refused at once: of [deny] nobody would notice that it keeps nobody out. *)

let is_from ranges =
  let is_there = Ip.within (List.map Ip.range ranges) in
  fun c -> Option.fold (Conn.remote_ip c) ~none:false ~some:is_there

let forbidden c = Conn.text ~status:403 c "Forbidden"
let allow ranges : Pipeline.t = let is_known = is_from ranges in fun c -> if is_known c then c else forbidden c
let deny ranges : Pipeline.t = let is_known = is_from ranges in fun c -> if is_known c then forbidden c else c
