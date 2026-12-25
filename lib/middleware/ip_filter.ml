(* Allow or deny a request by client IP — for locking an admin/internal endpoint to known networks, or
   restricting a webhook to its sender's IP ranges. Rules are addresses or ranges of IPv4 and IPv6 ({!Ip.range});
   [allow] passes only matching clients (everything else 403), [deny] blocks matching clients (everything else
   passes). Reads {!Conn.remote_ip}, so mount {!Trusted_proxy} first to filter the REAL client behind a reverse
   proxy. A request with no known peer IP fails closed for [allow] (blocked) and open for [deny] (passes). A rule
   that is none is refused when the paw is made: of [deny] nobody would notice that it blocks nobody. *)

let allow (ips : string list) : Pipeline.t =
  let matches = Ip.within (List.map Ip.range ips) in
  fun c -> ( match Conn.remote_ip c with Some ip when matches ip -> c | _ -> Conn.text ~status:403 c "Forbidden")

let deny (ips : string list) : Pipeline.t =
  let matches = Ip.within (List.map Ip.range ips) in
  fun c -> ( match Conn.remote_ip c with Some ip when matches ip -> Conn.text ~status:403 c "Forbidden" | _ -> c)
