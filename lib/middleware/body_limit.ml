(* Per-route request-body size limit — answer 413 when the body exceeds [max_bytes], before the
   handler touches it. The server already enforces a global hard cap (so an attacker can't make it
   buffer unbounded); this is the tighter, per-endpoint logical limit (e.g. 64 KB for a JSON API). *)

let make ~(max_bytes : int) () : Pipeline.t =
 fun c -> if String.length (Conn.req c).Http.body > max_bytes then Conn.text ~status:413 c "Payload Too Large" else c
