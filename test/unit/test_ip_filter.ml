(* Ip_filter. *)
open Ip_filter

module H = Http

let conn_ ?ip () = Conn.make (H.make_request ~meth:H.GET ~path:"/" ~remote_ip:ip ())
let blocked c = match Conn.resp c with Some r -> r.H.status = 403 | None -> false
let passed c = Conn.resp c = None

let%test "allow: exact IP passes" = passed (allow [ "203.0.113.7" ] (conn_ ~ip:"203.0.113.7" ()))
let%test "allow: a non-listed IP is 403" = blocked (allow [ "203.0.113.7" ] (conn_ ~ip:"203.0.113.8" ()))
let%test "allow: an IPv4 /24 matches inside" = passed (allow [ "192.168.1.0/24" ] (conn_ ~ip:"192.168.1.55" ()))
let%test "allow: outside the /24 is 403" = blocked (allow [ "192.168.1.0/24" ] (conn_ ~ip:"192.168.2.1" ()))
let%test "allow: a /8 matches broadly" = passed (allow [ "10.0.0.0/8" ] (conn_ ~ip:"10.255.3.9" ()))
let%test "allow: a /32 is a single host" = passed (allow [ "1.2.3.4/32" ] (conn_ ~ip:"1.2.3.4" ())) && blocked (allow [ "1.2.3.4/32" ] (conn_ ~ip:"1.2.3.5" ()))
let%test "allow: IPv6 exact passes" = passed (allow [ "::1" ] (conn_ ~ip:"::1" ()))
let%test "deny: a network of IPv6" = let f = deny [ "2001:db8::/32" ] in blocked (f (conn_ ~ip:"2001:db8:7::1" ())) && passed (f (conn_ ~ip:"2001:db9::1" ()))
let%test "a rule that is none is refused when the paw is made, and does not let everybody pass" =
  let refused make = match (make [ "10.0.0.0/8"; "10.1.0.0/" ] : Pipeline.t) with exception Invalid_argument _ -> true | (_ : Pipeline.t) -> false in
  refused deny && refused allow
let%test "allow: an unknown peer fails closed (blocked)" = blocked (allow [ "10.0.0.0/8" ] (conn_ ()))
let%test "deny: a listed IP is 403" = blocked (deny [ "10.0.0.0/8" ] (conn_ ~ip:"10.1.2.3" ()))
let%test "deny: an unlisted IP passes" = passed (deny [ "10.0.0.0/8" ] (conn_ ~ip:"203.0.113.7" ()))
let%test "deny: an unknown peer fails open (passes)" = passed (deny [ "10.0.0.0/8" ] (conn_ ()))
let%test "allow: mixed exact + CIDR" = let f = allow [ "203.0.113.7"; "10.0.0.0/8" ] in passed (f (conn_ ~ip:"10.9.9.9" ())) && passed (f (conn_ ~ip:"203.0.113.7" ())) && blocked (f (conn_ ~ip:"8.8.8.8" ()))
