(* Trusted_proxy. *)
open Trusted_proxy

module H = Http

let conn_ ?(peer = "127.0.0.1") ?(headers = []) () = Conn.make (H.make_request ~meth:H.GET ~path:"/" ~remote_ip:(Some peer) ~headers ())

let%test "trusted peer: single XFF entry becomes the client IP" =
  Conn.remote_ip (make () (conn_ ~headers:[ ("x-forwarded-for", "203.0.113.7") ] ())) = Some "203.0.113.7"
let%test "untrusted peer: XFF is ignored (no spoofing)" =
  Conn.remote_ip (make () (conn_ ~peer:"203.0.113.9" ~headers:[ ("x-forwarded-for", "10.0.0.1") ] ())) = Some "203.0.113.9"
let%test "spoofed leftmost is skipped; rightmost-untrusted wins" =
  (* client sent a fake, proxy appended the real client: 'fake, real-client' *)
  Conn.remote_ip (make () (conn_ ~headers:[ ("x-forwarded-for", "1.2.3.4, 203.0.113.7") ] ())) = Some "203.0.113.7"
let%test "chain of trusted proxies is walked past to the client" =
  Conn.remote_ip (make () (conn_ ~headers:[ ("x-forwarded-for", "203.0.113.7, 10.0.0.2, 10.0.0.3") ] ())) = Some "203.0.113.7"
let%test "all-trusted chain falls back to the leftmost (origin)" =
  Conn.remote_ip (make () (conn_ ~headers:[ ("x-forwarded-for", "10.0.0.2, 10.0.0.3") ] ())) = Some "10.0.0.2"
let%test "X-Forwarded-Proto rewrites the scheme" =
  Conn.scheme (make () (conn_ ~headers:[ ("x-forwarded-proto", "https") ] ())) = "https"
let%test "untrusted peer: scheme is left alone" =
  Conn.scheme (make () (conn_ ~peer:"203.0.113.9" ~headers:[ ("x-forwarded-proto", "https") ] ())) = "http"
let%test "no XFF: remote_ip stays the transport peer" =
  Conn.remote_ip (make () (conn_ ~peer:"10.0.0.5" ())) = Some "10.0.0.5"
let%test "a port that a proxy adds is no part of the address" =
  List.map without_port [ "203.0.113.7:51234"; "[2001:db8::1]:443"; "[2001:db8::1]"; "2001:db8::1"; "203.0.113.7"; "[" ]
  = [ "203.0.113.7"; "2001:db8::1"; "2001:db8::1"; "2001:db8::1"; "203.0.113.7"; "[" ]
let%test "a trusted proxy is one however its address is written, and what only looks like an address is none" =
  List.for_all default_trusted [ "::ffff:10.0.0.1"; "FD00::1"; "::1" ] && not (List.exists default_trusted [ "10.example.com"; "fdx"; "2001:db8::1"; "unknown" ])
let%test "172.16/12 is trusted, 172.32 is not" = default_trusted "172.16.0.1" && default_trusted "172.31.255.1" && not (default_trusted "172.32.0.1")
let%test "custom trusted predicate" =
  Conn.remote_ip (make ~trusted:(fun ip -> ip = "198.51.100.1") () (conn_ ~peer:"198.51.100.1" ~headers:[ ("x-forwarded-for", "203.0.113.7") ] ())) = Some "203.0.113.7"

let%test "a proxy that comes over a Unix socket is on this machine" =
  let c () = Conn.make (H.make_request ~meth:H.GET ~path:"/" ~headers:[ ("x-forwarded-for", "203.0.113.7") ] ()) in
  Conn.remote_ip (make () (c ())) = Some "203.0.113.7" && Conn.remote_ip (make ~trusted:(fun _ -> false) () (c ())) = None
