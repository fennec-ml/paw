(* Who a client is behind a proxy, and how they came to it. *)

let default_trusted = Ip.within (List.map Ip.range [ "127.0.0.0/8"; "10.0.0.0/8"; "172.16.0.0/12"; "192.168.0.0/16"; "::1"; "fc00::/7" ])
let%test "a trusted proxy is one however its address is written, and what only looks like an address is none" =
  List.for_all default_trusted [ "::ffff:10.0.0.1"; "FD00::1"; "::1" ] && not (List.exists default_trusted [ "10.example.com"; "fdx"; "2001:db8::1"; "unknown" ])

let%test "172.16/12 is trusted, 172.32 is not" = default_trusted "172.16.0.1" && default_trusted "172.31.255.1" && not (default_trusted "172.32.0.1")

(* some proxies add the port, which is another one for each connection: 203.0.113.7:51234, [2001:db8::1]:51234 *)
let without_port entry =
  match String.split_on_char ':' entry with
  | [ ip; _ ] -> ip
  | _ -> ( match String.index_opt entry ']' with Some i when entry.[0] = '[' -> String.sub entry 1 (i - 1) | _ -> entry)

let%test "a port that a proxy adds is no part of the address" =
  List.map without_port [ "203.0.113.7:51234"; "[2001:db8::1]:443"; "[2001:db8::1]"; "2001:db8::1"; "203.0.113.7"; "[" ]
  = [ "203.0.113.7"; "2001:db8::1"; "2001:db8::1"; "2001:db8::1"; "203.0.113.7"; "[" ]

let entries c header =
  Conn.req_headers c header |> List.concat_map (String.split_on_char ',') |> List.map String.trim |> List.filter (( <> ) "") |> List.map without_port

(* Each proxy adds the address that has come to it at the end. So the last one that is no proxy of ours is the client, and what stands before that is
   only what the client says. If all are ours, it is the first. *)
let client ~trusted entries = match List.find_opt (fun ip -> not (trusted ip)) (List.rev entries) with Some ip -> Some ip | None -> List.nth_opt entries 0

let scheme c header =
  match Option.map (fun all -> String.lowercase_ascii (String.trim (List.hd (String.split_on_char ',' all)))) (Conn.req_header c header) with
  | Some ("http" | "https") as scheme -> scheme
  | _ -> None

let make ?(trusted = default_trusted) ?(for_header = "x-forwarded-for") ?(proto_header = "x-forwarded-proto") () : Pipeline.t =
 fun c ->
  (* whoever comes over a socket that is a file has no address, and is on this machine *)
  if not (trusted (Option.value (Conn.req c).remote_ip ~default:"127.0.0.1")) then c
  else
    let c = Option.fold (client ~trusted (entries c for_header)) ~none:c ~some:(Conn.override_remote_ip c) in
    Option.fold (scheme c proto_header) ~none:c ~some:(Conn.override_scheme c)

let%fixture conn ?(peer = "127.0.0.1") ?(headers = []) () = Conn.make (Http.make_request ~meth:Http.GET ~path:"/" ~remote_ip:(Some peer) ~headers ())

let%test "trusted peer: single XFF entry becomes the client IP" =
  Conn.remote_ip (make () (conn ~headers:[ ("x-forwarded-for", "203.0.113.7") ] ())) = Some "203.0.113.7"

let%test "untrusted peer: XFF is ignored (no spoofing)" =
  Conn.remote_ip (make () (conn ~peer:"203.0.113.9" ~headers:[ ("x-forwarded-for", "10.0.0.1") ] ())) = Some "203.0.113.9"

let%test "spoofed leftmost is skipped; rightmost-untrusted wins" =
  (* client sent a fake, proxy appended the real client: 'fake, real-client' *)
  Conn.remote_ip (make () (conn ~headers:[ ("x-forwarded-for", "1.2.3.4, 203.0.113.7") ] ())) = Some "203.0.113.7"

let%test "chain of trusted proxies is walked past to the client" =
  Conn.remote_ip (make () (conn ~headers:[ ("x-forwarded-for", "203.0.113.7, 10.0.0.2, 10.0.0.3") ] ())) = Some "203.0.113.7"

let%test "all-trusted chain falls back to the leftmost (origin)" =
  Conn.remote_ip (make () (conn ~headers:[ ("x-forwarded-for", "10.0.0.2, 10.0.0.3") ] ())) = Some "10.0.0.2"

let%test "X-Forwarded-Proto rewrites the scheme" =
  Conn.scheme (make () (conn ~headers:[ ("x-forwarded-proto", "https") ] ())) = "https"

let%test "untrusted peer: scheme is left alone" =
  Conn.scheme (make () (conn ~peer:"203.0.113.9" ~headers:[ ("x-forwarded-proto", "https") ] ())) = "http"

let%test "no XFF: remote_ip stays the transport peer" =
  Conn.remote_ip (make () (conn ~peer:"10.0.0.5" ())) = Some "10.0.0.5"

let%test "custom trusted predicate" =
  Conn.remote_ip (make ~trusted:(fun ip -> ip = "198.51.100.1") () (conn ~peer:"198.51.100.1" ~headers:[ ("x-forwarded-for", "203.0.113.7") ] ())) = Some "203.0.113.7"

let%test "a proxy that comes over a Unix socket is on this machine" =
  let c () = Conn.make (Http.make_request ~meth:Http.GET ~path:"/" ~headers:[ ("x-forwarded-for", "203.0.113.7") ] ()) in
  Conn.remote_ip (make () (c ())) = Some "203.0.113.7" && Conn.remote_ip (make ~trusted:(fun _ -> false) () (c ())) = None
