(* Recover the real client IP and scheme when the app sits behind a reverse proxy / load balancer.
   Only acts when the transport peer is itself trusted (default: loopback + RFC1918 private + IPv6
   ULA), so a direct client can't forge [X-Forwarded-For]. The client IP is the RIGHTMOST entry that
   isn't a trusted proxy — proxies append the peer they saw, so walking from the right past the known
   proxies lands on the real client and ignores anything a client spoofed on the left. The scheme is
   the (leftmost = original) [X-Forwarded-Proto]. Both are written as conn overrides, so downstream
   {!Conn.remote_ip} / {!Conn.scheme} (and every paw built on them — Force_https, Rate_limit, Logger)
   see the true values. Transparent: never answers; mount it FIRST. *)

(* loopback + RFC1918 private + IPv6 loopback/ULA — the ranges a reverse proxy realistically sits in *)
let default_trusted = Ip.within (List.map Ip.range [ "127.0.0.0/8"; "10.0.0.0/8"; "172.16.0.0/12"; "192.168.0.0/16"; "::1"; "fc00::/7" ])

(* some proxies add the port, which is another one for each connection: 203.0.113.7:51234, [2001:db8::1]:51234 *)
let without_port entry =
  match String.split_on_char ':' entry with
  | [ ip; _ ] -> ip
  | _ -> ( match String.index_opt entry ']' with Some i when entry.[0] = '[' -> String.sub entry 1 (i - 1) | _ -> entry)

(* every X-Forwarded-For entry, left to right, across repeated headers and comma lists *)
let forwarded_entries c header =
  Conn.req_headers c header |> List.concat_map (String.split_on_char ',') |> List.map String.trim |> List.filter (fun s -> s <> "") |> List.map without_port

(* the real client = first non-trusted entry scanning from the right; all-trusted → the leftmost (origin) *)
let client_ip trusted entries =
  match entries with
  | [] -> None
  | _ -> ( match List.find_opt (fun ip -> not (trusted ip)) (List.rev entries) with Some ip -> Some ip | None -> Some (List.hd entries))

let forwarded_proto c header =
  match Conn.req_header c header with
  | None -> None
  | Some v -> ( match String.split_on_char ',' v with first :: _ -> ( let s = String.lowercase_ascii (String.trim first) in if s = "http" || s = "https" then Some s else None) | [] -> None)

let make ?(trusted = default_trusted) ?(for_header = "x-forwarded-for") ?(proto_header = "x-forwarded-proto") () : Pipeline.t =
 fun c ->
  (* whoever comes over a socket that is a file has no address, and is on this machine *)
  match Option.value (Conn.req c).Http.remote_ip ~default:"127.0.0.1" with
  | peer when trusted peer ->
    let c = match client_ip trusted (forwarded_entries c for_header) with Some ip -> Conn.override_remote_ip c ip | None -> c in
    let c = match forwarded_proto c proto_header with Some s -> Conn.override_scheme c s | None -> c in
    c
  | _ -> c
