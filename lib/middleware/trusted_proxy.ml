(* Who a client is behind a proxy, and how they came to it. *)

let default_trusted = Ip.within (List.map Ip.range [ "127.0.0.0/8"; "10.0.0.0/8"; "172.16.0.0/12"; "192.168.0.0/16"; "::1"; "fc00::/7" ])

(* some proxies add the port, which is another one for each connection: 203.0.113.7:51234, [2001:db8::1]:51234 *)
let without_port entry =
  match String.split_on_char ':' entry with
  | [ ip; _ ] -> ip
  | _ -> ( match String.index_opt entry ']' with Some i when entry.[0] = '[' -> String.sub entry 1 (i - 1) | _ -> entry)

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
