(* Where a server listens, and the sockets it does that with. *)

type t = Everywhere | At of Unix.inet_addr list

(* the addresses of a name, such as localhost: that is often one of IPv4 and one of IPv6 *)
let named name =
  let address (found : Unix.addr_info) = match found.ai_addr with Unix.ADDR_INET (address, _) -> Some address | ADDR_UNIX _ -> None in
  Unix.getaddrinfo name "" [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] |> List.filter_map address |> List.sort_uniq compare

let read ~dev = function
  | "" -> Ok (if dev then At [ Unix.inet_addr_loopback ] else Everywhere)
  | host -> (
    match Unix.inet_addr_of_string host with
    | address -> Ok (if address = Unix.inet6_addr_any then Everywhere else At [ address ])
    | exception Failure _ -> (
      match named host with
      | _ :: _ as addresses -> Ok (At addresses)
      | [] -> Error (Printf.sprintf "%s is %S. That has to be an address of this machine, such as 127.0.0.1 or ::1, or a name of one" (Setting.name "HOST") host)))

let wanted_host () = Option.value (Setting.get "HOST") ~default:""
let of_env ~dev = read ~dev (wanted_host ())

let port_of name =
  match Sys.getenv_opt name with
  | None | Some "" -> None
  | Some text -> Some (match int_of_string_opt text with Some port when 0 < port && port < 1 lsl 16 -> Ok port | _ -> Error (Printf.sprintf "%s is %S, and a port is a number from 1 to 65535" name text))

let port ~dev ~tls =
  let usual = Ok (if dev then 4000 else if tls then 443 else 80) in
  match (port_of (Setting.name "PORT"), if dev then None else port_of "PORT") with Some port, _ | None, Some port -> port | None, None -> usual

let plain_port () = Option.value (port_of (Setting.name "HTTP_PORT")) ~default:(Ok 80)

(* ──── the sockets ──── *)

(* So many can wait until they are accepted: all come back at once when a server has begun anew. The system may allow less. *)
let waiting = 1024

(* [beside]: also where another process listens that allows it *)
let bound ~for_both ~beside address port =
  let place = Unix.ADDR_INET (address, port) in
  let socket = Unix.socket ~cloexec:true (Unix.domain_of_sockaddr place) Unix.SOCK_STREAM 0 in
  try
    Unix.setsockopt socket Unix.SO_REUSEADDR true;
    if beside then Unix.setsockopt socket Unix.SO_REUSEPORT true;
    if Unix.is_inet6_addr address then Unix.setsockopt socket Unix.IPV6_ONLY (not for_both);
    Unix.bind socket place;
    socket
  with e -> Unix.close socket; raise e

(* macOS lets a socket for all addresses stand beside those that another program has for some of them. Whoever comes to one of these
   gets the other program, and nobody is told. *)
let make_sure_that_it_is_free port =
  let try_ address =
    match bound ~for_both:false ~beside:false address port with
    | socket -> Unix.close socket
    | exception Unix.Unix_error (e, _, _) when e <> EADDRINUSE -> ()
  in
  List.iter try_ [ Unix.inet_addr_any; Unix.inet_addr_loopback; Unix.inet6_addr_loopback ]

(* one socket for IPv6 and IPv4, or where the system knows no IPv6 one for IPv4 *)
let everywhere ?(bound = bound) ~beside port =
  if not beside then make_sure_that_it_is_free port;
  try bound ~for_both:true ~beside Unix.inet6_addr_any port
  with Unix.Unix_error (e, _, _) when e <> EADDRINUSE && e <> EACCES -> bound ~for_both:false ~beside Unix.inet_addr_any port

let shut sockets = List.iter Unix.close sockets

(* of a name's addresses those that can be had: /etc/hosts may give localhost one of IPv6 where the system has none *)
let at ~beside addresses port =
  let add (sockets, why) address =
    match bound ~for_both:false ~beside address port with
    | socket -> (socket :: sockets, why)
    | exception (Unix.Unix_error (EADDRINUSE, _, _) as taken) -> shut sockets; raise taken
    | exception (Unix.Unix_error _ as why) -> (sockets, Some why)
  in
  match List.fold_left add ([], None) addresses with [], Some why -> raise why | sockets, _ -> List.rev sockets

let listening sockets = try List.iter (fun socket -> Unix.listen socket waiting) sockets; sockets with e -> shut sockets; raise e

let open_ ?(beside = false) ?(set_by = Setting.name "PORT") t ~port =
  match listening (match t with Everywhere -> [ everywhere ~beside port ] | At addresses -> at ~beside addresses port) with
  | sockets -> Ok sockets
  | exception Unix.Unix_error (EADDRINUSE, _, _) -> Error (`Port_in_use port)
  | exception Unix.Unix_error (EACCES, _, _) ->
    Error (`Bad_plan (Printf.sprintf "port %d needs more rights than this user has (on Linux those of root, or cap_net_bind_service). %s=8080 sets another one" port set_by))
  | exception Unix.Unix_error ((EADDRNOTAVAIL | EAFNOSUPPORT), _, _) ->
    Error (`Bad_plan (Printf.sprintf "%s is %S, and that is no address of this machine" (Setting.name "HOST") (wanted_host ())))

(* ──── what is told of them ──── *)

let in_url address = if Unix.is_inet6_addr address then "[" ^ Unix.string_of_inet_addr address ^ "]" else Unix.string_of_inet_addr address

let told socket =
  let at address port = Printf.sprintf "%s:%d" (in_url address) port in
  match Unix.getsockname socket with
  | Unix.ADDR_INET (address, port) when address = Unix.inet6_addr_any -> [ at Unix.inet_addr_any port; at address port ]
  | ADDR_INET (address, port) -> [ at address port ]
  | ADDR_UNIX path -> [ path ]

let host = function
  | At (first :: _ as addresses) when not (List.exists (fun a -> a = Unix.inet_addr_any || a = Unix.inet_addr_loopback) addresses) -> in_url first
  | Everywhere | At _ -> "localhost"
