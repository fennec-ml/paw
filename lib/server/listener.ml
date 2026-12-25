(* Where a server listens, and the sockets it does that with. *)

type t = Everywhere | At of Unix.inet_addr list | Socket of string (* a file *)

(* the addresses of a name, such as localhost: that is often one of IPv4 and one of IPv6 *)
let named name =
  let address (found : Unix.addr_info) = match found.ai_addr with Unix.ADDR_INET (address, _) -> Some address | ADDR_UNIX _ -> None in
  Unix.getaddrinfo name "" [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ] |> List.filter_map address |> List.sort_uniq compare

let read ~dev = function
  | "" -> Ok (if dev then At [ Unix.inet_addr_loopback ] else Everywhere)
  | host when String.starts_with ~prefix:"unix:" host ->
    let path = String.sub host 5 (String.length host - 5) in
    if String.starts_with ~prefix:"/" path then Ok (Socket path) else Error (Printf.sprintf "%s is %S. A socket has a whole path, as in unix:/run/app.sock" (Setting.name "HOST") host)
  | host -> (
    match Unix.inet_addr_of_string host with
    | address -> Ok (if address = Unix.inet6_addr_any then Everywhere else At [ address ])
    | exception Failure _ -> (
      match named host with
      | _ :: _ as addresses -> Ok (At addresses)
      | [] -> Error (Printf.sprintf "%s is %S. That has to be an address of this machine, such as 127.0.0.1 or ::1, a name of one, or unix:/path/of/a/socket" (Setting.name "HOST") host)))

let is_file = function Socket _ -> true | Everywhere | At _ -> false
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

(* The file of a server that is gone is still there, and nobody else can have its name until it is removed. *)
let in_file path =
  let place = Unix.ADDR_UNIX path in
  let answers () =
    let socket = Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0 in
    Fun.protect ~finally:(fun () -> Unix.close socket) (fun () -> match Unix.connect socket place with () -> true | exception Unix.Unix_error _ -> false)
  in
  (match Unix.lstat path with
   | { st_kind = S_SOCK; _ } -> if answers () then raise (Unix.Unix_error (EADDRINUSE, "bind", path)) else Unix.unlink path
   | _ -> raise (Unix.Unix_error (EEXIST, "bind", path))
   | exception Unix.Unix_error (ENOENT, _, _) -> ());
  let socket = Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0 in
  try
    Unix.bind socket place;
    (* the proxy is often another user. Who may come is said by the folder. *)
    Unix.chmod path 0o666;
    socket
  with e -> Unix.close socket; raise e

let listening sockets = try List.iter (fun socket -> Unix.listen socket waiting) sockets; sockets with e -> shut sockets; raise e

let open_ ?(beside = false) ?(set_by = Setting.name "PORT") t ~port =
  match
    listening (match t with Everywhere -> [ everywhere ~beside port ] | At addresses -> at ~beside addresses port | Socket path -> [ in_file path ])
  with
  | sockets -> Ok sockets
  | exception Unix.Unix_error (EADDRINUSE, _, _) when is_file t ->
    Error (`Bad_plan (Printf.sprintf "%s is %S, and another server listens there" (Setting.name "HOST") (wanted_host ())))
  | exception Unix.Unix_error (why, _, _) when is_file t ->
    Error (`Bad_plan (Printf.sprintf "%s is %S, and no socket can be made there: %s" (Setting.name "HOST") (wanted_host ()) (Unix.error_message why)))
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
  | ADDR_UNIX path -> [ "unix:" ^ path ]

let host = function
  | At (first :: _ as addresses) when not (List.exists (fun a -> a = Unix.inet_addr_any || a = Unix.inet_addr_loopback) addresses) -> in_url first
  | Everywhere | At _ | Socket _ -> "localhost"

(* ---- sockets of others ---- *)

external as_file : int -> Unix.file_descr = "%identity"

(* systemd passes them on from number 3, and says to whom: a program that this one starts is not meant. *)
let given () =
  let number name = Option.bind (Sys.getenv_opt name) Headers.number in
  match (number "LISTEN_PID", number "LISTEN_FDS") with
  | Some pid, Some many when pid = Unix.getpid () ->
    Unix.putenv "LISTEN_PID" "";
    let sockets = List.init (min many 1000) (fun i -> as_file (3 + i)) in
    List.iter Unix.set_close_on_exec sockets;
    sockets
  | _ -> []

(* Only the file that is ours: another server may have made one of the same name by now. *)
let file_of = function
  | Everywhere | At _ -> None
  | Socket path -> ( match Unix.lstat path with { st_dev; st_ino; _ } -> Some (path, st_dev, st_ino) | exception Unix.Unix_error _ -> None)

let remove_file t file = match file with Some (path, _, _) when file_of t = file -> ( try Unix.unlink path with Unix.Unix_error _ -> ()) | _ -> ()
