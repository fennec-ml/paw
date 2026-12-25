(* Listener. *)
open Listener

let port_of socket = match Unix.getsockname socket with Unix.ADDR_INET (_, port) -> port | ADDR_UNIX _ -> 0

let six = Unix.inet_addr_of_string

let%test "by itself a server in production listens at every address, and one in development only for this machine" =
  read ~dev:false "" = Ok Everywhere && read ~dev:true "" = Ok (At [ Unix.inet_addr_loopback ])

let%test "PAW_HOST is an address, or a name of some" =
  read ~dev:true "::" = Ok Everywhere
  && read ~dev:true "0::0" = Ok Everywhere
  && read ~dev:true "0.0.0.0" = Ok (At [ Unix.inet_addr_any ])
  && read ~dev:false "fd00::7" = Ok (At [ six "fd00::7" ])
  && match read ~dev:false "localhost" with Ok (At addresses) -> List.mem Unix.inet_addr_loopback addresses | _ -> false

let%test "what is neither is told, and not taken for everywhere" =
  read ~dev:false "10.0.0.0/8" = Error {|PAW_HOST is "10.0.0.0/8". That has to be an address of this machine, such as 127.0.0.1 or ::1, a name of one, or unix:/path/of/a/socket|}

let%test "the port: PAW_PORT, in production else PORT, else the usual one" =
  Support.with_env [ ("PAW_PORT", ""); ("PORT", "") ] (fun () -> port ~dev:true ~tls:false = Ok 4000 && port ~dev:false ~tls:false = Ok 80 && port ~dev:false ~tls:true = Ok 443)
  && Support.with_env [ ("PAW_PORT", ""); ("PORT", "5000") ] (fun () -> port ~dev:true ~tls:false = Ok 4000 && port ~dev:false ~tls:true = Ok 5000)
  && Support.with_env [ ("PAW_PORT", "8080"); ("PORT", "5000") ] (fun () -> port ~dev:true ~tls:true = Ok 8080 && port ~dev:false ~tls:false = Ok 8080)

let%test "what is no port is told, and not taken for none" =
  Support.with_env [ ("PAW_PORT", "808O"); ("PORT", "") ] (fun () -> port ~dev:false ~tls:false = Error {|PAW_PORT is "808O", and a port is a number from 1 to 65535|})
  && Support.with_env [ ("PAW_PORT", ""); ("PORT", "0") ] (fun () -> Result.is_error (port ~dev:false ~tls:false))

let beside_a_stranger address test =
  let stranger = bound ~for_both:false ~beside:false address 0 in
  Unix.listen stranger 1;
  Fun.protect ~finally:(fun () -> Unix.close stranger) (fun () -> test (port_of stranger))

let%test_unit "a port is taken when another program has it for some addresses only" =
  let is_taken port = match open_ Everywhere ~port with Ok sockets -> shut sockets; false | Error why -> why = `Port_in_use port in
  List.iter (fun address -> Hunt_unit.check (in_url address) (beside_a_stranger address is_taken)) [ Unix.inet_addr_any; Unix.inet_addr_loopback; Unix.inet6_addr_loopback; Unix.inet6_addr_any ]

let opened_ t test =
  match open_ t ~port:0 with Ok sockets -> Fun.protect ~finally:(fun () -> shut sockets) (fun () -> test sockets) | Error _ -> false

let%test "everywhere is every address of IPv4 and of IPv6" =
  opened_ Everywhere (fun sockets ->
      let port = port_of (List.hd sockets) in
      let comes address =
        let client = Unix.socket ~cloexec:true (Unix.domain_of_sockaddr (ADDR_INET (address, 0))) Unix.SOCK_STREAM 0 in
        Fun.protect ~finally:(fun () -> Unix.close client) (fun () -> Unix.connect client (ADDR_INET (address, port)); true)
      in
      comes Unix.inet_addr_loopback && comes Unix.inet6_addr_loopback && List.concat_map told sockets = [ Printf.sprintf "0.0.0.0:%d" port; Printf.sprintf "[::]:%d" port ])

let%test "a system without IPv6 has every address of IPv4" =
  let without_ipv6 ~for_both ~beside address port = if Unix.is_inet6_addr address then raise (Unix.Unix_error (EAFNOSUPPORT, "socket", "")) else bound ~for_both ~beside address port in
  let socket = everywhere ~bound:without_ipv6 ~beside:false 0 in
  Fun.protect ~finally:(fun () -> Unix.close socket) (fun () -> told socket = [ Printf.sprintf "0.0.0.0:%d" (port_of socket) ])

let%test "one address is one, and of a name's addresses those count that there are" =
  opened_ (At [ Unix.inet_addr_loopback ]) (fun sockets -> List.concat_map told sockets = [ Printf.sprintf "127.0.0.1:%d" (port_of (List.hd sockets)) ])
  && opened_ (At [ six "192.0.2.1"; Unix.inet_addr_loopback ]) (fun sockets -> List.length sockets = 1)

let%test "an address of another machine is told" =
  Support.with_env [ ("PAW_HOST", "192.0.2.1") ] (fun () -> open_ (At [ six "192.0.2.1" ]) ~port:0 = Error (`Bad_plan {|PAW_HOST is "192.0.2.1", and that is no address of this machine|}))

let%test "the host of a url that reaches it" =
  List.map host [ Everywhere; At [ Unix.inet_addr_any ]; At [ Unix.inet6_addr_loopback; Unix.inet_addr_loopback ]; At [ six "192.168.1.5" ]; At [ six "fd00::7" ] ]
  = [ "localhost"; "localhost"; "localhost"; "192.168.1.5"; "[fd00::7]" ]

let%test_unit "a socket that is a file" =
  let folder = Filename.temp_dir "paw" "" in
  let path = Filename.concat folder "app.sock" in
  let refused what words = function Error (`Bad_plan why) -> Hunt_unit.check (what ^ ": " ^ why) (Support.contains why words) | _ -> Hunt_unit.check what false in
  Fun.protect ~finally:(fun () -> (try Unix.unlink path with Unix.Unix_error _ -> ()); Unix.rmdir folder) @@ fun () ->
  Support.with_env [ ("PAW_HOST", "unix:" ^ path) ] @@ fun () ->
  let t = match of_env ~dev:false with Ok t -> t | Error why -> failwith why in
  let first = match open_ t ~port:80 with Ok [ socket ] -> socket | _ -> failwith "it cannot be opened" in
  let its_file = file_of t in
  Hunt_unit.check "told" (told first = [ "unix:" ^ path ] && host t = "localhost");
  refused "another server is there" "another server listens there" (open_ t ~port:80);
  Unix.close first;
  let second = match open_ t ~port:80 with Ok [ socket ] -> socket | _ -> failwith "what one has left behind is in the way" in
  Hunt_unit.check "others may come" ((Unix.stat path).st_perm = 0o666);
  if file_of t <> its_file then begin remove_file t its_file; Hunt_unit.check "one that is another server's by now stays" (Sys.file_exists path) end;
  remove_file t (file_of t);
  Hunt_unit.check "its own goes" (not (Sys.file_exists path));
  Unix.close second;
  Out_channel.with_open_bin path (fun out -> output_string out "a letter");
  refused "a file that is none stays" "no socket can be made there" (open_ t ~port:80);
  Hunt_unit.check "as it is" (In_channel.with_open_bin path In_channel.input_all = "a letter");
  Hunt_unit.check "a path that is none" (Result.is_error (read ~dev:false "unix:app.sock"))

let%test "sockets for another process are not ours" =
  Support.with_env [ ("LISTEN_PID", "1"); ("LISTEN_FDS", "1") ] (fun () -> given () = [])
  && Support.with_env [ ("LISTEN_PID", string_of_int (Unix.getpid ())); ("LISTEN_FDS", "0x1") ] (fun () -> given () = [])
