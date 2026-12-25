(* The socket is open before the server is there, and who comes meanwhile waits. *)

let () =
  let door = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Unix.bind door (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen door 5;
  let client = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Unix.connect client (Unix.getsockname door);
  let asked = "GET /slept HTTP/1.1\r\nHost: x\r\n\r\nGET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" in
  ignore (Unix.write_substring client asked 0 (String.length asked));
  (* systemd gives them from number 3 on *)
  let script = {|exec 3<&0 0</dev/null; export PAW_ENV=production PAW_SECRET=0123456789abcdef0123456789abcdef PAW_PORT=1 LISTEN_PID=$$ LISTEN_FDS=1; exec ./server.exe|} in
  let said, says = Unix.pipe ~cloexec:true () in
  let server = Unix.create_process "/bin/sh" [| "sh"; "-c"; script |] door Unix.stdout says in
  Unix.close says;
  let answer = In_channel.input_all (Unix.in_channel_of_descr client) in
  Unix.kill server Sys.sigterm;
  let _, status = Unix.waitpid [] server in
  let told = In_channel.input_all (Unix.in_channel_of_descr said) in
  Hunt_unit.check ("it answers: " ^ answer) (String.starts_with ~prefix:"HTTP/1.1 200" answer && Hunt_unit.contains answer "slept");
  Hunt_unit.check "and says to none that it starts that the sockets are theirs" (String.ends_with ~suffix:"\r\n\r\n" answer);
  Hunt_unit.check ("it says where: " ^ told)
    (match Unix.getsockname door with ADDR_INET (_, port) -> Hunt_unit.contains told (Printf.sprintf "serving on 127.0.0.1:%d" port) | _ -> false);
  Hunt_unit.check "and ends when it is told to" (status = WEXITED 0)
