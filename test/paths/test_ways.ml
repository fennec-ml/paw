(* A path has one form, and all who go by it go by this one: nobody passes a rule by with another way to write it. A real server is
   asked for the same path in many ways, at a host of its own for each of those who go by it. *)

open Paw

let path = "/admin/users/5"

(* what a client may write for it *)
let ways =
  let escaped = String.concat "" (List.map (function '/' -> "/" | c -> Printf.sprintf "%%%02x" (Char.code c)) (List.of_seq (String.to_seq path))) in
  [ path; "//admin/users/5"; "/admin//users/5"; "/./admin/users/5"; "/admin/./users/5"; "/x/../admin/users/5"; "/x/%2E%2e/admin/users/5"; "/../admin/users/5";
    "/admin/users/5/"; "/admin/users/5//"; "/admin/users/5/."; "/admin/users/5/x/.."; "/%61dmin/users/5"; "/admin/users/%35"; escaped ]

(* paths that are not it, for everybody *)
let others = [ "/admin%2Fusers%2F5"; "/ADMIN/users/5"; "/admin;a=1/users/5"; "/%2561dmin/users/5"; "/administrator/users/5"; "/admin%00/users/5"; "/admin%5Cusers%5C5"; "/" ]

let yes c = Conn.text c "yes"
let no c = Conn.text ~status:403 c "no"
let is what answer = Hunt_unit.contains answer what
let folder = Filename.temp_dir "paw-path" ""
let reported = ref ""

(* all who go by a path, and how the answer says that it is this one *)
let all =
  [ ("a guard", use (under [ "/admin" ] yes), is "yes");
    ("a guard with a slash at its end", use (under [ "/admin/" ] yes), is "yes");
    ("all but", (fun e -> e |> use (except [ "/admin" ] no) |> use yes), is "yes");
    ("a rule of one's own", use (fun c -> if Conn.path c = path then yes c else c), is "yes");
    ("a limit", use (under [ "/admin" ] (Rate_limit.make ~capacity:1 ~per_second:0.0001 ())), is " 429 ");
    ("a route", get path yes, is "yes");
    ("a route with a parameter", get "/admin/users/:id" yes, is "yes");
    ("a route with a rest", get "/admin/*rest" yes, is "yes");
    ("a route as a paw", use (Route.get path yes), is "yes");
    ("a route with a parameter as a paw", use (Route.get "/admin/users/:id" yes), is "yes");
    ("the methods that there are", post path yes, is " 405 ");
    ("pages", app ~at:"/admin" (fun target -> if target = path then Some (fun () -> `Html (200, "yes")) else None), is "yes");
    ("a websocket", use (Websocket.make path ignore), is " 101 ");
    ("a probe", use (Health.make ~path ~body:"yes" ()), is "yes");
    ("a file in the program", use (Static.make (Embedded ("path", fun name -> if "/" ^ name = path then Some "yes" else None))), is "yes");
    ("a file on the disk", use (Static.make (Dir folder)), is "yes");
    ("a report", (fun e -> e |> use (Metrics.make (fun ~meth:_ ~path ~status:_ ~duration_ms:_ -> reported := path)) |> use yes), fun _ -> !reported = path);
    ("the way to https", use (Force_https.make ()), is ("test" ^ path ^ "\r\n")) ]

let free_port () =
  let socket = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close socket) @@ fun () ->
  Unix.bind socket (ADDR_INET (Unix.inet_addr_loopback, 0));
  match Unix.getsockname socket with ADDR_INET (_, port) -> port | ADDR_UNIX _ -> assert false

let () =
  List.iter (fun name -> Unix.mkdir (folder ^ name) 0o700) [ "/admin"; "/admin/users" ];
  Out_channel.with_open_bin (folder ^ path) (fun out -> output_string out "yes");
  let port = free_port () in
  Unix.putenv "PAW_HOST" "127.0.0.1";
  Unix.putenv "PAW_PORT" (string_of_int port);
  let host i = Printf.sprintf "c%d.test" i in
  let at host mount = (host, [ host ], mount (Endpoint.make ~name:host ~hosts:[ host ] ())) in
  let endpoints = at "raw.test" (use (fun c -> Conn.text c (Conn.raw_path c))) :: List.mapi (fun i (_, mount, _) -> at (host i) mount) all in
  let router = match Host_router.build endpoints with Ok router -> router | Error several -> failwith (Host_router.describe_errors several) in
  let logged = ref [] and wrong = ref [] in
  Eio_main.run (fun env ->
      Eio.Switch.run @@ fun sw ->
      let listening, ready = Eio.Promise.create () in
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let on_access (a : Access.t) = logged := a.path :: !logged in
          ignore (Server.run ~dev:false ~parallelism:1 ~on_access ~on_listen:(Eio.Promise.resolve ready) ~env router);
          `Stop_daemon);
      ignore (Eio.Promise.await listening);
      let ask ~host target =
        Eio.Switch.run @@ fun sw ->
        let c = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
        Eio.Flow.copy_string
          (Printf.sprintf "GET %s HTTP/1.1\r\nHost: %s\r\nConnection: close, upgrade\r\nUpgrade: websocket\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n" target host) c;
        let r = Eio.Buf_read.of_flow c ~max_size:100_000 in
        let first = Eio.Buf_read.line r in
        if is " 101 " first then first else first ^ "\r\n" ^ Eio.Buf_read.take_all r
      in
      let expect who target right = if not right then wrong := (who ^ ": " ^ target) :: !wrong in
      List.iteri
        (fun i (who, _, finds) ->
          let finds ~host target = reported := ""; finds (ask ~host target) in
          (* what the limit lets through *)
          ignore (ask ~host:(host i) path);
          List.iter (fun way -> expect who way (finds ~host:(host i) way)) ways;
          (* a whole address, in which the host counts and not the one of the header *)
          List.iter (fun way -> let address = "http://" ^ host i ^ way in expect who address (finds ~host:"another.test" address)) ways;
          List.iter (fun other -> expect who other (not (finds ~host:(host i) other))) others)
        all;
      List.iter (fun way -> expect "as it was written" way (String.ends_with ~suffix:("\r\n\r\n" ^ way) (ask ~host:"raw.test" way))) ways);
  let lines = List.sort_uniq compare !logged in
  List.iter (fun way -> if way <> path && List.mem way lines then wrong := ("the log: " ^ way) :: !wrong) ways;
  Sys.remove (folder ^ path);
  List.iter (fun name -> Unix.rmdir (folder ^ name)) [ "/admin/users"; "/admin"; "" ];
  match List.rev !wrong with
  | [] -> print_endline "a path is the same one for everybody, however it is written"
  | several -> List.iter (fun what -> print_endline ("FAILED " ^ what)) several; exit 1
