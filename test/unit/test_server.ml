(* Server. *)
open Server
let contains = Support.contains

let%test "dev_urls: the ports run will bind, in declaration order, known before the bind" =
  let ep name hosts = Endpoint.make ~name ~hosts () in
  match Host_router.build [ ("web", [ "*" ], ep "web" [ "*" ]); ("app", [ "app.localhost" ], ep "app" [ "app.localhost" ]) ] with
  | Error _ -> false
  | Ok router ->
    let saved = Sys.getenv_opt (Setting.name "PORT") in
    Unix.putenv (Setting.name "PORT") "9183";
    let urls = dev_urls router in
    Unix.putenv (Setting.name "PORT") (Option.value saved ~default:"");
    List.sort compare urls = [ ("app", "http://localhost:9185"); ("web", "http://localhost:9184") ]

(* a free loopback port: bind 0, read it back, release it *)
let free_port_ () =
  let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt s Unix.SO_REUSEADDR true;
  Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  let p = match Unix.getsockname s with Unix.ADDR_INET (_, p) -> p | _ -> 0 in
  Unix.close s;
  p

(* the server of a test is for this machine only: a firewall may ask about each new program that listens to others *)
let at_ ?(host = "127.0.0.1") port = Support.with_env [ (Setting.name "PORT", string_of_int port); (Setting.name "HOST", host) ]

let%test "shutdown: an idle keep-alive connection doesn't hold SIGTERM; a request being answered finishes with connection: close [budget 600ms: a 150 ms request drains]" =
  let port = free_port_ () in
  at_ port @@ fun () ->
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and net = Eio.Stdenv.net env in
  let ep =
    Endpoint.make ~name:"t" ~hosts:[ "*" ] ()
    |> Endpoint.get "/" (fun c -> Conn.text c "hi")
    |> Endpoint.get "/slow" (fun c -> Eio.Time.sleep clock 0.15; Conn.text c "late")
  in
  match Host_router.build [ ("t", [ "*" ], ep) ] with
  | Error _ -> false
  | Ok router ->
    let listening, ready = Eio.Promise.create () in
    let finished = ref None and slow = ref "" and idle_rest = ref None and signalled = ref infinity in
    Eio.Switch.run (fun sw ->
        Eio.Fiber.fork ~sw (fun () ->
            let r = run ~dev:false ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router in
            finished := Some (r, Eio.Time.now clock -. !signalled));
        Eio.Promise.await listening;
        let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
        (* an idle keep-alive connection: one answered request, then silence *)
        let idle = Eio.Net.connect ~sw net addr in
        Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: x\r\n\r\n" idle;
        let idle_r = Eio.Buf_read.of_flow idle ~max_size:65536 in
        ignore (Eio.Buf_read.line idle_r);
        (* a request still being answered when the signal lands *)
        Eio.Fiber.fork ~sw (fun () ->
            let c = Eio.Net.connect ~sw net addr in
            Eio.Flow.copy_string "GET /slow HTTP/1.1\r\nHost: x\r\n\r\n" c;
            slow := Eio.Buf_read.take_all (Eio.Buf_read.of_flow c ~max_size:65536));
        Eio.Time.sleep clock 0.03;
        signalled := Eio.Time.now clock;
        Unix.kill (Unix.getpid ()) Sys.sigterm;
        (* the server closes the idle connection: reading it ends instead of blocking *)
        idle_rest := Some (Eio.Time.with_timeout clock 2.0 (fun () -> Ok (Eio.Buf_read.take_all idle_r))));
    (* returned well inside the 10 s grace: the idle connection held nothing *)
    (match !finished with Some (Ok (), took) -> took < 1.0 | _ -> false)
    && (match !idle_rest with Some (Ok _) -> true | _ -> false)
    && contains !slow "late"
    && contains (String.lowercase_ascii !slow) "connection: close"

let%test "shutdown: a connection accepted before the signal whose request arrives just after is answered, not closed empty [budget 600ms: a 10 ms late request drains]" =
  let port = free_port_ () in
  at_ port @@ fun () ->
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and net = Eio.Stdenv.net env in
  let ep = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c "still answered") in
  match Host_router.build [ ("t", [ "*" ], ep) ] with
  | Error _ -> false
  | Ok router ->
    let answer = ref "" in
    Eio.Switch.run (fun sw ->
        let listening, ready = Eio.Promise.create () in
        Eio.Fiber.fork ~sw (fun () -> ignore (run ~dev:false ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router));
        Eio.Promise.await listening;
        (* connected (the server accepts it) — then the signal — then the request *)
        let c = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
        Eio.Time.sleep clock 0.01;
        Unix.kill (Unix.getpid ()) Sys.sigterm;
        Eio.Time.sleep clock 0.01;
        Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: x\r\n\r\n" c;
        answer := Eio.Buf_read.take_all (Eio.Buf_read.of_flow c ~max_size:65536));
    contains !answer " 200 " && contains !answer "still answered"

let this_machine = Eio.Net.Ipaddr.V4.loopback

(* runs [test] beside a server for this endpoint, and ends it *)
let beside_server_ ?host ?timeout ?max_conns ?on_access endpoint test =
  let port = free_port_ () in
  at_ ?host port @@ fun () ->
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and listening, ready = Eio.Promise.create () in
  let router = Result.get_ok (Host_router.build [ ("t", [ "*" ], endpoint) ]) in
  let connect ~sw address = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Tcp (address, port)) in
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.fork ~sw (fun () -> ignore (run ?timeout ?max_conns ?on_access ~dev:false ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router));
  Eio.Promise.await listening;
  Fun.protect ~finally:(fun () -> Unix.kill (Unix.getpid ()) Sys.sigterm) (fun () -> test ~clock ~connect)

let%test_unit "who takes nothing, or does not come to an end, holds no place for long [budget 1s: each has its time]" =
  let path = Filename.temp_file "paw" ".bin" and large = String.make 10_000_000 'x' and log = ref [] in
  Out_channel.with_open_bin path (fun out -> output_string out large);
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  let endpoint =
    Endpoint.make ~name:"t" ~hosts:[ "*" ] ()
    |> Endpoint.get "/" (fun c -> Conn.text c "still answered")
    |> Endpoint.get "/large" (fun c -> Conn.text c large)
    |> Endpoint.get "/file" (fun c -> Conn.send_file c ~path ())
    |> Endpoint.get "/stream" (fun c -> Conn.send_chunked c ~content_type:"text/plain" (fun emit -> while true do emit large done))
  in
  let get path = "GET " ^ path ^ " HTTP/1.1\r\nHost: x\r\n\r\n" in
  let test ~clock ~connect =
    (* there is one place, and somebody waits for it *)
    let then_another (what, words) =
      Eio.Switch.run @@ fun sw ->
      let say words = let c = connect ~sw this_machine in Eio.Flow.copy_string words c; c in
      ignore (say words);
      let first_line () = Eio.Buf_read.line (Eio.Buf_read.of_flow (say (get "/")) ~max_size:65536) in
      match Eio.Time.with_timeout_exn clock 2. first_line with
      | line -> Hunt_unit.check what (contains line " 200 ")
      | exception Eio.Time.Timeout -> Hunt_unit.check (what ^ " holds its place") false
    in
    List.iter then_another
      [ ("nothing taken of a page", get "/large"); ("nothing of a file", get "/file"); ("nothing of a stream", get "/stream"); ("nothing said", "");
        ("half a head", "GET / HTTP/1.1\r\nHo"); ("half a body", "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 9\r\n\r\nhalf") ]
  in
  beside_server_ ~timeout:0.05 ~max_conns:1 ~on_access:(fun a -> log := (a.path, a.status) :: !log) endpoint test;
  Hunt_unit.check "what the log has of them" (List.filter (fun (path, status) -> path <> "/" || status <> 200) (List.rev !log) = [ ("/large", 200); ("/file", 200); ("/stream", 200); ("", 408); ("/", 408) ])

let%test_unit "in production every address of the machine is served, and with PAW_HOST that one alone [budget 500ms: two servers]" =
  (* the address that this machine would send from; nothing is sent *)
  let own =
    let socket = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_DGRAM 0 in
    Fun.protect ~finally:(fun () -> Unix.close socket) @@ fun () ->
    match Unix.connect socket (ADDR_INET (Unix.inet_addr_of_string "192.0.2.1", 9)); Unix.getsockname socket with
    | ADDR_INET (address, _) -> Eio_unix.Net.Ipaddr.of_unix address
    | ADDR_UNIX _ | (exception Unix.Unix_error _) -> Hunt_unit.skip "this machine has no address in a network"
  in
  let who = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c ("you are " ^ Option.value (Conn.remote_ip c) ~default:"nobody")) in
  let answers ~connect address =
    Eio.Switch.run @@ fun sw ->
    match connect ~sw address with
    | c -> Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" c; contains (Eio.Buf_read.take_all (Eio.Buf_read.of_flow c ~max_size:65536)) ("you are " ^ Ip.to_string address)
    | exception Eio.Io (Eio.Net.E (Connection_failure _), _) -> false
  in
  let served ?host () = beside_server_ ?host who (fun ~clock:_ ~connect -> List.map (answers ~connect) [ own; this_machine; Eio.Net.Ipaddr.V6.loopback ]) in
  Hunt_unit.check "all, each client with its address as it writes it" (served ~host:"" () = [ true; true; true ]);
  Hunt_unit.check "one" (served ~host:"127.0.0.1" () = [ false; true; false ])

let%test_unit "websockets that break off without a word give their places back, and a failure of the app in one is in the log" =
  let log = ref [] and closed = ref 0 in
  let join (ch : Ws_channel.t) = ch.on_text <- failwith; ch.on_close <- (fun () -> incr closed) in
  let endpoint = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.use (Websocket.make "/ws" join) |> Endpoint.get "/" (fun c -> Conn.text c "still answered") in
  let test ~clock ~connect =
    let ask ?(say = ignore) head =
      Eio.Switch.run @@ fun sw ->
      let c = connect ~sw this_machine in
      Eio.Flow.copy_string (head ^ "\r\nHost: x\r\n\r\n") c;
      let first = Eio.Buf_read.line (Eio.Buf_read.of_flow c ~max_size:65536) in
      say c; first
    in
    let upgrade = "GET /ws HTTP/1.1\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Version: 13\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==" in
    for _ = 1 to 5 do ignore (ask upgrade) done;
    ignore (ask upgrade ~say:(fun c -> Eio.Buf_write.with_flow c (fun w -> Ws.write_frame ~mask:"abcd" w { Ws.fin = true; rsv1 = false; opcode = Ws.Text; payload = "no such room" })));
    Hunt_unit.check "still answered" (contains (ask "GET / HTTP/1.1") " 200 ");
    while !log = [] || !closed < 6 do Eio.Time.sleep clock 0.001 done
  in
  beside_server_ ~max_conns:2 ~on_access:(fun a -> log := a :: !log) endpoint test;
  Hunt_unit.check "each is closed once" (!closed = 6);
  Hunt_unit.check "the failure is told"
    (List.exists (fun (a : Access.t) -> a.meth = "WS" && a.path = "/ws" && a.status = 500 && match a.error with Some e -> contains e "no such room" | None -> false) !log)

let%test "dev: a connection made while no server runs waits in the inherited socket and is answered by the next server" =
  let port = free_port_ () in
  let held = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt held Unix.SO_REUSEADDR true;
  Unix.bind held (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  Unix.listen held 16;
  (* the client connects BEFORE any server exists: the kernel queues it on the held socket *)
  let client = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect client (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  let request = "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" in
  ignore (Unix.write_substring client request 0 (String.length request));
  Support.with_env [ (Setting.name "PORT", string_of_int port) ] @@ fun () ->
  Eio_main.run @@ fun env ->
  let ep = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c "queued and answered") in
  match Host_router.build [ ("t", [ "*" ], ep) ] with
  | Error _ -> false
  | Ok router ->
    let answer = ref "" in
    Eio.Switch.run (fun sw ->
        let listening, ready = Eio.Promise.create () in
        Eio.Fiber.fork ~sw (fun () -> ignore (run ~dev:true ~held:[ (port, held) ] ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router));
        Eio.Promise.await listening;
        let flow = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true client in
        answer := Eio.Buf_read.take_all (Eio.Buf_read.of_flow flow ~max_size:65536);
        Unix.kill (Unix.getpid ()) Sys.sigterm);
    contains !answer " 200 " && contains !answer "queued and answered"

(* What a host does in production can be tried out before: one that was forgotten is a 404 here as well. *)
let%test_unit "in development the common port goes by the host, also for one endpoint, and its own port asks for none" =
  let rec two () = let port = free_port_ () in if port < 65535 then port else two () in
  let port = two () in
  Support.with_env [ (Setting.name "PORT", string_of_int port) ] @@ fun () ->
  Eio_main.run @@ fun env ->
  let hosts = [ "*.example.com" ] in
  let endpoint = Endpoint.make ~name:"t" ~hosts () |> Endpoint.get "/" (fun c -> Conn.text c "hi") in
  let router = match Host_router.build [ ("t", hosts, endpoint) ] with Ok router -> router | Error _ -> assert false in
  let listening, ready = Eio.Promise.create () in
  Eio.Switch.run (fun sw ->
      Eio.Fiber.fork ~sw (fun () -> ignore (run ~dev:true ~on_listen:(Eio.Promise.resolve ready) ~env router));
      let said = Eio.Promise.await listening in
      Hunt_unit.check "it tells the one that needs no host" (said.urls = [ ("t", Printf.sprintf "http://localhost:%d" (port + 1)) ]);
      let status port host =
        let url = Printf.sprintf "http://127.0.0.1:%d/" port in
        (Client.request ~net:(Eio.Stdenv.net env) ~headers:[ ("Host", host) ] url).status
      in
      Hunt_unit.check "a tenant" (status port "shop.example.com" = 200);
      Hunt_unit.check "nobody's host" (status port "localhost" = 404 && status port "example.com" = 404);
      Hunt_unit.check "its own port" (status (port + 1) "localhost" = 200);
      Unix.kill (Unix.getpid ()) Sys.sigterm)

let%test_unit "at a socket that is a file, which is gone afterwards" =
  let folder = Filename.temp_dir "paw" "" in
  let path = Filename.concat folder "app.sock" in
  Support.with_env [ (Setting.name "HOST", "unix:" ^ path) ] @@ fun () ->
  Eio_main.run @@ fun env ->
  let endpoint = Endpoint.make ~name:"t" () |> Endpoint.get "/" (fun c -> Conn.text c "hi") in
  let router = match Host_router.build [ ("t", [ "*" ], endpoint) ] with Ok router -> router | Error _ -> assert false in
  let listening, ready = Eio.Promise.create () in
  Eio.Switch.run (fun sw ->
      Eio.Fiber.fork ~sw (fun () -> ignore (run ~dev:true ~on_listen:(Eio.Promise.resolve ready) ~env router));
      let said = Eio.Promise.await listening in
      Hunt_unit.check "what it says" (Places.in_words said = "serving on unix:" ^ path ^ ", for this machine only");
      let client = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix path) in
      Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" client;
      Hunt_unit.check "what it answers" (contains (Eio.Buf_read.take_all (Eio.Buf_read.of_flow client ~max_size:65536)) "\r\n\r\nhi");
      Unix.kill (Unix.getpid ()) Sys.sigterm);
  Hunt_unit.check "nothing is left behind" (Sys.readdir folder = [||]);
  Unix.rmdir folder

let%test_unit "a websocket is told that the server goes away, and one that does not listen holds nobody up [budget 1s: a farewell]" =
  let port = free_port_ () in
  at_ port @@ fun () ->
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and net = Eio.Stdenv.net env in
  let endpoint = Endpoint.make ~name:"t" () |> Endpoint.use (Websocket.make "/ws" (fun ch -> ch.send "hello")) in
  let router = match Host_router.build [ ("t", [ "*" ], endpoint) ] with Ok router -> router | Error _ -> assert false in
  let why = ref (0, "") and began = ref 0. in
  Eio.Switch.run (fun sw ->
      let listening, ready = Eio.Promise.create () in
      Eio.Fiber.fork ~sw (fun () -> ignore (run ~dev:false ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router));
      Eio.Promise.await listening;
      let deaf = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
      Eio.Flow.copy_string "GET /ws HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Version: 13\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n" deaf;
      let stop _ = began := Eio.Time.now clock; Unix.kill (Unix.getpid ()) Sys.sigterm in
      why := Client.websocket ~net ~clock (Printf.sprintf "ws://127.0.0.1:%d/ws" port) (fun ws -> ws.on_text <- stop);
      Hunt_unit.check "at once" (Eio.Time.now clock -. !began < 0.5));
  Hunt_unit.check (Printf.sprintf "%d" (fst !why)) (fst !why = 1001)
