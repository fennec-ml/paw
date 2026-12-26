(* The server: it opens the ports, takes connections on every core, and comes to an end when it is told to. *)

let main serve = Open_files.allow_enough (); Eio_main.run serve

let of_eio : Eio_unix.Stdenv.base option Atomic.t = Atomic.make None

let env () =
  match Atomic.get of_eio with
  | Some env -> env
  | None -> invalid_arg "Paw.env: no server runs yet, and only that has it. Before Paw.serve there is Eio_main.run"

let dev_urls ?(tls = false) router =
  let entries = Host_router.entries router in
  match Places.of_env ~dev:true ~tls entries with Ok place -> Places.urls ~tls place entries | Error _ -> []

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

let domains ~dev = function
  | Some n -> max 1 n
  | None -> (
    match Option.bind (Setting.get "PARALLELISM") int_of_string_opt with
    | Some n -> max 1 n
    | None -> if dev then 1 else Domain.recommended_domain_count ())

(* a host that comes to this endpoint, for its own port in development *)
let a_host_of (entry : _ Host_router.entry) =
  match entry.patterns with Host_pattern.Exact host :: _ -> host | Suffix suffix :: _ -> "app" ^ suffix | (Any :: _ | []) -> "localhost"

(* Each port with the endpoints that answer there. In production it is one, and the host of a request says which it is for. In
   development each endpoint has one more, which needs no name: there everything is as if a request had come for its host, so also who
   else answers for that. *)
let doors plan router =
  let by_host ~host = Host_router.route_all router ~host in
  let own index entry =
    let endpoints = by_host ~host:(a_host_of entry) in
    (Port_plan.endpoint_port plan ~index, fun ~host:_ -> endpoints)
  in
  (Port_plan.gateway plan, by_host) :: (if Port_plan.count plan > 0 then List.mapi own (Host_router.entries router) else [])

(* SIGINT and SIGTERM begin the end. A signal can come at any moment, so all that happens there is one byte into a pipe. The handlers are
   as they were before the pipe is closed, so that no later signal writes into a file that has its number by then. *)
let await_signal () =
  let woken, wake = Unix.pipe ~cloexec:true () in
  let tell (_ : int) = try ignore (Unix.single_write_substring wake "!" 0 1) with Unix.Unix_error _ -> () in
  let before = List.map (fun signal -> (signal, Sys.signal signal (Sys.Signal_handle tell))) [ Sys.sigint; Sys.sigterm ] in
  let undo () = List.iter (fun (signal, handler) -> Sys.set_signal signal handler) before; Unix.close woken; Unix.close wake in
  ((fun () -> Eio_unix.await_readable woken), undo)

let connection_failed e = if not (Connection.is_client_gone e) then Setting.tell "connection error: %s" (Printexc.to_string e)

let on_trouble = function
  | Eio.Io (Eio.Exn.X (Eio_unix.Unix_error ((EMFILE | ENFILE), _, _)), _) ->
    Setting.tell
      "%d files are open, and this process may not have more, so nobody can connect until some are closed. Each connection is one: raise the limit (ulimit -n, LimitNOFILE for systemd), or have fewer of them (max_conns)."
      (Open_files.limit ())
  | e -> Setting.tell "nobody can connect just now: %s" (Printexc.to_string e)

type refusal = [ `Bad_plan of string | `Port_in_use of int ]

exception Cannot_listen of refusal

(* sockets that somebody else has opened for this port, or new ones *)
let sockets ~dev ~held where port =
  match List.filter_map (fun (its, socket) -> if its = port then Some socket else None) held with
  | _ :: _ as sockets -> sockets
  | [] -> (
    match Listener.open_ where ~port with
    | Error why -> raise (Cannot_listen why)
    | Ok sockets ->
      (* Who starts this server again and again can have the port, too, before it is stopped, and those who come meanwhile wait there. This
         comes after the port was taken, so that another server is refused as ever. *)
      if dev then List.iter (fun socket -> try Unix.setsockopt socket Unix.SO_REUSEPORT true with Unix.Unix_error _ -> ()) sockets;
      sockets)

(* Beside https the port of plain HTTP. What it is for can be done without, so a server that cannot have it goes on. *)
let plain_door ~dev where plan https =
  let its_port = Port_plan.gateway plan in
  if Listener.is_file where then None else
  match Https.plain_port https ~dev ~https:its_port with
  | Error why -> raise (Cannot_listen (`Bad_plan why))
  | Ok None -> None
  | Ok (Some port) -> (
    match Listener.open_ ~set_by:(Setting.name "HTTP_PORT") where ~port with
    | Ok sockets -> Some (sockets, Https.answer_plain https ~plain:port ~https:its_port)
    | Error why ->
      let why = match why with `Port_in_use port -> Printf.sprintf "port %d is in use by another program" port | `Bad_plan why -> why in
      Https.tell (why ^ ". So nobody who comes with plain HTTP is sent here, and no authority can look there whether a name is yours");
      None)

let run ?(timeout = 30.) ?(request_timeout = 0.) ?(grace = 10.) ?(max_conns = 10_000) ?(max_body = 8 * 1024 * 1024) ?(held = []) ?proxied ?parallelism ?dev ?https
    ?(on_error = Request_error.as_text) ?on_access ?(secret_paths = []) ?(on_listen = fun (_ : Places.listening) -> ()) ?(on_stop = ignore) ~env router =
  Atomic.set of_eio (Some env);
  let secret_paths = Secret_paths.of_patterns secret_paths in
  let dev = match dev with Some dev -> dev | None -> Setting.is_dev () in
  Secret.check (); (* one that is missing ends the server here, and not the first request that needs it *)
  let proxied = match proxied with Some it -> Ok it | None -> Result.map (Option.value ~default:false) (Setting.switch (Setting.name "PROXY_PROTOCOL")) in
  let tls = https <> None and entries = Host_router.entries router in
  match (Places.of_env ~dev ~tls entries, proxied) with
  | Error why, _ | _, Error why -> Error (`Bad_plan why)
  | Ok ((where, plan) as place), Ok proxied -> (
    let doors = doors plan (Host_router.map Dispatch.compile router) in
    let clock = Eio.Stdenv.clock env and drain = Drain.create () in
    let answering ?https endpoints =
      let dispatch =
        { Dispatch.endpoints; max_body; clock; fs = Eio.Stdenv.fs env; patience = Patience.seconds (Eio.Stdenv.mono_clock env) timeout; request_timeout;
          on_error; on_access; secret_paths; drain }
      in
      Connection.serve dispatch ?https ~proxied
    in
    let given = Listener.given () and file = ref None in
    Fun.protect ~finally:(fun () -> Listener.remove_file where !file) @@ fun () ->
    try
      Eio.Switch.run @@ fun sw ->
      (* one for a port that is not needed any more would let whoever comes there wait for ever *)
      List.iter (fun (port, socket) -> if not (List.mem_assoc port doors) then try Unix.close socket with Unix.Unix_error _ -> ()) held;
      let listen answer socket = ((Eio_unix.Net.import_socket_listening ~sw ~close_unix:true socket :> [ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t), answer) in
      let opened =
        match given with
        | [] -> List.map (fun (port, endpoints) -> (sockets ~dev ~held where port, answering ?https endpoints)) doors
        | sockets -> [ (sockets, answering ?https (snd (List.hd doors))) ]
      in
      file := Listener.file_of where;
      let redirect answer = answering (fun ~host:_ -> [ { Dispatch.handler = answer; on_error = None; allowed = (fun ~path:_ -> []); body = (fun _ _ -> None) } ]) in
      let plain = Option.to_list (Option.map (fun (sockets, answer) -> (sockets, redirect answer)) (Option.bind https (plain_door ~dev where plan))) in
      let told doors = List.concat_map (fun (sockets, _) -> List.concat_map Listener.told sockets) doors in
      let listening = { Places.addresses = told opened; plain = told plain; urls = (if given = [] then Places.urls ~tls place entries else []) } in
      let sockets = List.concat_map (fun (sockets, answer) -> List.map (listen answer) sockets) (opened @ plain) in
      (* First nobody new is let in. Once nothing is being answered any more the rest is closed: websockets, and connections on which
         nothing is asked. A browser comes back to the next server. *)
      let await_signal, undo = await_signal () in
      let quiet, tell_quiet = Eio.Promise.create () in
      Eio.Fiber.fork ~sw (fun () ->
          Fun.protect ~finally:undo (fun () -> Eio.Fiber.first await_signal (fun () -> Eio.Promise.await (Drain.stopped drain)));
          Drain.begin_stop drain;
          on_stop ();
          Drain.quiet drain ~clock ~grace;
          Drain.close_websockets drain ~clock;
          Eio.Promise.resolve tell_quiet ());
      let accept () =
        Acceptor.run ~domain_mgr:(Eio.Stdenv.domain_mgr env) ~domains:(domains ~dev parallelism) ~tick:(Float.min 1. (Float.max 0.005 (timeout /. 20.))) ~clock ~places:(Eio.Semaphore.make max_conns)
          ~stop:(Drain.stopped drain) ~on_error:connection_failed ~on_trouble sockets
      in
      Eio.Fiber.fork ~sw (fun () -> Eio.Fiber.first accept (fun () -> Eio.Promise.await quiet));
      on_listen listening;
      Option.iter (Https.keep ~sw) https; (* an authority can look now *)
      Ok ()
    with Cannot_listen why -> Error (why :> refusal))

let%fixture contains = Hunt_unit.contains

(* a free loopback port: bind 0, read it back, release it *)
let%fixture free_port () =
  let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt s Unix.SO_REUSEADDR true;
  Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  let p = match Unix.getsockname s with Unix.ADDR_INET (_, p) -> p | _ -> 0 in
  Unix.close s;
  p

(* the server of a test is for this machine only: a firewall may ask about each new program that listens to others *)
let%fixture at ?(host = "127.0.0.1") port = Hunt_unit.with_env [ (Setting.name "PORT", string_of_int port); (Setting.name "HOST", host) ]

let%test "shutdown: an idle keep-alive connection doesn't hold SIGTERM; a request being answered finishes with connection: close, and before that on_stop is told [budget 600ms: a 150 ms request drains]" =
  let port = free_port () in
  at port @@ fun () ->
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
    let finished = ref None and slow = ref "" and idle_rest = ref None and signalled = ref infinity and told = ref infinity in
    Eio.Switch.run (fun sw ->
        Eio.Fiber.fork ~sw (fun () ->
            let on_stop () = told := Eio.Time.now clock -. !signalled in
            let r = run ~dev:false ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~on_stop ~env router in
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
    (match !finished with Some (Ok (), took) -> took < 1.0 && !told < took | _ -> false)
    && (match !idle_rest with Some (Ok _) -> true | _ -> false)
    && contains !slow "late"
    && contains (String.lowercase_ascii !slow) "connection: close"

let%test "shutdown: a connection accepted before the signal whose request arrives just after is answered, not closed empty [budget 600ms: a 10 ms late request drains]" =
  let port = free_port () in
  at port @@ fun () ->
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

let%fixture this_machine = Eio.Net.Ipaddr.V4.loopback

(* runs [test] beside a server for this endpoint, and ends it *)
let%fixture beside_server ?host ?timeout ?max_conns ?on_access ?secret_paths endpoint test =
  let port = free_port () in
  at ?host port @@ fun () ->
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and listening, ready = Eio.Promise.create () in
  let router = Result.get_ok (Host_router.build [ ("t", [ "*" ], endpoint) ]) in
  let connect ~sw address = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Tcp (address, port)) in
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.fork ~sw (fun () -> ignore (run ?timeout ?max_conns ?on_access ?secret_paths ~dev:false ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router));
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
  beside_server ~timeout:0.05 ~max_conns:1 ~on_access:(fun a -> log := (a.path, a.status) :: !log) endpoint test;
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
  let served ?host () = beside_server ?host who (fun ~clock:_ ~connect -> List.map (answers ~connect) [ own; this_machine; Eio.Net.Ipaddr.V6.loopback ]) in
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
  beside_server ~max_conns:2 ~on_access:(fun a -> log := a :: !log) endpoint test;
  Hunt_unit.check "each is closed once" (!closed = 6);
  Hunt_unit.check "the failure is told"
    (List.exists (fun (a : Access.t) -> a.meth = "WS" && a.path = "/ws" && a.status = 500 && match a.error with Some e -> contains e "no such room" | None -> false) !log)

let%test_unit "what is secret in an address is in no log" =
  let log = ref [] in
  let endpoint = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/invite/:token" (fun c -> Conn.text c "come in") in
  let test ~clock ~connect =
    Eio.Switch.run (fun sw ->
        let c = connect ~sw this_machine in
        Eio.Flow.copy_string "GET /invite/8f1c?x=1 HTTP/1.1\r\nHost: x\r\nReferer: http://x/invite/8f1c?y=8f1c\r\nConnection: close\r\n\r\n" c;
        ignore (Eio.Buf_read.take_all (Eio.Buf_read.of_flow c ~max_size:65536)));
    while !log = [] do Eio.Time.sleep clock 0.001 done
  in
  beside_server ~secret_paths:[ "/invite/:token" ] ~on_access:(fun a -> log := (a.path, a.referer) :: !log) endpoint test;
  Hunt_unit.check "hidden" (!log = [ ("/invite/:token", Some "http://x/invite/:token") ])

let%test "dev: a connection made while no server runs waits in the inherited socket and is answered by the next server" =
  let port = free_port () in
  let held = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt held Unix.SO_REUSEADDR true;
  Unix.bind held (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  Unix.listen held 16;
  (* the client connects BEFORE any server exists: the kernel queues it on the held socket *)
  let client = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect client (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  let request = "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" in
  ignore (Unix.write_substring client request 0 (String.length request));
  Hunt_unit.with_env [ (Setting.name "PORT", string_of_int port) ] @@ fun () ->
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
  let rec two () = let port = free_port () in if port < 65535 then port else two () in
  let port = two () in
  Hunt_unit.with_env [ (Setting.name "PORT", string_of_int port) ] @@ fun () ->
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
  Hunt_unit.with_env [ (Setting.name "HOST", "unix:" ^ path) ] @@ fun () ->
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
  let port = free_port () in
  at port @@ fun () ->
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
