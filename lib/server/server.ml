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
   development each endpoint has one that needs no name: there everything is as if a request had come for its host, so also who else answers
   for that. For one endpoint that is the only port, and among several each has its own beside the common one. *)
let doors plan router =
  let by_host ~host = Host_router.route_all router ~host in
  let own index entry =
    let endpoints = by_host ~host:(a_host_of entry) in
    (Port_plan.endpoint_port plan ~index, fun ~host:_ -> endpoints)
  in
  let common = (Port_plan.gateway plan, by_host) in
  match Port_plan.count plan with 0 -> [ common ] | 1 -> List.mapi own (Host_router.entries router) | _ -> common :: List.mapi own (Host_router.entries router)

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
    ?(on_error = Request_error.as_text) ?on_access ?(on_listen = fun (_ : Places.listening) -> ()) ~env router =
  Atomic.set of_eio (Some env);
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
          on_error; on_access; drain }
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
      let redirect answer = answering (fun ~host:_ -> [ { Dispatch.handler = answer; allowed = (fun ~path:_ -> []); body = (fun _ _ -> None) } ]) in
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
