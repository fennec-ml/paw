(** The server, of HTTP/1.1, HTTP/2 and websockets. {!Paw.serve} runs it for a program that has nothing else to do. This is for one that has
    an event loop already, or more to say.

    {[
      Server.main @@ fun env ->
      match Host_router.build [ ("web", [ "*" ], web) ] with
      | Error several -> prerr_endline (Host_router.describe_errors several)
      | Ok router -> (
        match Server.run ~on_listen:(fun listening -> print_endline (Places.in_words listening)) ~env router with
        | Ok () -> ()
        | Error (`Port_in_use port) -> Printf.eprintf "port %d is in use\n" port
        | Error (`Bad_plan why) -> prerr_endline why)
    ]}

    {1 What a client may do}

    Nobody holds a place by being slow on purpose, and nobody loses one for a bad connection: what counts is that it goes on. Within
    [timeout] the handshake of TLS has to be done, the next request has to begin, and then its head has to be complete. Of a body 16 KB have to
    come in each [timeout], and of an answer something has to be taken in two of them, however large it is: a phone may take an hour for a file.
    A head has at most 64 KB. Whoever does not keep to this gets a 408, 413 or 431, or is let go. {!Ws_channel} says what holds for websockets.

    With HTTP/2 a client asks for many things at once on one connection: 128 of them are answered at a time, and one that was called off counts
    until its handler is done. They have 32 MB together for bodies that are read as a whole. Whoever sends a thousand frames within ten seconds that
    ask for nothing is let go, as is one with a head of more than 64 KB. A websocket needs HTTP/1.1, which browsers know.

    Each connection is an open file. When the process has as many as it may, nobody new is let in until some are closed, and stderr says so. *)

(** As [Eio_main.run], for a program with a server: it asks the system for enough open files, which has to come before the event loop begins. *)
val main : (Eio_unix.Stdenv.base -> 'a) -> 'a

(** Serves these endpoints until SIGINT or SIGTERM comes. Then nobody new is let in, what has been asked is answered, and the rest is closed: a browser comes back to the next server.

    In production there is one port for all, at every address of the machine, and as many domains as it has cores. In development there is
    one domain, and each endpoint has a port of its own beside the common one, for this machine only. {!Listener} says how [PAW_HOST] and
    [PAW_PORT] change that, and systemd can have opened the socket already.

    @param timeout how many seconds a client is waited for that does not go on: 30
    @param request_timeout how many seconds a handler may take, before the client gets a 503. Without it there is no limit, and nothing to pay
    for one.
    @param grace so many seconds the requests of the last moment have to come to their end: 10
    @param max_conns so many connections at a time, idle ones and websockets among them: 10,000. Who comes then waits.
    @param max_body so many bytes a body has at most, where neither {!Endpoint.max_body} nor the route says something else: 8 MB
    @param held sockets that listen already, each with its port. Who starts one server after the other can keep them open in between, so
    that whoever comes meanwhile waits and is not refused. One whose port is not needed is closed.
    @param proxied every connection begins with a line of its proxy that says who it is for (the PROXY protocol of HAProxy, of load balancers in
    clouds, and of nginx for streams), as it is for a proxy that passes TLS on. Whoever comes without it is let go, since otherwise anybody could
    say so. Without this [PAW_PROXY_PROTOCOL] decides, or else it is not so.
    @param parallelism how many domains, or else [PAW_PARALLELISM]
    @param dev whether this is development, or else {!Setting.is_dev}
    @param https where certificates come from. In production port 80 (or [PAW_HTTP_PORT]) is open, too, and sends everybody on to there.
    @param on_error the answers to what goes wrong, {!Request_error.as_text} without it
    @param on_access hears of each request when it is over. If nobody listens it costs nothing.
    @param secret_paths addresses with a secret in them, which no log then has: [["/invite/:token"]]. A part with a name is the secret and [*] is any
    other, as in [/teams/*/join/:token]
    @param on_listen hears when it listens, and where
    @param on_stop hears when the end begins, before the last requests are waited for: the moment to take on no more work of one's own. It must
    not wait for anything. What is still to be finished then has its time once [run] has returned *)
val run :
  ?timeout:float ->
  ?request_timeout:float ->
  ?grace:float ->
  ?max_conns:int ->
  ?max_body:int ->
  ?held:(int * Unix.file_descr) list ->
  ?proxied:bool ->
  ?parallelism:int ->
  ?dev:bool ->
  ?https:Https.t ->
  ?on_error:(Request_error.t -> Http.response) ->
  ?on_access:(Access.t -> unit) ->
  ?secret_paths:string list ->
  ?on_listen:(Places.listening -> unit) ->
  ?on_stop:(unit -> unit) ->
  env:Eio_unix.Stdenv.base ->
  Endpoint.t Host_router.t ->
  (unit, [ `Bad_plan of string | `Port_in_use of int ]) result

(** The [env] that {!run} was given, for whoever comes later: a handler, for instance. Without a server it raises [Invalid_argument]. *)
val env : unit -> Eio_unix.Stdenv.base

(** Where each endpoint will be in development, before it is: for a link that is mailed, or data that is made, before {!run}. *)
val dev_urls : ?tls:bool -> Endpoint.t Host_router.t -> (string * string) list
