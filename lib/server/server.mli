(** The server, of HTTP/1.1 and HTTP/2. {!Paw.serve} runs it for a program that has nothing else to do; this is for one that has an event loop already, or
    wants more to say.

    {[
      Server.main @@ fun env ->
      match Host_router.build [ ("web", [ "*" ], web) ] with
      | Error several -> prerr_endline (Host_router.describe_errors several)
      | Ok router -> (
        match Server.run ~on_listen:(fun listening -> print_endline (Places.in_words listening)) ~env router with
        | Ok () -> ()
        | Error (`Port_in_use port) -> Printf.eprintf "port %d is in use\n" port
        | Error (`Bad_plan why) -> prerr_endline why)
    ]} *)

val dev_urls : ?tls:bool -> Endpoint.t Host_router.t -> (string * string) list
(** The [urls] {!run} will announce in dev — each endpoint at its forced port (base+1+i, base from
    PAW_PORT or 4000) — known BEFORE the bind, so boot code (seeding, mailing a link) can resolve
    {!Url.absolute} to the ports the server is about to listen on. [[]] for an impossible port plan
    ({!run} reports that one). *)

val main : (Eio_unix.Stdenv.base -> 'a) -> 'a
(** As [Eio_main.run], for a program that {!run}s a server: each connection is an open file, and it asks the
    system for enough of them. That has to come before the event loop begins. {!Paw.serve} does it by itself.
    {[ Server.main (fun env -> Server.run ~env router) ]} *)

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
  ?on_listen:(Places.listening -> unit) ->
  env:Eio_unix.Stdenv.base ->
  Endpoint.t Host_router.t ->
  (unit, [ `Bad_plan of string | `Port_in_use of int ]) result
(** Run a {!Host_router} table, blocking until SIGINT/SIGTERM (graceful: stop accepting, let the
    requests being answered finish, then close idle keep-alive connections and websockets — their
    clients reconnect to the next process; see {!Drain}). Prod: ONE routed port at every address of
    the machine, worker domains per core. Dev: the routed gateway + one forced convenience port per
    endpoint, for this machine only. [PAW_HOST] and [PAW_PORT] say where else, see {!Listener}, and
    what systemd has opened for this process (a [.socket] unit) comes before both.
    Route tables compile ONCE here, never per request. Method-aware misses (405 + [Allow],
    auto-OPTIONS) are computed only after every endpoint declines — off the hot path.

    {b What a client may do.} No client can hold its place by being slow on purpose, and none loses it
    for a bad connection, since what counts is that it goes on. Within [timeout] the TLS handshake has
    to be done, the next request has to begin, and then its head has to be complete; of a body 16 KB
    have to come in each [timeout], and of an answer something has to be taken in two of them — whatever
    the size, so a phone may take an hour for a large file. A head has at most 64 KB, and a body [max_body] unless its route says something else. Websockets
    have limits of their own, see {!Ws_channel}. Whoever does not keep to this is answered with 408, 413
    or 431, or is let go. What an answer waits for by itself has no limit but [request_timeout].

    {b Open files.} Each connection is one. When the process has as many as it may, nobody new is let in
    until some are closed, which is told on stderr. {!main} asks the system for enough of them.

    @param timeout          how long to wait for a client that does not go on, seconds (default 30) —
                            arms only when the read actually blocks.
    @param request_timeout  per-request handler deadline, seconds; [<= 0] (default) = OFF — a
                            per-request Eio timer is costly, so the deadline is opt-in.
    @param grace            on SIGINT/SIGTERM, how long requests being answered may still run before
                            the server closes their connections, seconds (default 10).
    @param max_conns        so many connections at a time (default 10_000), websockets and idle ones too.
                            Who comes when all are taken waits in the system's queue.
    @param max_body         so many bytes a body has at most (default 8 MB), where neither {!Endpoint.max_body} nor the route
                            says something else.
    @param held             sockets that listen already, each with its port. Who starts servers one after the other can keep them
                            open in between, so that whoever comes meanwhile waits and is not refused. One whose port
                            is not needed is closed.
    @param proxied          every connection begins with a line of its proxy that says who it is for (the PROXY protocol of HAProxy, of the
                            load balancers of clouds, and of nginx for streams): for one that passes TLS on as it is. Whoever comes
                            without it is let go, for else anybody could say so. Default: [PAW_PROXY_PROTOCOL], else no.
    @param parallelism      worker domains; auto (1 in dev, all cores in prod) or PAW_PARALLELISM.
    @param dev              dev mode; default from the build/env ({!Setting.is_dev}).
    @param https            where its certificate comes from, see {!Https}; absent = plain HTTP. In production
                            port 80 is open beside it ([PAW_HTTP_PORT] sets another one), and whoever
                            comes there is sent on.
    @param on_error         the answers to what goes wrong; default {!Request_error.as_text}.
    @param on_access        called once per finished request with its {!Access.t} (final status,
                            µs duration, post-gzip bytes). ZERO-COST when absent: with no sink, the
                            event is never built.
    @param on_listen        called when it listens, with what there is to tell. *)
