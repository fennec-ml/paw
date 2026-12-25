(** Takes the connections from listening sockets, each in a fiber of its own, until it is told to stop.

    No connection ends it. When none can be accepted, as when the process has as many files open as it may, it tells that once
    and tries again a moment later.

    {[
      let places = Eio.Semaphore.make 10_000 in
      Acceptor.run ~domain_mgr ~domains:4 ~tick:1. ~clock ~places ~stop ~on_error ~on_trouble [ (door, fun flow address -> Connection.serve dispatch (flow :> Peer.socket) address) ]
    ]} *)

(** Returns when it was told to stop and all connections have ended. Every domain takes from every socket, and
    gives the connection to the domain that has the fewest. With each socket comes what it does with
    a connection and the address that it comes from; one of IPv4 is told as such, whichever socket it came to.
    @param tick see {!Poller.run}
    @param places are shared by all that accept with them, one for each connection. While all are taken nobody is accepted, and
    whoever comes waits in the kernel's queue.
    @param on_error what one connection has raised
    @param on_trouble why nothing can be accepted, at most once in a minute *)
val run :
  domain_mgr:_ Eio.Domain_manager.t ->
  domains:int ->
  tick:float ->
  clock:_ Eio.Time.clock ->
  places:Eio.Semaphore.t ->
  stop:unit Eio.Promise.t ->
  on_error:(exn -> unit) ->
  on_trouble:(exn -> unit) ->
  ([> [ `Generic | `Unix ] Eio.Net.listening_socket_ty ] Eio.Resource.t * ([ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t -> Eio.Net.Sockaddr.stream -> Poller.step)) list ->
  unit
