(** One connection of HTTP/1.1 or HTTP/1.0: its requests are answered one after the other, until it ends or becomes a websocket.

    {[ Http1.serve dispatch ~patience ~peer ~write:(Peer.write peer) ~is_empty:(fun () -> true) ~scheme:"http" ~remote_ip:(Some "203.0.113.7") ~http2:ignore (Peer.flow peer) r ]} *)

(** Returns when the connection is over and can be closed, or while it waits for the next request.
    @param peer the other side of it, and [flow] is what to talk to it with: that of [peer], or TLS over it
    @param write see {!Out.make}
    @param is_empty nothing that has come from [peer] waits in between to be read from [flow]
    @param http2 goes on with it when it turns out that the client speaks that *)
val serve :
  Dispatch.t ->
  patience:Patience.t ->
  peer:Peer.t ->
  write:(Bytes.t -> len:int -> string -> unit) ->
  is_empty:(unit -> bool) ->
  scheme:string ->
  remote_ip:string option ->
  http2:(unit -> unit) ->
  Peer.socket ->
  Eio.Buf_read.t ->
  Poller.step
