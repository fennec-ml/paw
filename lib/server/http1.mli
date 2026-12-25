(** One connection of HTTP/1.1 or HTTP/1.0: its requests are answered one after the other, until it ends or becomes a websocket.

    {[ Http1.serve dispatch ~sw ~peer ~scheme:"https" ~remote_ip:(Some "203.0.113.7") flow r w ]} *)

(** Returns when the connection is over and can be closed, or when it has turned out that the client speaks HTTP/2.
    @param sw belongs to this connection alone
    @param peer the other side of it, and [flow] is what to talk to it with: that of [peer], or TLS over it *)
val serve : Dispatch.t -> sw:Eio.Switch.t -> peer:Peer.t -> scheme:string -> remote_ip:string option -> Peer.socket -> Eio.Buf_read.t -> Eio.Buf_write.t -> [ `Ended | `Http2 ]
