(** One connection of HTTP/2: many requests at once, each with a fiber of its own.

    What a client may do is what it may with HTTP/1 ({!Server.run}): nobody holds a place by being slow on purpose. Beyond that it has at
    most 128 requests at a time, sends 1 MB of a body before somebody has read it and 32 MB of all that are read as a whole, and a
    thousand frames in ten seconds that ask for nothing end the connection. When the server is told to stop, the requests that have
    begun are answered, and the client asks for others elsewhere.

    {[ Http2.serve dispatch ~sw ~peer ~scheme:"https" ~remote_ip:(Some "203.0.113.7") flow r w ]} *)

(** Returns when the connection is over and can be closed.
    @param sw belongs to this connection alone *)
val serve :
  Dispatch.t ->
  sw:Eio.Switch.t ->
  peer:Peer.t ->
  scheme:string ->
  remote_ip:string option ->
  Peer.socket ->
  Eio.Buf_read.t ->
  Eio.Buf_write.t ->
  unit
