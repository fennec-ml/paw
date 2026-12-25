(** One live websocket, from the handshake to its end: it hands the messages of the client to the app and
    sends what the app has for the client.

    Sending never waits, so one client that reads slowly or not at all holds nobody up. It is closed with 1013 (Try Again Later)
    once 16 MB wait for it beyond what it has asked for itself. A client of which nothing comes for two minutes is gone; it is
    asked with a ping every thirty seconds.

    {!Server} runs it for each connection that a {!Websocket} paw has upgraded:
    {[
      let peer = Peer.watched ~sw ~timeout socket in
      Eio.Buf_write.with_flow (Peer.flow peer) @@ fun w ->
      Ws_connection.serve ~sw ~clock ~came:(fun () -> Peer.came peer) ~compressed:`No ~failed:(fun e _ -> prerr_endline (Printexc.to_string e)) r w (fun ch -> ch.send "hello")
    ]} *)

(** [serve ~sw ~clock ~compressed ~failed r w setup] lets [setup] register the app's callbacks, and returns when the websocket is closed. By
    then the app's [on_close] has run, once, and nothing waits any more. [sw] is the switch of this one connection, and fails with
    {!Peer.Gone} when the other side is gone, or does not take the last that it is told.
    @param came how many bytes have come from the client so far: a sign that it is there, also in the middle of a long message
    @param ping_every how often the client is asked whether it is there, in seconds (30)
    @param mask makes four bytes that nobody can guess for each frame, on the side of a client: {!Client.websocket}
    @param leaving when it is resolved, this side goes away (1001)
    @param protocol what was agreed on, for {!Ws_channel.t}
    @param max_message the largest that is taken; a larger one closes the websocket (1009)
    @param compressed what was agreed on (permessage-deflate): nothing, or that each message is compressed by itself, or that they
    may refer to those before, for a client that keeps them. Less than a kilobyte in one go is not compressed.
    @param failed hears of what the app's callbacks raise. A client whose message failed so is closed with 1011. *)
val serve :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  came:(unit -> int) ->
  ?ping_every:float ->
  ?mask:(unit -> string) ->
  ?leaving:unit Eio.Promise.t ->
  ?protocol:string ->
  ?max_message:int ->
  compressed:[ `No | `Each | `Together ] ->
  failed:(exn -> Printexc.raw_backtrace -> unit) ->
  Eio.Buf_read.t ->
  Eio.Buf_write.t ->
  (Ws_channel.t -> unit) ->
  unit
