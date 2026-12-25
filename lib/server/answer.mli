(** What a protocol does with a request that is answered: the last of the paws, the sending and the log are the same for each.

    {[
      let whole = Response_writer.whole wire ~keep_alive and stream = Response_writer.stream wire flow ~fs ~keep_alive in
      if Answer.send dispatch conn ~whole ~stream then next () else close ()
    ]} *)

(** Sends what the handlers have made of it. [false] if the client did not get all of it, which it has to be told in the way of the
    protocol.
    @param whole sends an answer that is in memory
    @param stream sends one that is not, as {!Answer_stream.send} does *)
val send :
  Dispatch.t ->
  Conn.t ->
  whole:(Http.response -> unit) ->
  stream:(req:Http.request -> resp:Http.response -> sent:int ref -> Conn.stream -> int * Answer_stream.ended) ->
  bool

(** Sends this answer instead. *)
val respond : Dispatch.t -> ?error:string -> Conn.t -> Http.response -> whole:(Http.response -> unit) -> unit
