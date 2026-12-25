(** Puts an answer on the wire as HTTP/1 has it.

    {[
      Response_writer.whole w (Http.text "hi") ~keep_alive:true;
      match Response_writer.stream w flow ~fs ~req ~resp ~keep_alive ~sent:(ref 0) (File ("/tmp/hares.csv", "text/csv")) with
      | _, Whole -> next ()
      | _, Cut _ -> close ()
      | _, (Nothing _ | Refused _) -> not_found ()
    ]} *)

(** An answer that is in memory, as {!Responder.finalize} leaves it. It stands in the buffer then, and goes out with a flush. *)
val whole : Eio.Buf_write.t -> Http.response -> keep_alive:bool -> unit

(** That the connection speaks another protocol from now on. It is flushed. *)
val switch_protocols : Eio.Buf_write.t -> Http.response -> unit

(** The same for {!Answer_stream}. [flow] is what [w] writes to. *)
val stream :
  Eio.Buf_write.t ->
  _ Eio.Flow.sink ->
  fs:_ Eio.Path.t ->
  req:Http.request ->
  resp:Http.response ->
  keep_alive:bool ->
  sent:int ref ->
  Conn.stream ->
  int * Answer_stream.ended

(** A value without the line breaks that would end it: a visitor may have written it. *)
val harmless : string -> string

(** The same for a name, which has no colon and no space either. *)
val harmless_name : string -> string
