(** Puts an answer on the wire: one that is in memory, a file, or what is made while it is sent.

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

(** How a stream has ended. *)
type ended =
  | Whole  (** the next answer can follow on the same connection *)
  | Cut of string option
      (** The connection has to be closed: this is how the client learns that there is no more, and that something is missing. With
          the reason, if something has failed. *)
  | Nothing of (exn * Printexc.raw_backtrace) option
      (** Nothing was sent, not even the head: there is no such file, or it is there and cannot be opened, for this reason. *)
  | Refused of string  (** Nothing was sent: this name of a file could lead out of its folder. *)

(** Sends the status and the headers of [resp], and then what the stream has, as far as the client takes it. To a HEAD request
    only the first two. The status comes back, since of a file the client may have what it needs already (304), or want only a part of
    it (206, 416): it has an [ETag] and a [Last-Modified]. Chunks that are a text are compressed for a client that can read that, and
    each can be read as soon as it is there; events are sent as they are. [flow] is what [w] writes to.
    @param sent so many bytes of the body went out, also when the client goes away in between *)
val stream :
  Eio.Buf_write.t ->
  _ Eio.Flow.sink ->
  fs:_ Eio.Path.t ->
  req:Http.request ->
  resp:Http.response ->
  keep_alive:bool ->
  sent:int ref ->
  Conn.stream ->
  int * ended
