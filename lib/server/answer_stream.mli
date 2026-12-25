(** An answer that is not in memory: a file, or what is made while it is sent. How it goes out depends on the protocol.

    {[
      match Answer_stream.send (out : Answer_stream.out) ~fs ~req ~resp ~sent:(ref 0) (File ("/tmp/hares.csv", "text/csv")) with
      | _, Whole -> next ()
      | _, Cut _ -> close ()
      | _, (Nothing _ | Refused _) -> not_found ()
    ]} *)

(** What a protocol does with it. Each of these waits as long as the client takes nothing. *)
type out = {
  head : status:int -> headers:Headers.t -> in_pieces:bool -> unit;  (** [in_pieces]: nobody knows how long it is *)
  bytes : Cstruct.t -> unit;  (** some of what has a length *)
  piece : string -> unit;  (** some of what has none; it is sent at once *)
  last : unit -> unit;  (** and there is no more of it *)
}

(** How a stream has ended. *)
type ended =
  | Whole  (** all of it, so the next answer can follow *)
  | Cut of string option
      (** The client has to learn that there is no more, and that something is missing. With the reason, if something has failed. *)
  | Nothing of (exn * Printexc.raw_backtrace) option
      (** Nothing was sent, not even the head: there is no such file, or it is there and cannot be opened, for this reason. *)
  | Refused of string  (** Nothing was sent: this name of a file could lead out of its folder. *)

(** Sends the status and the headers of [resp], and then what the stream has, as far as the client takes it. To a HEAD request
    only the first two. The status comes back, since of a file the client may have what it needs already (304), or want only a part of
    it (206, 416): it has an [ETag] and a [Last-Modified]. Chunks that are a text are compressed for a client that can read that, and
    each can be read as soon as it is there; events are sent as they are.
    @param sent so many bytes of the body went out, also when the client goes away in between *)
val send : out -> fs:_ Eio.Path.t -> req:Http.request -> resp:Http.response -> sent:int ref -> Conn.stream -> int * ended
