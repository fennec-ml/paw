(** The other side of one connection, given up once it takes nothing any more of what it is sent.

    A phone may take an hour for a large file, as long as it takes some of it now and then. But a client that takes not a byte
    for a minute is gone, whether it has vanished, sleeps, or means harm: its connection ends, and its place is free for another one.

    {!Server} has one for each connection, and what is sent and read goes through its {!flow}, TLS too:
    {[
      Peer.with_ ~patience socket (fun peer -> Eio.Flow.copy_string page (Peer.flow peer); Poller.Over)
    ]} *)

(** The other side of a connection, and the watch on it. *)
type t

(** What goes both ways and can be closed: a connection of Eio, for one. *)
type socket = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

(** What ends whoever serves a connection when its other side is gone. *)
exception Gone

(** Watches a connection for as long as it is served, which is until this returns {!Poller.Over}. It is over, too, once nothing of what is
    sent has been taken for two to four times the seconds of [patience], which is what a client gets for all else, too: see
    {!Server.run}. *)
val with_ : patience:Patience.t -> [> Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t -> (t -> Poller.step) -> Poller.step

(** The socket itself, if it is one of the system and {!Poller} runs in this domain. *)
val direct : t -> Poller.socket option

(** How long a client is waited for, for whoever waits for nothing but what comes from this one. *)
val patience : t -> Patience.t -> Patience.t

(** To read from it and to send to it. *)
val flow : t -> socket

(** What has come, one byte at least. *)
val some : t -> string

(** Sends the first [len] bytes of a buffer, and a text behind them. *)
val write : t -> Bytes.t -> len:int -> string -> unit

(** What it says first, once that is [whole]. All of it is still to be read. *)
val beginning : t -> whole:(string -> bool) -> string

(** So many bytes of it are not to be read. *)
val pass_over : t -> int -> unit

(** Says that nothing more is sent, and then takes what still comes, for nobody, until the other side closes, says nothing for a second, or
    has gone on for five. Whoever closes while something comes makes the system take back what was sent last, and the other side never sees
    it. *)
val linger : t -> _ Eio.Flow.two_way -> clock:_ Eio.Time.clock -> patience:Patience.t -> unit

(** So many bytes have come from it. *)
val came : t -> int
