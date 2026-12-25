(** Sockets of one domain that are read and written with as little ado as the system allows.

    Eio waits for each socket by itself: on macOS, and on Linux wherever it may not use io_uring, as in a container, it looks at every
    open connection each time that something happens on one, and once more before each read and each write. Here a socket is made known to
    the system once ([epoll], [kqueue]), and Eio waits for one thing only, that something has changed on any of them. So thousands of
    connections on which nothing happens cost nothing, and one that is busy costs a call to read and one to write.

    Whoever waits is a fiber of Eio like any other, and can be cancelled.

    {[
      Poller.run ~tick:1. @@ fun () ->
      let socket = Poller.watch (Option.get (Poller.current ())) fd in
      let n = Poller.read socket buffer in
      ignore (Poller.write socket [ Cstruct.sub buffer 0 n ])
    ]} *)

type t

(** Runs this with a set of sockets for the domain, which ends with it.
    @param tick so often, in seconds, it is looked who has waited too long *)
val run : tick:float -> (unit -> 'a) -> 'a

(** That of this domain, if it runs. *)
val current : unit -> t option

(** The next connection to a socket that listens and does not block, and where it comes from. It does not block either, and what is written to
    it leaves at once. Several domains can wait at the same one. *)
val accept : t -> Unix.file_descr -> Unix.file_descr * Eio.Net.Sockaddr.stream

type socket

(** One that is open, does not block, and is of nobody else. It has to be given to {!forget} before it is closed. *)
val watch : t -> Unix.file_descr -> socket

val forget : socket -> unit

(** So many bytes as are there, one at least. Raises [End_of_file] at the end, and the errors of Eio. *)
val read : socket -> Cstruct.t -> int

(** Sends of these what the system takes at once, one byte at least. *)
val write : socket -> Cstruct.t list -> int

(** Sends the first [len] bytes of a buffer, and a text behind them, all of it and from where they are. *)
val write_text : socket -> Bytes.t -> len:int -> string -> unit

(** While this runs, a {!read} raises [Eio.Time.Timeout] once so many seconds were spent waiting, give or take a tick. *)
val patiently : socket -> seconds:float -> (unit -> 'a) -> 'a

(** What a {!write} raises, from then on each time, when the other side has closed or takes nothing for so many seconds. Until this is
    said it is [End_of_file], and it waits for ever. *)
val give_up : socket -> after:float -> exn -> unit

(** {1 Connections at rest}

    Most connections wait for their next request most of the time. A fiber for each would have to be woken for it, which takes two rounds
    of Eio's scheduler, and each round asks the system once more. So what serves a connection may come back instead, and say what is to be
    called when something has come: then that runs at once. *)

type step =
  | Over
  | Rest of { socket : socket; seconds : float; next : ready:bool -> step }
      (** [next] goes on when something has come, or with [ready:false] when nothing has for so many seconds *)

(** Nothing has come that was not read. *)
val is_quiet : socket -> bool

(** Calls this once, in a fiber of its own. Until then nobody else may read from the socket. *)
val rest : sw:Eio.Switch.t -> socket -> seconds:float -> (ready:bool -> unit) -> unit
