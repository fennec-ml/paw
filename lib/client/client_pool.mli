(** Connections of {!Client} that wait for the next request to the same server. A handshake with a server on another continent takes
    half a second, and one that is open already takes none of it.

    {[ Client_pool.run (fun () -> List.map (fun id -> Client.request ~net (url_of id)) ids) ]} *)

(** Whom a connection is to, and how it was made sure of. *)
type whom = { secure : bool; host : string; port : int; public : bool; authenticator : X509.Authenticator.t option }

type line = { server : Dial.t; input : Eio.Buf_read.t; hang_up : unit -> unit }
type t

(** What is called in there, also by fibers that it starts on the same domain, shares its connections. {!Server.run} does this for all
    handlers. In one that is in another already it does nothing. *)
val run : (unit -> 'a) -> 'a

val current : unit -> t option

(** One that waits, if there is one: at most 30 seconds, and the other side has not closed it. *)
val take : t -> whom -> line option

val keep : t -> whom -> line -> unit

(** A new connection, still without TLS, and what closes it. *)
val dial : t -> whom -> net:_ Eio.Net.t -> ?patience:float -> unit -> Dial.t * (unit -> unit)
