(** The server's side of TLS over one connection. The library does what is TLS in it, and this moves the bytes.

    Several fibers may write, and one may read meanwhile: what the protocol itself has to say, such as that the keys change, never gets into
    the middle of something else. A read that is given up leaves everything as it was.

    {[
      let tls = Tls_flow.serve (Tls_termination.self_signed ()) peer in
      Eio.Flow.copy_string page (Tls_flow.flow tls)
    ]} *)

type t

(** Comes to an agreement with the client. What makes that fail is raised, as {!Paw_tls.Tls_eio.Tls_failure} or {!Paw_tls.Tls_eio.Tls_alert}. *)
val serve : Tls_termination.t -> Peer.t -> t

(** Both have agreed on HTTP/2. *)
val is_http2 : t -> bool

val flow : t -> Peer.socket

(** See {!Out.make}. *)
val write : t -> Bytes.t -> len:int -> string -> unit

(** Nothing that has come waits here to be read. *)
val is_empty : t -> bool
