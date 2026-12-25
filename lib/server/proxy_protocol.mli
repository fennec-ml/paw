(** Who a connection is for, as a proxy says before it passes anything on: the {{:https://www.haproxy.org/download/3.0/doc/proxy-protocol.txt}
    PROXY protocol}, in letters and in bytes. A proxy that passes TLS on as it is has no other way to say it.

    {[ assert (Proxy_protocol.said "PROXY TCP4 203.0.113.7 198.51.100.1 51234 443\r\n" = Said { from = Some "203.0.113.7"; length = 47 }) ]} *)

type said =
  | More  (** there is more to come *)
  | Wrong
  | Said of { from : string option; length : int }  (** the client, unless the proxy asks for itself, and how many bytes said so *)

(** What a connection begins with. *)
val said : string -> said

(** Reads that much and no more. [None] is no proxy. *)
val read : Peer.t -> string option option
