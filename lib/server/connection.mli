(** One connection, from its beginning to its end.

    {[
      match Connection.serve dispatch ~https socket address with
      | () -> ()
      | exception e when Connection.is_client_gone e -> ()
    ]} *)

(** Answers until it is over. With [https] it begins with TLS, and with [proxied] before that with what the proxy says
    ({!Proxy_protocol}). *)
val serve :
  Dispatch.t -> ?https:Https.t -> ?proxied:bool -> [> Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t -> Eio.Net.Sockaddr.stream -> unit

(** What was sent is to leave at once, and not wait for more. *)
val no_delay : _ Eio.Resource.t -> unit

(** An exception says only that the client has left, which is no failure. *)
val is_client_gone : exn -> bool
