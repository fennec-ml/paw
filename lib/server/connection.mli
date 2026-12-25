(** One connection, from its beginning to its end.

    {[
      match Connection.serve dispatch ~https socket address with
      | Over -> close ()
      | Rest _ -> next ()
      | exception e when Connection.is_client_gone e -> ()
    ]} *)

(** Answers until it is over, or until the next request is waited for. That happens only where a {!Poller} runs. With [https] it begins with TLS, and with [proxied] before that with what the proxy says
    ({!Proxy_protocol}). *)
val serve :
  Dispatch.t -> ?https:Https.t -> ?proxied:bool -> [> Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t -> Eio.Net.Sockaddr.stream -> Poller.step

(** An exception says only that the client has left, which is no failure. *)
val is_client_gone : exn -> bool
