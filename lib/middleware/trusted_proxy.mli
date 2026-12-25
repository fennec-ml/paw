(** Finds the IP address of the client behind a reverse proxy or a load balancer, where every client seems to be the proxy. That says who it
    was in [X-Forwarded-For], and whether they came over https in [X-Forwarded-Proto]. Anybody can write these headers, so they count only
    if they come from a proxy that is trusted, and of several addresses it is the last one that is no such proxy. {!Conn.remote_ip} and
    {!Conn.scheme} have it from then on, for everything that goes by them: this has to be the first one.

    {[ Paw.endpoint () |> Paw.prepend (Trusted_proxy.make ()) |> Paw.use (Force_https.make ()) |> Paw.get "/" home ]} *)

(** @param trusted whether a proxy at this address is believed, {!default_trusted} otherwise. For the load balancers of a network:
    [~trusted:(Ip.within [ Ip.range "203.0.113.0/24" ])] *)
val make : ?trusted:(string -> bool) -> ?for_header:string -> ?proto_header:string -> unit -> Pipeline.t

(** This machine itself, and all addresses that only a private network has: 10.0.0.0/8, 172.16.0.0/12, 192.168.0.0/16, fc00::/7. *)
val default_trusted : string -> bool
