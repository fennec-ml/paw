(** Allows only some IP addresses, or blocks some, by {!Conn.remote_ip}. Behind a proxy {!Trusted_proxy} has to come before.

    {[ Paw.endpoint () |> Paw.use (Ip_filter.allow [ "10.0.0.0/8"; "203.0.113.7"; "2001:db8::/32" ]) |> Paw.get "/" home ]}

    What is no address and no range of them raises [Invalid_argument] when the paw is made. *)

(** All others get a 403, and so does one whose address is not known. *)
val allow : string list -> Pipeline.t

(** These get a 403. *)
val deny : string list -> Pipeline.t
