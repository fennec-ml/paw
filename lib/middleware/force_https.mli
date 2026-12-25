(** Sends everybody on to https who has come without, to this server or to the proxy in front of it ({!Conn.over_https}). {!Paw.serve} does that by
    itself when it has a certificate; behind a proxy it is for this.

    {[ Paw.endpoint () |> Paw.prepend (Force_https.make ~hsts:31536000 ()) |> Paw.get "/" home ]} *)

(** @param status 308 without it, with which a form comes again as a form
    @param hsts so many seconds the browser does not even try it without https (HSTS). It cannot be taken back before that: begin with a few minutes.
    @param subdomains whether [hsts] is for all hosts below this one, too, which it is unless you say [false] *)
val make : ?status:int -> ?hsts:int -> ?subdomains:bool -> unit -> Pipeline.t
