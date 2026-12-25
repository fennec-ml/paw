(** Whole addresses of the app's own pages, for mails, feeds, and the way back from somebody who takes payments.

    {[ let link order = Url.absolute ~endpoint:"admin" ("/orders/" ^ order) (* http://localhost:4001/orders/42, or https://admin.example.com/orders/42 *) ]}

    In development it is the port at which the endpoint listens. In production it is its host, with https if the server has certificates.
    Behind a proxy, or for an endpoint for all hosts, the server cannot know it: then [PAW_URL_ADMIN] says it for the endpoint ["admin"],
    and [PAW_URL] for the first one, and for all others of which nothing is known. *)

(** [path] at this endpoint, or at the first one. *)
val absolute : ?endpoint:string -> string -> string

(** Without a path, and without a slash at the end. *)
val base : ?endpoint:string -> unit -> string

(** What {!Paw.serve} does as soon as it listens: the name of each endpoint and where it is, the first one first. *)
val register : (string * string) list -> unit
