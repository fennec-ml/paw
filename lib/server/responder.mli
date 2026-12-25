(** What every answer that is in memory goes through before it is sent. Nothing of it has to be asked for.

    - It is compressed for a client that can read that, if it is a text of a kilobyte or more.
    - A page that has not changed is a 304, which has no body and keeps its cookies: by its [ETag], or by its [Last-Modified]. One
      without an [ETag] gets one, unless nobody may keep it.
    - [Date], [Content-Length] and [Vary] are there. HEAD, 204 and 304 have no body.
    - An error without words says what it is: ["404 Not Found"].

    {[ let resp = Responder.finalize ~now:(Unix.time ()) ~req (Http.html page) ]} *)

(** @param now for [Date], in seconds since 1970 *)
val finalize : ?now:float -> req:Http.request -> Http.response -> Http.response

(** How something of this type is to be compressed for this client, however long it is. *)
val encoding : req:Http.request -> status:int -> content_type:string -> Headers.t -> Http_semantics.encoding

(** From here on compressing is worth it, in bytes. *)
val worthwhile : int
