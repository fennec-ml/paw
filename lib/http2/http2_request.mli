(** The headers of a request as HTTP/2 has them (RFC 9113 §8), made into one that every handler knows.

    {[
      Http2_request.to_request ~scheme:"https" ~remote_ip:None
        [ (":method", "GET"); (":scheme", "https"); (":authority", "example.com"); (":path", "/a?b=c") ]
    ]} *)

(** It has to be whole, and must not say anything that somebody else could read in another way. *)
exception Malformed

val to_request : scheme:string -> remote_ip:string option -> Headers.t -> Http.request

(** How long its body is, if it says so. *)
val length : Http.request -> int option

(** Headers that say something of a connection of HTTP/1, and must not be here. *)
val is_of_the_connection : string -> bool
