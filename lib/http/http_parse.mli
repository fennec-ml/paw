(** Finds the parts of the head of a request of HTTP/1 where it lies. This is in C, as all that is before the first handler has to go
    through it, and it allocates nothing: it says where each part begins and how long it is, in an array that is there already.

    {[
      let text = "GET /a HTTP/1.1\r\nHost: b\r\n\r\n"
      let out = Http_parse.make_out ()
      let n = Http_parse.parse (Bigstringaf.of_string ~off:0 ~len:(String.length text) text) 0 (String.length text) out Http_parse.max_headers
      let () = assert (n = String.length text && String.sub text out.(2) out.(3) = "/a" && out.(6) = 1)
    ]} *)

(** [parse buffer offset length out max_headers] gives how many bytes the head has, or one of the three numbers below. In [out] there is
    then:
    {v
      0, 1    where the method begins and its length
      2, 3    the target, with its query
      4, 5    the version
      6       how many headers there are
      7 + 4i  where the name of header i begins, its length, where its value begins, and its length, without the spaces around it
    v}
    It reads nothing beyond [length], and any number of domains may call it, each with an array of its own. *)
external parse : Bigstringaf.t -> int -> int -> int array -> int -> int = "paw_http_parse" [@@noalloc]

(** It is not all there yet. *)
val incomplete : int

(** It is none. *)
val malformed : int

(** It has more headers than fit. *)
val too_many : int

val max_headers : int

(** Has room for {!max_headers}. A connection needs one for all of its requests. *)
val make_out : unit -> int array
