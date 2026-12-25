(** What stands before the body of a request of HTTP/1: the line with the method, the target and the version, and the headers.

    {[
      match Request_head.read ~patience r (Http_parse.make_out ()) with
      | Head head -> ignore (Dispatch.conn dispatch (Request_head.to_request ~scheme:"http" ~remote_ip:None head))
      | End | Http2 -> ()
      | Refused (status, why) -> refuse status why
    ]} *)

type t = { meth : string; target : string; version : string; headers : Headers.t }

type outcome =
  | Head of t
  | End  (** nothing more comes, or nothing has come for as long as a client is waited for *)
  | Http2  (** it is what HTTP/2 begins with, and nothing of it was read *)
  | Refused of int * string  (** with this status, and why *)

(** Reads the next one. It may take as long as [patience] to begin, and as long once more to come to its end. What is there already
    arms no timer. The array is from {!Http_parse.make_out}, and can be used for the next one again. *)
val read : patience:Patience.t -> Eio.Buf_read.t -> int array -> outcome

(** The client wants to send another request behind this one. *)
val goes_on : t -> bool

(** As the app sees it, without its body. *)
val to_request : scheme:string -> remote_ip:string option -> t -> Http.request
