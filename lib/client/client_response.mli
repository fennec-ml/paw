(** What another server answers to {!Client}. What is no answer is a [Failure] that names the server ({!Dial.fail}).

    {[
      let head = Client_response.head server input ~is_reused:false in
      let body = Client_response.body server input ~at_most:1_000_000 (Client_response.framing server ~meth:"GET" head) in
      Body.to_string body.source
    ]} *)

type head = {
  status : int;
  headers : Headers.t;
  stays : bool;  (** the connection, when the body is over *)
}

(** The connection was open before, and the server has closed it instead of an answer: it may never have seen the request. *)
exception Nothing_came

val head : Dial.t -> Eio.Buf_read.t -> is_reused:bool -> head

(** So long a line may be, and all lines of a head together. *)
val most_head : int

type framing = Nothing | Length of int | Chunks | To_the_end

val framing : Dial.t -> meth:string -> head -> framing

type body = { source : Body.source; is_over : unit -> bool  (** all of it was read *) }

(** It is a failure if more than [at_most] bytes come, or fewer than the server has said. *)
val body : Dial.t -> Eio.Buf_read.t -> at_most:int -> framing -> body
