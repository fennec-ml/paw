(** From a request to its answer, whatever protocol both are sent with: {!Http1} has read the request, and sends what comes of it.

    {[
      let conn = Dispatch.conn dispatch req in
      let (Ok resp | Error resp) = Dispatch.hooked dispatch conn (Dispatch.answered conn) in
      let resp = Dispatch.finished dispatch conn resp in
      Response_writer.whole wire resp ~keep_alive;
      Dispatch.log dispatch conn ~status:resp.status ~bytes:(String.length resp.body)
    ]} *)

(** An endpoint that is ready to answer. *)
type endpoint = {
  handler : Pipeline.t;
  allowed : path:string -> Http.meth list;  (** for which methods a path is there. This is asked once nobody has answered. *)
  body : Http.meth -> string -> Body.policy option;
  on_error : (Conn.t -> Request_error.t -> Http.response) option;
}

(** Once, before the first request. *)
val compile : Endpoint.t -> endpoint

type t = {
  endpoints : host:string -> endpoint list;  (** who is asked for a host, one after the other, until one answers *)
  max_body : int;  (** where no endpoint says anything of it *)
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  fs : Eio.Fs.dir_ty Eio.Path.t;  (** where the files are that handlers send *)
  patience : Patience.t;
  request_timeout : float;  (** in seconds, and for zero there is none *)
  on_error : Request_error.t -> Http.response;
  on_access : (Access.t -> unit) option;
  secret_paths : Secret_paths.t;  (** what no log has *)
  drain : Drain.t;
}

(** What is answered to an error of this connection: what its endpoint says, or else [on_error]. *)
val answer_to : t -> Conn.t -> Request_error.t -> Http.response

(** Runs the handlers. What comes back has an answer in any case: an exception, a deadline and a request that nobody is there for go
    through [on_error].
    @param body to read it from, when the request has none in memory *)
val conn : t -> ?body:Body.source -> Http.request -> Conn.t

(** How the body of this request is taken. *)
val policy : t -> Http.request -> Body.policy

(** Raises {!Body.Refused} for a form with files that nobody could read. *)
val check_form : Headers.t -> unit

(** The answer to one whose body cannot be taken. No handler sees it. *)
val refuse : t -> Http.request -> int -> string -> Conn.t

(** What the handler has answered, if that is in memory. *)
val answered : Conn.t -> Http.response

(** With what the paws have left to do before it is sent. If that fails, such as keeping the session, the answer is that failure
    ([Error]), and what was to be sent is not. *)
val hooked : t -> Conn.t -> Http.response -> (Http.response, Http.response) result

(** As {!Responder.finalize} leaves it. *)
val finished : t -> Conn.t -> Http.response -> Http.response

(** Tells the access log what was sent. Without anybody who listens it costs nothing. *)
val log : t -> ?meth:string -> ?error:string -> Conn.t -> status:int -> bytes:int -> unit

(** The same of something that never became a request. *)
val log_nobody : t -> remote_ip:string option -> status:int -> bytes:int -> string -> unit

(** What the app's own functions have raised in a websocket. *)
val websocket_failed : t -> Conn.t -> exn -> Printexc.raw_backtrace -> unit
