(** The access log of one request: all that there is to say of it when it was answered. The server makes one of these for each, when all of
    it is known, and only if somebody listens: {!Logger} makes a line of it, and [on_access] of {!Server.run} gets it as it is.

    {[ let slow (a : Access.t) = if Access.dur_ms a > 500. then prerr_endline (a.path ^ " took " ^ string_of_float (Access.dur_ms a) ^ " ms") ]} *)

type t = {
  ts : float;  (** when it was over, in seconds since 1970 *)
  meth : string;
  path : string;  (** without the query, which may have secrets in it, and as the [secret_paths] of {!Server.run} have it *)
  status : int;
  dur_us : int;  (** how long it took, in microseconds *)
  bytes : int;  (** that the body had on the wire, compressed as it was *)
  ip : string option;  (** of the client, as {!Trusted_proxy} has found it *)
  req_id : string option;  (** what {!Request_id} has given it *)
  error : string option;  (** what went wrong *)
  version : string;  (** ["HTTP/1.1"] *)
  host : string;  (** that was asked for, or [""] *)
  referer : string option;  (** where the client says that it came from, without the query *)
  user_agent : string option;  (** what the client says that it is *)
}

(** One that is over now. *)
val make :
  ?ip:string option ->
  ?req_id:string option ->
  ?error:string option ->
  ?version:string ->
  ?host:string ->
  ?referer:string option ->
  ?user_agent:string option ->
  meth:string ->
  path:string ->
  status:int ->
  dur_us:int ->
  bytes:int ->
  unit ->
  t

(** How long it took, in milliseconds. *)
val dur_ms : t -> float

(** 2 for all from 200 to 299, and so on. *)
val status_class : t -> int

(** Whether somebody should look at it: something went wrong, or the status is 500 or more. *)
val is_error : t -> bool

(** One object of JSON on one line, as {!Logger} writes it. What is not known is not in it. *)
val to_compact_json : t -> string

(** What is said of an exception: which one, and where the project's own code has raised it, as in ["Not_found (web/den.ml:12)"]. The
    place is known in a build with [-g] that records backtraces ([OCAMLRUNPARAM=b]).
    @param exists whether a source file is one of the project, which it is if it is there *)
val failure : ?exists:(string -> bool) -> exn -> Printexc.raw_backtrace -> string

(** {1 The time a request takes}

    It is taken once, when the request is there ({!Conn.started_at}), and all who tell of it go by that. *)

(** Seconds since 1970. *)
val now : unit -> float

(** In microseconds, and never less than none, whatever happens to the clock. *)
val elapsed_us : start:float -> int
