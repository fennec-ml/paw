(** Request id — tags each request with a unique id (reusing an inbound one for trace
    propagation), in a typed assign and a response header. Domain-safe: a one-time CSPRNG
    prefix + an atomic counter, so ids stay unique across worker domains.

    {[
      Paw.endpoint ()
      |> Paw.use (Request_id.make ())
      |> Paw.get "/" (fun c -> Paw.text (Option.value (Request_id.current c) ~default:"none") c)
    ]} *)

(** Build the request-id paw. [header] (default ["x-request-id"]) is both the inbound header
    consulted for an existing id and the response header the id is echoed in. *)
val make : ?header:string -> unit -> Pipeline.t

(** The request id assigned by {!make} on this conn, if any. *)
val current : Conn.t -> string option
