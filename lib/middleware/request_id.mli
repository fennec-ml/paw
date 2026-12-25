(** Gives each request an id (a correlation id): the log has it, the answer has it, and a visitor can say it when something is wrong. A proxy that has given one already
    is believed.

    {[
      Paw.endpoint ()
      |> Paw.use (Request_id.make ())
      |> Paw.get "/" (fun c -> Paw.text (Option.value (Request_id.current c) ~default:"none") c)
    ]} *)

(** @param header where it is looked for, and where the answer has it: [x-request-id] *)
val make : ?header:string -> unit -> Pipeline.t

(** The one of this request, for a server that is asked on its behalf. *)
val current : Conn.t -> string option
