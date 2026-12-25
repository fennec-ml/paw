(** Server-sent events: the server sends them as they happen, for the [EventSource] of a browser: news,
    progress, a log that goes on. It is less than a websocket, and it is enough where only the server has something to say.

    {[
      let app =
        Paw.endpoint ()
        |> Paw.get "/ticks" (fun c ->
               Sse.stream c (fun ~push ->
                   for i = 1 to 60 do
                     push (Sse.data ~event:"tick" ~id:(string_of_int i) "again");
                     Eio_unix.sleep 1.
                   done))
    ]} *)

type event = Data of { data : string; event : string option; id : string option; retry : int option } | Comment of string

(** An event with this text. [event] is the name that an [EventSource] listens for, [id] is what it says it had last when it comes back,
    and [retry] how many milliseconds it waits before that. *)
val data : ?event:string -> ?id:string -> ?retry:int -> string -> event

(** What the browser passes over. *)
val comment : string -> event

(** Sends what is pushed until the function returns. When the browser goes away, what it waits for is cancelled.
    @param quiet after so many seconds without an event a comment goes out (15): so the server learns that a browser is gone, and no proxy
    takes the connection for a dead one *)
val stream : ?quiet:float -> Conn.t -> (push:(event -> unit) -> unit) -> Conn.t

(** As it is on the wire. Whatever is in the text stays in its field. *)
val to_wire : event -> string
