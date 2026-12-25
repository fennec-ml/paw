(** A websocket server at a path: the function gets each client that connects.

    {[
      Paw.endpoint ()
      |> Paw.use (Websocket.make "/ws" (fun ch -> ch.on_text <- (fun text -> ch.send ("echo: " ^ text))))
    ]}

    A browser sends its cookies along from whatever page the websocket is opened, and does not ask before. So by itself this is only for
    pages of the same host, and for programs, which are no page at all: others are told 403. *)

(** Calls the function with the {!Ws_channel} of each client that comes to this path.
    @param origins the hosts whose pages may open it, instead of its own: ["app.example.com"], ["*.example.com"], or ["*"] for every page
    there is, when nothing that it says or does depends on who has signed in
    @param protocols those that the app speaks, the best first. The first that the client speaks, too, is agreed on.
    @param max_message the largest that a client may send, in bytes (default: 16 MB). A larger one closes its websocket (1009). *)
val make : ?origins:string list -> ?protocols:string list -> ?max_message:int -> string -> (Ws_channel.t -> unit) -> Pipeline.t
