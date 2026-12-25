(** Error pages, for an error that has no words of its own: a handler says only [Paw.set_status 403 c], and the visitor sees
    ["403 Forbidden"], or a page of yours. What goes wrong outside of the handlers, such as a path that there is not, is for [~on_error] of
    {!Paw.serve}.

    {[
      let page status = Some (Printf.sprintf "<h1>%s</h1>" (Http.reason_phrase status))
      let app = Paw.endpoint () |> Paw.use (Status_pages.make ~content_type:"text/html; charset=utf-8" ~render:page ()) |> Paw.get "/" home
    ]} *)

(** @param render the text for a status, or [None] for the usual words
    @param content_type of what is filled in, plain text otherwise *)
val make : ?content_type:string -> ?render:(int -> string option) -> unit -> Pipeline.t
