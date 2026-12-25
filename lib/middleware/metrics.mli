(** Metrics: how many requests there were, and how long they took, for Prometheus, or for a function of your own.

    {[
      let metrics = Metrics.prometheus ()

      let app =
        Paw.endpoint ()
        |> Paw.use metrics.count
        |> Paw.get "/metrics" (Paw.seq [ Bearer_auth.make ~realm:"metrics" ~verify:is_ours (); metrics.page ])
    ]} *)

(** [count] is a paw that counts what passes it, and [page] answers with all that it has counted. *)
type prometheus = { count : Pipeline.t; page : Pipeline.t }

(** Counts by method, route and status. What no route has answered, such as a file, has the route [""].
    @param bounds of the histogram, in seconds: from a millisecond to ten seconds without it
    @param more what the app has to say itself, in the
    {{:https://prometheus.io/docs/instrumenting/exposition_formats/} same format}, whole lines *)
val prometheus : ?bounds:float list -> ?more:(unit -> string) -> unit -> prometheus

(** Calls a function for each answer, before it is sent.

    {[ Metrics.make (fun ~meth ~path ~status ~duration_ms -> Printf.eprintf "%s %s %d %.1fms\n" meth path status duration_ms) ]} *)
val make : (meth:string -> path:string -> status:int -> duration_ms:float -> unit) -> Pipeline.t
