(** Sets security headers, which tell browsers what not to do with the answers: not to guess that a text is a script
    ([X-Content-Type-Options: nosniff]), not to show a page in a frame of another site ([X-Frame-Options: SAMEORIGIN]), and not to tell
    other sites which page a visitor came from ([Referrer-Policy]). An answer that has one of these itself keeps it.

    {[ Paw.endpoint () |> Paw.use (Security_headers.make ~extra:[ ("Content-Security-Policy", "default-src 'self'") ] ()) |> Paw.get "/" home ]} *)

(** @param extra headers of your own, which every answer has, whatever it says itself *)
val make : ?extra:(string * string) list -> unit -> Pipeline.t
