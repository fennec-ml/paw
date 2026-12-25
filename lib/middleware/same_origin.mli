(** Protects against CSRF without tokens: nobody else's page changes anything here with the cookies of somebody who has signed in. A form or
    a script on such a page can send a request, and the browser sends the cookies along, but it says where the request comes from. So this
    needs no tokens in forms.

    {[ Paw.endpoint () |> Paw.use (Same_origin.make ()) |> Paw.post "/transfer" transfer ]}

    GET, HEAD and OPTIONS go through, so they must not change anything. So do requests of programs that are no browser. A browser from
    before 2020 may say nothing about a form. For those there is {!Csrf}, and [SameSite] on the cookies, which {!Session} has.
    @param origins hosts whose pages may do this, too, such as ["app.example.com"] or ["*.example.com"] ({!Host_pattern}) *)
val make : ?origins:string list -> unit -> Pipeline.t
