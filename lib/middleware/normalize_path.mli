(** Removes trailing and double slashes from a path: it redirects [/foo/] to [/foo], and [/a//b] to [/a/b]. They would get the same page
    without this ({!Conn.path}), but to caches and search engines these are several.

    {[ Paw.endpoint () |> Paw.prepend (Normalize_path.make ()) |> Paw.get "/" home ]} *)

(** @param status 308 without it, with which a form comes again as a form *)
val make : ?status:int -> unit -> Pipeline.t
