(** The content type of a file by its name, and which types are worth compressing.

    {[ let () = assert (Mime.of_path "/assets/app.css" = "text/css; charset=utf-8" && not (Mime.compressible "image/png")) ]} *)

(** Content-type for a path, by file extension; unknown → ["application/octet-stream"].
    Text types carry a charset. *)
val of_path : string -> string

(** Whether a content-type is worth gzip'ing (text-ish / json / wasm / svg) vs
    already-compressed media and fonts. Ignores any [;charset] parameter. *)
val compressible : string -> bool
