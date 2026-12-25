(** Serves static files, of a folder or of the program itself.

    {[
      Paw.endpoint ()
      |> Paw.use (Static.make (Dir "public"))
      |> Paw.get "/" home
    ]}

    [/img/fox.svg] is [public/img/fox.svg], and [/] is [public/index.html]. What is no file there goes on to the next paw.

    A client that has a file already gets a 304, and one that wants a part of it (a video, a download that goes on) gets that part.
    A text is compressed once and kept so. If there is a [fox.svg.br] or [fox.svg.gz] beside [fox.svg], and it is not the older one,
    that is sent to who can read it.

    No request leads out of the folder: not with [..], not through a link, and not with an escaped slash. Nobody gets a file whose name
    begins with a dot, such as [.env], except below [/.well-known]. A name has to be written as on the disk, also where the system would
    find it in other letters. *)

type source =
  | Dir of string  (** a folder. A file that changes there is sent as it is now. *)
  | Embedded of string * (string -> string option)
      (** What the program has in itself: a name for it, and what is there for ["img/fox.svg"]. It does not change. *)

(** Answers GET and HEAD for the files of [source].
    @param cache_control for all of them. Without it a page is asked for each time ([no-cache]), and all else is good for an hour.
    @param site also finds pages without their ending, as sites that are made of files have them: [/docs] is [docs.html] or
    [docs/index.html] (default: no)
    @param cache so many bytes are kept in memory, 64 MB without it. A file of more than a megabyte is read whenever it is sent. *)
val make : ?cache_control:string -> ?site:bool -> ?cache:int -> source -> Pipeline.t

(** The file that a path asks for, ["index.html"] for ["/"]: the names in it are read, so ["/a%20fox.svg"] is ["a fox.svg"]. [None]
    if no file can be named so. *)
val key : string -> string option
