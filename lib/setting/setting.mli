(** What the environment says to a server, and whether it is in development.

    Every variable begins with [PAW_], such as [PAW_PORT]. A framework that is built on Paw can have its own name there. *)

(** {1 Development and production} *)

(** Whether this process is for the person who works on it. [PAW_ENV] says so with [development] or [production], and with another word in it
    the program does not begin. Without it a program is in development when it runs tests, and, if it is not {!released}, in bytecode or where
    dune has built it (in [_build], as with [dune exec]). Then it listens for this machine only, at port 4000, and needs no secret.
    {[ let level = if Paw.Setting.is_dev () then Logs.Debug else Logs.Info ]} *)
val is_dev : unit -> bool

(** This program is a release: it is in production wherever it lies, also in the folder where it was built, as in many an image for Docker.
    Without that a program counts as released once it lies somewhere else. It has to be said before anything asks {!is_dev}, so from a module
    that is linked first and that only a release has:
    {v
(rule (target released.ml) (enabled_if (= %{profile} release)) (action (write-file released.ml "let () = Paw.Setting.released ()")))
(rule (target released.ml) (enabled_if (<> %{profile} release)) (action (write-file released.ml "")))
(library (name released) (modules released) (libraries paw) (library_flags (-linkall)))
(executable (name shop) (modules shop) (libraries released paw))
    v} *)
val released : unit -> unit

(** {1 For a framework on top} *)

(** [belongs_to "acme"] gives everything that Paw calls by its own name the one of a framework that is built on it: the variables
    are [ACME_PORT] and so on, the cookie of a session is [_acme_session], and the keys of {!Secret.derive} are others too. So it has
    to be said once, before anything else, and always the same.
    {[ let () = Paw.Setting.belongs_to "acme" ]} *)
val belongs_to : string -> unit

(** Whose name it is, ["paw"] unless somebody has said another one. *)
val owner : unit -> string

(** The whole name of a variable, for a sentence about it.
    {[ let () = assert (Paw.Setting.name "PORT" = "PAW_PORT") ]} *)
val name : string -> string

(** What a variable says. One that is empty says nothing.
    {[ let port = Option.bind (Paw.Setting.get "PORT") int_of_string_opt ]} *)
val get : string -> string option

(** One that is on or off: [1], [on], [true], [yes], or [0], [off], [false], [no]. Another word is an [Error] that says so.
    {[ let is_staging = Paw.Setting.switch "ACME_STAGING" ]} *)
val switch : string -> (bool option, string) result

(**/**)

val is_dev_for : said:string option -> testing:bool -> is_released:bool -> backend:Sys.backend_type -> program:string -> bool
val tell : ('a, unit, string, unit) format4 -> 'a
