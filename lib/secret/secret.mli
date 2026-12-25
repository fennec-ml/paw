(** The app's one signing secret, from [PAW_SECRET].

    Production needs it, with 16 bytes or more, and the same on every replica. If it is missing, the server does not begin, and says so:
    one that made up its own would sign out everybody with each deploy. In development ({!Setting.is_dev}) one is made up, for as long as
    the process lasts.

    {[ let link_to path = path ^ "?key=" ^ Token.sign ~secret:(Secret.derive "download links") ~valid_for:3600. path ]}

    To change it, let [PAW_SECRET_BEFORE] be what it was. What was signed with that still counts, and is signed anew when it is
    renewed, so nobody is signed out. After the longest [lifetime] of a session it can go. *)

(** 32 bytes for one purpose, made of the secret. Whoever knows one of them knows nothing of the others. *)
val derive : string -> string

(** The secret itself. *)
val base : unit -> string

(** What it was before, if that is said. *)
val base_before : unit -> string option

(** So many bytes a secret has to have, which is 16. *)
val at_least : int

(** {1 For paws that sign} *)

(** The key for new tokens, and the one that is only good for old ones. *)
type keys = { now : string; before : string option }

(** {!derive}, but only when the function is called for the first time: a paw is often made while the program is loaded, also by a test
    that has no secret. *)
val deferred : string -> unit -> keys

(** Asks for all that is {!deferred}. {!Server.run} does so before it lets anybody in. *)
val check : unit -> unit
