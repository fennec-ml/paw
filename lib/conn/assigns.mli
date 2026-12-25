(** What paws have found out about a request, for those that come later. Each value is under a key that knows its type.

    {[
      let locale : string Assigns.key = Assigns.key "locale"
      let speak_german c = Conn.assign c locale "de"
      let which c = Option.value (Conn.get c locale) ~default:"en"
    ]}

    {!Conn.assign} and {!Conn.get} are all that an app needs of it, besides {!val-key}. *)

type 'a key

(** A new one, and never the same as another one: make it once, outside of the paw. The name is for messages. *)
val key : string -> 'a key

(** What it was named, for a log. *)
val name : 'a key -> string

(** {1 The values} *)

type t

(** With nothing in it. *)
val empty : t

(** In place of the one that was there. *)
val set : t -> 'a key -> 'a -> t

(** What stands under this key. *)
val get : t -> 'a key -> 'a option

(** Whether anything does. *)
val mem : t -> 'a key -> bool

(** Raises [Invalid_argument] if it is not there. *)
val get_exn : t -> 'a key -> 'a
