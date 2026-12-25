(** Dates as HTTP writes them, in seconds since 1970.

    {[
      let last_modified = Http_date.format 784111777.
      let () = assert (last_modified = "Sun, 06 Nov 1994 08:49:37 GMT" && Http_date.parse last_modified = Some 784111777.)
    ]} *)

(** Seconds since 1970 as headers have a date: ["Sun, 06 Nov 1994 08:49:37 GMT"]. *)
val format : float -> string

(** The same for the present moment, made once in a second. *)
val format_cached : float -> string

(** Also in the two older forms that a client may still send. *)
val parse : string -> float option
