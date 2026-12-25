(** zlib, for whole texts: what {!Gzip} and {!Deflate} have in common.

    {[
      let deflaters = Flate.keep (fun () -> Zlib.create_deflate ~level:3 ~window_bits:31 ()) in
      Flate.using deflaters (fun stream -> Flate.reset stream; Flate.run stream text Finish)
    ]} *)

(** One of zlib, with the buffers that it works in. *)
type 'a stream

(** @param input so many bytes a text has that needs no buffer of its own
    @param output so many come out at a time *)
val stream : ?input:int -> ?output:int -> 'a Zlib.t -> 'a stream

(** It begins anew. *)
val reset : _ stream -> unit

exception Too_large

(** What comes out for this text. Raises [Failure] for one that is not compressed as it should be.
    @param at_most raises {!Too_large} as soon as more comes out, so a small text that grows without an end does no harm *)
val run : ?at_most:int -> _ stream -> string -> Zlib.flush -> string

(** It has come to its end, and nothing stood behind that. *)
val is_over : _ stream -> bool

(** Streams of one kind, one for each domain. *)
type 'a kept

val keep : (unit -> 'a Zlib.t) -> 'a kept

(** Nobody else has this stream meanwhile. It is as the one before has left it. *)
val using : 'a kept -> ('a stream -> 'b) -> 'b
