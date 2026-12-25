(** How HTTP/2 writes headers ({{:https://www.rfc-editor.org/rfc/rfc7541}RFC 7541}): by their number in a table that both sides keep, or
    in letters, of which the usual ones take fewer bits.

    {[
      let out = Buffer.create 100 and ours = Hpack.table () and theirs = Hpack.table () in
      Hpack.put ours out ":status" "200";
      assert (Hpack.read theirs ~at_most:1000 (Buffer.contents out) = Some [ (":status", "200") ])
    ]} *)

(** What one side of a connection has written so far, as both know it. *)
type table

val table : unit -> table

(** What was written is none of this, and nobody can know what the table has now: the connection has to end. *)
exception Wrong

(** All headers of a block, or [None] if they are more than [at_most] together. An entry counts for 32 bytes more than its letters. *)
val read : table -> at_most:int -> string -> Headers.t option

(** [put t out name value] writes one behind the others. [name] is in small letters. *)
val put : table -> Buffer.t -> string -> string -> unit

(** Says how large the table may be from now on, at the beginning of a block, unless it is that already. It never has more than 4096. *)
val put_room : table -> Buffer.t -> int -> unit

(** That much a table has room for without a word: 4096. *)
val usual : int
