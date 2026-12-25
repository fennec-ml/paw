(** The body of a request while it comes in, for a large upload that is not to be held in memory.

    A route asks for it with [~body:(`Stream n)] and reads it from {!Conn.body}: *)

(** What a body is read from. It ends with [End_of_file], and everything of Eio that takes a source takes it:
    {[
      Paw.put "/videos/:id" ~body:(`Stream (2 * 1024 * 1024 * 1024)) (fun c ->
          Eio.Path.with_open_out ~create:(`Exclusive 0o600) Eio.Path.(folder / Paw.segment c "id") (fun file -> Eio.Flow.copy (Paw.Conn.body c) file);
          c |> Paw.text ~status:201 "stored")
    ]} *)
type source = Eio.Flow.source_ty Eio.Resource.t

(** Reading raises this when no more comes: with 413 for more than the route takes, 408 for a client that does not go on, 400 for one
    that has left in the middle. A handler lets it pass, and the client gets this answer. *)
exception Refused of int * string

(** How a route takes the body of a request: all of it in memory before the handler runs, or as it comes, and at most so many bytes. *)
type policy = [ `Whole of int | `Stream of int ]

(** All that is left of it as a text.
    @param at_most raises {!Refused} with 413 for more bytes than that *)
val to_string : ?at_most:int -> source -> string

(** One that is there already. *)
val of_string : string -> source

(** One that is read with this function: it puts up to as many bytes there as there is room for, one at least, and says how many.
    {[ let zeros = Paw.Body.from (fun into -> Cstruct.memset into 0; Cstruct.length into) ]} *)
val from : (Cstruct.t -> int) -> source
