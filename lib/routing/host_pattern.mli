(** Which hosts something is for: ["example.com"] alone, ["*.example.com"] for all below it, but not itself, or ["*"] for all.

    {[
      let ours = Result.get_ok (Host_pattern.of_string "*.example.com")
      let () = assert (Host_pattern.matches ours ~host:"api.example.com:8080" && not (Host_pattern.matches ours ~host:"example.com"))
    ]} *)

type t =
  | Exact of string  (** as {!normalize} writes it *)
  | Suffix of string  (** [".example.com"] for ["*.example.com"] *)
  | Any

(** An [Error] is a sentence that says what is wrong. *)
val of_string : string -> (t, string) result

(** As it was written. *)
val to_string : t -> string

(** The host may have a port, large letters, and a dot at its end. *)
val matches : t -> host:string -> bool

(** A host as it is compared: in small letters, without its port, and without a dot at its end. *)
val normalize : string -> string
