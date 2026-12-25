(** Reads JSON, for what an authority of certificates says ({!Acme_client}). It is no part of what paw offers.

    {[ let () = assert (Option.bind (Json.member "status" (Json.parse {|{"status":"valid"}|})) Json.string = Some "valid") ]} *)

type t = Null | Bool of bool | Number of string | String of string | List of t list | Object of (string * t) list

exception Wrong

(** Raises {!Wrong} for what is none. *)
val parse : string -> t

val member : string -> t -> t option
val string : t -> string option

(** Nothing, if it is no list. *)
val list : t -> t list
