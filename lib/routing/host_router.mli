(** Which endpoints a host is for. {!Paw.serve} makes one of its endpoints; {!Server.run} takes one.

    {[
      match Host_router.build [ ("web", [ "*" ], web); ("admin", [ "admin.example.com" ], admin) ] with
      | Error several -> failwith (Host_router.describe_errors several)
      | Ok router -> assert (Host_router.route_all router ~host:"admin.example.com" = [ admin; web ])
    ]} *)

type 'ep t

(** What an endpoint was declared as, with whatever answers for it. *)
type 'ep entry = { name : string; patterns : Host_pattern.t list; ep : 'ep }

type error =
  | Bad_name of string  (** none at all, or one with a space or an equals sign *)
  | Duplicate_name of string
  | No_patterns of string
  | Bad_pattern of string * string  (** the name of the endpoint, and what is wrong with the pattern *)

(** From names, {{!Host_pattern} patterns}, and what is to answer. Several may have the same pattern. An [Error] has all that is wrong. *)
val build : (string * string list * 'ep) list -> ('ep t, error list) result

(** All that a host is for, in the order in which they are asked: those with its own name, then those with ["*.example.com"], the longest
    first, and at last those with ["*"]. Among equals the one that was declared first. *)
val route_all : 'ep t -> host:string -> 'ep list

(** The first of them. *)
val route : 'ep t -> host:string -> 'ep option

(** The same table with something else for each endpoint, made once for each. *)
val map : ('a -> 'b) -> 'a t -> 'b t

(** As they were declared. *)
val entries : 'ep t -> 'ep entry list

(** In a sentence. *)
val describe_error : error -> string

(** One sentence on each line. *)
val describe_errors : error list -> string
