(** Which port is whose in development. The first one is as in production: the host of a request says which endpoint it is for, and one that
    nobody has is a 404, so that this can be tried out ([curl -H "Host: shop.example.com" localhost:4000]). Behind it each endpoint has one more
    that asks for no host, since [localhost] is only one. An endpoint that is alone and there for all hosts would have the same twice, so it
    has the first one only.

    {[
      match Port_plan.of_base ~base:8020 ~count:2 () with
      | Ok plan -> assert (Port_plan.gateway plan = 8020 && Port_plan.endpoint_port plan ~index:0 = 8021)
      | Error why -> prerr_endline why
    ]} *)

type t

(** An [Error] says in a sentence why there is no room for so many.
    @param alone the only endpoint is there for all hosts *)
val of_base : ?alone:bool -> base:int -> count:int -> unit -> (t, string) result

val is_alone : t -> bool

val gateway : t -> int

(** Counted from 0, in the order in which they were declared. *)
val endpoint_port : t -> index:int -> int

val count : t -> int
