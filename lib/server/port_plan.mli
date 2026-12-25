(** Which port is whose in development. At the first one the host of a request says which endpoint it is for, as in production, and one that
    nobody has is a 404: so tenants, wildcards and a forgotten host can be tried out ([curl -H "Host: shop.example.com" localhost:4000]).
    Behind it each endpoint has one that asks for no host, since [localhost] is only one. That is so for every app, also for one with a single
    endpoint, so that nobody has to think about which port it is.

    {[
      match Port_plan.of_base ~base:8020 ~count:2 with
      | Ok plan -> assert (Port_plan.gateway plan = 8020 && Port_plan.endpoint_port plan ~index:0 = 8021)
      | Error why -> prerr_endline why
    ]} *)

type t

(** An [Error] says in a sentence why there is no room for so many. *)
val of_base : base:int -> count:int -> (t, string) result

val gateway : t -> int

(** Counted from 0, in the order in which they were declared. *)
val endpoint_port : t -> index:int -> int

val count : t -> int
