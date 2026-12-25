(** Which port is whose in development. One endpoint has the port to itself, whatever its hosts are. Several share it, as in production, and
    each has one more behind it, since [localhost] is only one host.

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
