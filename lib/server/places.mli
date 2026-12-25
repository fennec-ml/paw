(** The ports of a server, and what it says about them.

    {[
      match Places.of_env ~dev:true ~tls:false (Host_router.entries router) with
      | Ok (_, plan) -> Printf.printf "at port %d" (Port_plan.gateway plan)
      | Error why -> prerr_endline why
    ]} *)

(** What a server tells when it listens. *)
type listening = {
  addresses : string list;
      (** each address with its port: ["127.0.0.1:4000"], or for all that there are of IPv4 and of IPv6 ["0.0.0.0:8080"] and
          ["[::]:8080"] *)
  plain : string list;  (** beside https, where plain HTTP is answered with the way to it *)
  urls : (string * string) list;
      (** (endpoint name, url) for each in development, where each has a port of its own. None in production: all share one there, and
          the host of a request says which it is for. *)
}

(** All of it in a sentence without its beginning and end, for a line at the start of an app: ["serving on 0.0.0.0:8080 and [::]:8080"], or in
    development ["serving web at http://localhost:4001, and by host, as in production, at 127.0.0.1:4000"]. *)
val in_words : listening -> string

type t = Listener.t * Port_plan.t

(** Where to listen, from the environment. In production there is one port, and in development one more for each endpoint. *)
val of_env : dev:bool -> tls:bool -> _ Host_router.entry list -> (t, string) result

(** Where each endpoint is in development. *)
val urls : tls:bool -> t -> _ Host_router.entry list -> (string * string) list
