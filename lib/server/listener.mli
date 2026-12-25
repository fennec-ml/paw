(** Where a server listens. In production that is every address of the machine, IPv4 and IPv6. In development it is this machine's own
    one alone, since what is not finished is nobody else's business. [PAW_HOST] sets another one for either.

    {[
      match (Listener.of_env ~dev:false, Listener.port ~dev:false ~tls:false) with
      | Ok everywhere, Ok port -> Listener.open_ everywhere ~port    (* sockets that listen *)
      | Error why, _ | _, Error why -> Error (`Bad_plan why)
    ]} *)

(** One address, or every one, or a socket that is a file. *)
type t

(** From [PAW_HOST]: an address of this machine, such as ["127.0.0.1"], ["192.168.1.5"] or ["fd00::7"], or a name of some, such as
    ["localhost"]. ["0.0.0.0"] is every one of IPv4, and ["::"] is every one there is. ["unix:/run/app.sock"] is
    a file, for a proxy on this machine: who may come is said by the folder that it is in. An [Error] is a sentence that says what is
    wrong. *)
val of_env : dev:bool -> (t, string) result

(** From [PAW_PORT]. In production else from [PORT], which many hosts set. Else the usual one: 4000 in development, 443 with TLS,
    80 without. *)
val port : dev:bool -> tls:bool -> (int, string) result

(** Beside TLS, the port of plain HTTP: from [PAW_HTTP_PORT], else 80. *)
val plain_port : unit -> (int, string) result

(** Sockets that listen on this port, one of them for IPv4 and IPv6 together where the system can. None is left open with an [Error].
    @param beside also where another process has the port, if that allows it ([SO_REUSEPORT])
    @param set_by the variable that sets the port, for the words of an [Error]; else [PAW_PORT] *)
val open_ : ?beside:bool -> ?set_by:string -> t -> port:int -> (Unix.file_descr list, [> `Port_in_use of int | `Bad_plan of string ]) result

(** What such a socket is told as: ["127.0.0.1:8080"]. One for every address is two: ["0.0.0.0:8080"] and ["[::]:8080"]. *)
val told : Unix.file_descr -> string list

(** The host of a URL that reaches it from this machine: ["localhost"], or the one address it has. *)
val host : t -> string

(** {1 A server's own end} *)

(** Sockets that systemd has opened for this process ([.socket] units), or none. It is asked once. *)
val given : unit -> Unix.file_descr list

(** The file of a socket that was opened, to remove it once nobody listens there, unless another server has it by then. *)
val file_of : t -> (string * int * int) option

val remove_file : t -> (string * int * int) option -> unit

val is_file : t -> bool
