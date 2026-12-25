(** A connection to another server, for a protocol that there is no client for here. ({!Client} stands on it.)

    {[
      (* what a mail server says about itself *)
      let greeting ~net host =
        Dial.connect ~net ~host ~port:465 @@ fun server ->
        let server = Dial.secure server in
        Eio.Buf_read.line (Eio.Buf_read.of_flow ~max_size:1000 (Dial.flow server))
    ]}

    No server can hold up its caller for ever: it has thirty seconds to answer the call, and as long whenever it stands still. Not how
    long all of it takes counts, but that it goes on, for a large file over a bad line may need an hour. Who wants a limit for all of
    it puts [Eio.Time.with_timeout] around it.

    Whatever goes wrong is a [Failure] with a sentence that names the server, for a log or for whoever runs it:
    {v
print.example.com:9100 cannot be reached: nobody listens there
print.example.com:9100 has sent nothing for 30 s
example.com:443 has a certificate that is not accepted: …
    v} *)

(** A server that has answered. *)
type t

(** [connect ~net ~host ~port use] calls the server and gives it to [use]; when [use] is through, or has raised, the connection is
    closed. [host] is a name or an address; of several addresses the first that answers is taken. [patience] is how many seconds the
    server may stand still (30), for one that thinks about its answers for longer; to answer the call it never has more than thirty.
    [net] is [Eio.Stdenv.net env] in an app. With [public] only addresses of the internet are called ({!Ip.is_public}), for a host that a
    user has named: what counts is where the name leads to at this moment. *)
val connect : net:_ Eio.Net.t -> ?patience:float -> ?public:bool -> host:string -> port:int -> (t -> 'a) -> 'a

(** The address that has answered, as [203.0.113.7] or [2001:db8::1]: for the rules of {!Ip}. *)
val address : t -> string

(** What to read from, and to write to. *)
val flow : t -> [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

(** [secure server] goes on with TLS: at once, or when both sides have agreed on it (STARTTLS). The certificate has to be one for the
    host that was called, by an authority that this machine trusts. Another [authenticator] is for the server of a test, or for one
    with an authority of its own. *)
val secure : ?authenticator:X509.Authenticator.t -> t -> t

(** [place "example.com:8080" ~usual:80] is the host and the port of a setting or a URL, [("example.com", 8080)]; without a port it is
    the usual one. An address of IPv6 stands in brackets there: [[2001:db8::1]:8080].
    @raise Failure for anything else, with a sentence that says what is wrong with it *)
val place : string -> usual:int -> string * int

(** [fail server "does not take the mail: %s" why] raises the [Failure] of a server that keeps to the connection but not to what was
    agreed upon, with its name in front. *)
val fail : t -> ('a, unit, string, 'b) format4 -> 'a

(** {1 One that stays open}

    {!connect} has all of this in one. *)

(** The connection lasts as long as [sw].
    @param sleep for tests, whose time goes faster *)
val on : sw:Eio.Switch.t -> ?sleep:(float -> unit) -> net:_ Eio.Net.t -> ?patience:float -> ?public:bool -> host:string -> port:int -> unit -> t

(** Whatever goes wrong in there with this connection is a [Failure] that says so in words. *)
val explained : t -> (unit -> 'a) -> 'a

(** From now on it may stand still for so many seconds. *)
val wait_for : t -> float -> unit

(** From now on it may say nothing for as long as it likes. *)
val may_be_silent : t -> unit

(** How many bytes have come from it so far. *)
val came : t -> int

(** Something has gone wrong with the connection, and not only with what is said over it. *)
val is_lost : t -> bool

(** The other side has neither closed it nor said anything that nobody has read: with TLS that is a farewell, too. It may do so at any
    time, so this is no promise. *)
val is_quiet : t -> bool

(** {!fail} for one that there is no connection to any more. *)
val failed : host:string -> port:int -> ('a, unit, string, 'b) format4 -> 'a
