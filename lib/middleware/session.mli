(** The session of a visitor: a few values that stay from one request to the next, such as who has signed in.

    {[
      Paw.endpoint ()
      |> Paw.use (Session.make ())
      |> Paw.post "/login/:name" (fun c -> Paw.redirect "/" (Session.set (Session.renew c) "user" (Paw.segment c "name")))
      |> Paw.post "/logout" (fun c -> Paw.redirect "/" (Session.clear c))
      |> Paw.get "/" (fun c -> Paw.text ("Hello " ^ Option.value (Session.get c "user") ~default:"stranger") c)
    ]}

    They are in the visitor's own cookie, signed, so the server keeps nothing, and any number of servers can share the work. The visitor
    can read them (unless they are [encrypted]) but not change them. Whoever has kept an old cookie can come back with it until its time
    is over, also after a logout. Where that matters, or for more than 4 KB, there is a {!store}: the cookie has only a key then.

    Who only looks gets no cookie. One that is used is renewed after half its time. *)

(** Where the values are kept, by the key that is in the cookie: a database, or {!memory_store}. *)
type store = {
  load : string -> (string * string) list option;
  save : string -> (string * string) list -> unit;  (** also when nothing has changed, after half its time: it lasts that much longer *)
  delete : string -> unit;
}

(** The paw that keeps the session.
    @param secret what the cookie is signed with, 16 bytes or more. Without it that is made of [PAW_SECRET], see {!Secret}.
    @param cookie its name, ["_paw_session"] without it
    @param domain the cookie is for all hosts below this one, too
    @param lifetime so many seconds without a visit, and it is over (default: a day)
    @param same_site see {!Cookie}; [Lax] without it
    @param secure without it, when the request came over HTTPS
    @param encrypted the visitor cannot read it, either. One that was only signed still counts.
    @param store where the values are kept, instead of in the cookie *)
val make :
  ?secret:string ->
  ?cookie:string ->
  ?path:string ->
  ?domain:string ->
  ?lifetime:float ->
  ?same_site:Cookie.same_site ->
  ?http_only:bool ->
  ?secure:bool ->
  ?encrypted:bool ->
  ?store:store ->
  unit ->
  Pipeline.t

(** {1 In a handler} *)

(** Reads a value of the session. *)
val get : Conn.t -> string -> string option

(** All but those whose name begins with [_], which are for paws. *)
val get_all : Conn.t -> (string * string) list

(** The functions that change something raise [Failure] where no {!make} came before. Nothing is kept of what a handler did that fails. *)

(** Sets a value of the session. *)
val set : Conn.t -> string -> string -> Conn.t

(** Removes one. *)
val delete : Conn.t -> string -> Conn.t

(** Everything is gone, and the cookie, too. *)
val clear : Conn.t -> Conn.t

(** The same values under another key, and the old one is worth nothing any more. For every login: somebody may have given the visitor
    a key that they know, too. Without a store there is no key, and nothing to do. *)
val renew : Conn.t -> Conn.t

(** Whether {!make} came before. *)
val active : Conn.t -> bool

(** {1 Stores} *)

(** One in the memory of this process, for a single server that may forget them when it starts anew.
    @param ttl so many seconds after the last {!store.save} it forgets one (default: a day) *)
val memory_store : ?ttl:float -> unit -> store

(** {1 Tokens}

    The same as {!Token.sign} and {!Token.verify}. *)

(** {!Token.sign}. *)
val sign : secret:string -> string -> string

(** {!Token.verify}. *)
val verify : secret:string -> string -> string option
