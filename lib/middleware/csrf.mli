(** Protects forms against CSRF, with tokens in them without which nothing is changed: a page of somebody else can make a visitor's browser
    send a form here, with the cookies, but it cannot know the token. {!Same_origin} does it without tokens, and is enough for pages of
    today's browsers.

    {[
      let field c = Printf.sprintf {|<input type="hidden" name="_csrf_token" value="%s">|} (Csrf.token c)

      let app =
        Paw.endpoint ()
        |> Paw.use (Session.make ())
        |> Paw.use (Csrf.make ())
        |> Paw.get "/new" (fun c -> Paw.html (Printf.sprintf {|<form method="post">%s<button>Add</button></form>|} (field c)) c)
    ]} *)

(** Answers POST, PUT, DELETE and all others that change something with a 403, unless a token comes with it, in a header or in a field
    of the form. {!Session.make} has to come before.
    @param secret what the tokens are signed with, else a key that is made from {!Secret}
    @param safe the methods that need none
    @param deny what is answered instead of the plain 403. This happens to an honest visitor too, whose page was open for longer than a token is valid *)
val make : ?secret:string -> ?field:string -> ?header:string -> ?safe:string list -> ?deny:Pipeline.t -> unit -> Pipeline.t

(** One for the visitor's session. It is another one each time, so that nobody can guess it from the size of compressed pages (BREACH).
    @param valid_for so many seconds, an hour otherwise
    @param secret only without {!make} *)
val token : ?secret:string -> ?valid_for:float -> Conn.t -> string

(** [None] where {!make} has not been, for whatever renders forms of which some are guarded and some are not. *)
val token_opt : ?valid_for:float -> Conn.t -> string option

(** What {!make} finds. All but the last happen to honest visitors, too. *)
type outcome = Ok | Expired | Wrong_session | Invalid

val verify : secret:string -> Conn.t -> string -> outcome
