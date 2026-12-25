(** Tokens that are random, signed or sealed, also with a time after which they expire: for links in mails, for what a client keeps for us,
    for comparing secrets.

    {[
      let secret = Token.random 32 in
      let link = "/confirm/" ^ Token.sign ~secret ~valid_for:3600. "ada@example.com" in
      let token = String.sub link 9 (String.length link - 9) in
      assert (Token.verify ~secret token = Some "ada@example.com")
    ]}

    For the secret there is {!Secret.derive}. Every token here can stand in a URL, a header and a cookie as it is. *)

(** So many bytes that nobody can guess, from the system. *)
val random : int -> string

(** 24 characters that nobody can guess, for an id or a key. *)
val fresh : unit -> string

(** Whether both are the same, in a time that does not say how much of them is. *)
val same : string -> string -> bool

(** The client can read this and hand it back, but not change it.
    @param valid_for so many seconds *)
val sign : secret:string -> ?valid_for:float -> string -> string

(** What was signed with this secret, unless its time is over. *)
val verify : secret:string -> string -> string option

(** The client cannot even read this. *)
val seal : secret:string -> string -> string

val unseal : secret:string -> string -> string option

(** HMAC-SHA256, 32 bytes. *)
val mac : secret:string -> string -> string

(** Any bytes as text for a URL, and back. *)
val to_url : string -> string

val of_url : string -> string option
