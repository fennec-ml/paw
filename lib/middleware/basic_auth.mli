(** HTTP basic auth: a name and a password, which a browser asks for by itself: enough for a page that a few people know, over https.

    {[
      Paw.endpoint ()
      |> Paw.get "/" home
      |> Paw.use_matched (Basic_auth.make ~username:"admin" ~password:secret ())
    ]}

    With {!Paw.use_matched} what is not there stays a 404, and with {!Paw.use} nobody even learns that without the password. *)

(** @param realm what it is for: some browsers show it *)
val make : username:string -> password:string -> ?realm:string -> unit -> Pipeline.t

(** The same for several people. A browser sends both with each request, so [verify] is asked each time. {!Token.same} compares without telling how
    much was right.

    {[ Paw.use_matched (Basic_auth.verified ~verify:(fun ~username ~password -> Hashtbl.find_opt users username = Some password) ()) ]} *)
val verified : verify:(username:string -> password:string -> bool) -> ?realm:string -> unit -> Pipeline.t

(** Who has passed. *)
val username : Conn.t -> string option
