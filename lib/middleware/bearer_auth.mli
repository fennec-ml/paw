(** Protects an API with bearer tokens: it is only for programs that send a token which you know, as [Authorization: Bearer …]. All others get a 401.

    {[ Paw.endpoint () |> Paw.post "/orders" create |> Paw.use_matched (Bearer_auth.make ~verify:is_ours ()) ]} *)

(** @param verify may ask a database. {!Token.same} compares without telling how much was right.
    @param realm what it is for, which the 401 says *)
val make : verify:(string -> bool) -> ?realm:string -> unit -> Pipeline.t
