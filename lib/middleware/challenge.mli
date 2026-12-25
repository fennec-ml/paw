(** The 401 for somebody who has not said who they are, or not rightly.

    {[ let only_known c = if Conn.bearer c = None then Challenge.answer "Bearer" ~realm:"API" c else c ]} *)

(** @param realm what the password is for, which a browser shows *)
val answer : string -> realm:string -> Conn.t -> Conn.t
