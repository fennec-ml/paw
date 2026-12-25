(** Numbers as text, for what is written with each answer: [string_of_int] and [Printf] read a format first, which takes ten times as
    long.

    {[ let () = assert (Digits.decimal 5120 = "5120" && Digits.hex 255 = "ff") ]} *)

(** As [string_of_int]. *)
val decimal : int -> string

(** As [Printf.sprintf "%x"]. *)
val hex : int -> string
