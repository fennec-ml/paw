(** SHA-256, with what an ARM processor has for it, and otherwise by the library [digestif].

    {[
      assert (String.length (Sha256.digest "hello") = 32)
    ]} *)

(** 32 bytes *)
val digest : string -> string

(** What only somebody with the key can have made of a text (RFC 2104): 32 bytes. *)
val hmac : key:string -> string -> string
