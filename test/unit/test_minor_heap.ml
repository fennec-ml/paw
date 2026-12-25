(* Minor_heap. *)
open Minor_heap

let%test "a server domain allocates into a 1M-word minor heap once it has sized it, on every domain" =
  Unix.putenv "OCAMLRUNPARAM" "";
  let sized () = enlarge (); (Gc.get ()).Gc.minor_heap_size in
  sized () >= words && Domain.join (Domain.spawn sized) >= words
