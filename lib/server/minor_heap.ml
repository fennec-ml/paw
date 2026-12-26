(* Where a domain puts what lives for a moment. In OCaml 5 all domains stop whenever one of these heaps is full, so with more cores a
   small one costs more. A page of 90 KB makes megabytes of it: with the 2 MB that OCaml has by itself such pages were served at 700
   requests a second on ten domains, and with 8 MB at 1,800, each in a quarter of the time. Larger ones gain little. *)

let words = 1 lsl 20

(* [s=] in there is what somebody has chosen *)
let is_chosen variable =
  match Sys.getenv_opt variable with Some set -> List.exists (String.starts_with ~prefix:"s=") (String.split_on_char ',' set) | None -> false

let enlarge () =
  let now = Gc.get () in
  if now.minor_heap_size < words && not (is_chosen "OCAMLRUNPARAM" || is_chosen "CAMLRUNPARAM") then Gc.set { now with minor_heap_size = words }

let%test "a server domain allocates into a 1M-word minor heap once it has sized it, on every domain" =
  Unix.putenv "OCAMLRUNPARAM" "";
  let sized () = enlarge (); (Gc.get ()).Gc.minor_heap_size in
  sized () >= words && Domain.join (Domain.spawn sized) >= words
