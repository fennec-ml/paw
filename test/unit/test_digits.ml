(* Digits. *)

let as_the_library_has_it n = Digits.decimal n = string_of_int n && Digits.hex n = Printf.sprintf "%x" n
let%test "at the edges" = List.for_all as_the_library_has_it [ 0; 1; 9; 10; 15; 16; 99; 100; 255; 256; max_int; min_int; -1 ]
let%prop "any number" = fun (n : int) -> as_the_library_has_it n
