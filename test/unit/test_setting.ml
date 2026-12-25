(* Setting. *)
open Setting

let dev ?said ?(testing = false) ?(backend = Sys.Native) program = is_dev_for ~said ~testing ~backend ~program

let%test "a program that was put somewhere is in production" = not (dev "/usr/local/bin/shop")
let%test "one that lies where dune built it is in development" = dev "/home/me/shop/_build/default/bin/shop.exe"
let%test "a folder that is only called similarly says nothing" = not (dev "/srv/my_build/shop")
let%test "bytecode is in development" = dev ~backend:Sys.Bytecode "/usr/local/bin/shop"
let%test "and so are tests" = dev ~testing:true "/usr/local/bin/shop"
let%test "what is said counts, in both ways" = dev ~said:"development" "/usr/local/bin/shop" && not (dev ~said:"production" ~testing:true "/x/_build/shop.exe")
let%test "another word says nothing" = not (dev ~said:"staging" "/usr/local/bin/shop")

(* the name is that of the whole process *)
let as_ name vars test =
  let before = owner () in
  belongs_to name;
  Fun.protect ~finally:(fun () -> belongs_to before) (fun () -> Support.with_env vars test)

let%test "a framework has its own names" = as_ "acme" [ ("ACME_PORT", "8080"); ("PAW_PORT", "1") ] (fun () -> name "PORT" = "ACME_PORT" && get "PORT" = Some "8080")
let%test "an empty one says nothing" = as_ "paw" [ ("PAW_TRIED", "") ] (fun () -> get "TRIED" = None && switch "TRIED" = Ok None)
let%test "on and off" = List.for_all (fun (word, is) -> as_ "paw" [ ("PAW_TRIED", word) ] (fun () -> switch "TRIED" = Ok (Some is))) [ ("1", true); ("yes", true); ("0", false); ("off", false) ]
let%test "a word that is neither is told" = as_ "paw" [ ("PAW_TRIED", "maybe") ] (fun () -> switch "TRIED" = Error {|PAW_TRIED is "maybe", and it can be 1 or 0|})
