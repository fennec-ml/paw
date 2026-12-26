(* What the environment says. Everybody asks here, so that all variables have the same name in front, and all of them understand the
   same words. *)

let whose = Atomic.make "paw"
let belongs_to name = Atomic.set whose name
let owner () = Atomic.get whose
let name what = String.uppercase_ascii (owner ()) ^ "_" ^ what
let read name = match Sys.getenv_opt name with Some "" -> None | set -> set
let get what = read (name what)
(* the name is that of the whole process *)
let%fixture as_ name vars test =
  let before = owner () in
  belongs_to name;
  Fun.protect ~finally:(fun () -> belongs_to before) (fun () -> Hunt_unit.with_env vars test)

let%test "a framework has its own names" = as_ "acme" [ ("ACME_PORT", "8080"); ("PAW_PORT", "1") ] (fun () -> name "PORT" = "ACME_PORT" && get "PORT" = Some "8080")

let switch what =
  match get what with
  | None -> Ok None
  | Some ("1" | "on" | "true" | "yes") -> Ok (Some true)
  | Some ("0" | "off" | "false" | "no") -> Ok (Some false)
  | Some other -> Error (Printf.sprintf "%s is %S, and it can be 1 or 0" (name what) other)

let%test "an empty one says nothing" = as_ "paw" [ ("PAW_TRIED", "") ] (fun () -> get "TRIED" = None && switch "TRIED" = Ok None)
let%test "on and off" = List.for_all (fun (word, is) -> as_ "paw" [ ("PAW_TRIED", word) ] (fun () -> switch "TRIED" = Ok (Some is))) [ ("1", true); ("yes", true); ("0", false); ("off", false) ]
let%test "a word that is neither is told" = as_ "paw" [ ("PAW_TRIED", "maybe") ] (fun () -> switch "TRIED" = Error {|PAW_TRIED is "maybe", and it can be 1 or 0|})

let is_dev_for ~said ~testing ~backend ~program =
  match said with
  | Some "production" -> false
  | Some "development" -> true
  (* taken for silence, "staging" could show the mailbox of development to everybody *)
  | Some other -> invalid_arg (Printf.sprintf "%s is %S, and it can be production or development" (name "ENV") other)
  | None -> testing || backend <> Sys.Native || List.mem "_build" (String.split_on_char '/' program)

let%fixture dev ?said ?(testing = false) ?(backend = Sys.Native) program = is_dev_for ~said ~testing ~backend ~program
let%test "a program that was put somewhere is in production" = not (dev "/usr/local/bin/shop")
let%test "one that lies where dune built it is in development" = dev "/home/me/shop/_build/default/bin/shop.exe"
let%test "a folder that is only called similarly says nothing" = not (dev "/srv/my_build/shop")
let%test "bytecode is in development" = dev ~backend:Sys.Bytecode "/usr/local/bin/shop"
let%test "and so are tests" = dev ~testing:true "/usr/local/bin/shop"
let%test "what is said counts, in both ways" = dev ~said:"development" "/usr/local/bin/shop" && not (dev ~said:"production" ~testing:true "/x/_build/shop.exe")
let%test "another word is told, wherever the program lies" =
  let refused program = match dev ~said:"staging" program with _ -> false | exception Invalid_argument why -> why = {|PAW_ENV is "staging", and it can be production or development|} in
  as_ "paw" [] (fun () -> refused "/usr/local/bin/shop" && refused "/x/_build/shop.exe")

(* once: who asks for each request should not pay for it *)
let is_dev () = is_dev_for ~said:(get "ENV") ~testing:(read "HUNT_RUNNING" <> None) ~backend:Sys.backend_type ~program:Sys.executable_name

(* in one write, so that nothing of another line can come between *)
let tell fmt = Printf.ksprintf (fun line -> prerr_string (owner () ^ ": " ^ line ^ "\n"); flush stderr) fmt
