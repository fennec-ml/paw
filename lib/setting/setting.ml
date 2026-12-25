(* What the environment says. Everybody asks here, so that all variables have the same name in front, and all of them understand the
   same words. *)

let whose = Atomic.make "paw"
let belongs_to name = Atomic.set whose name
let owner () = Atomic.get whose
let name what = String.uppercase_ascii (owner ()) ^ "_" ^ what
let read name = match Sys.getenv_opt name with Some "" -> None | set -> set
let get what = read (name what)

let switch what =
  match get what with
  | None -> Ok None
  | Some ("1" | "on" | "true" | "yes") -> Ok (Some true)
  | Some ("0" | "off" | "false" | "no") -> Ok (Some false)
  | Some other -> Error (Printf.sprintf "%s is %S, and it can be 1 or 0" (name what) other)

let is_dev_for ~said ~testing ~backend ~program =
  match said with
  | Some "production" -> false
  | Some "development" -> true
  | Some _ | None -> testing || backend <> Sys.Native || List.mem "_build" (String.split_on_char '/' program)

(* once: who asks for each request should not pay for it *)
let is_dev () = is_dev_for ~said:(get "ENV") ~testing:(read "HUNT_RUNNING" <> None) ~backend:Sys.backend_type ~program:Sys.executable_name

(* in one write, so that nothing of another line can come between *)
let tell fmt = Printf.ksprintf (fun line -> prerr_string (owner () ^ ": " ^ line ^ "\n"); flush stderr) fmt
