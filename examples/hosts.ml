(* Several apps behind one port. The name that a visitor comes with says which it is for. In development, where all are at
   localhost, each has a port of its own, too: 4001, 4002 and 4003. *)

let api = Paw.endpoint ~name:"api" ~hosts:[ "api.example.com" ] () |> Paw.get "/ping" (Paw.json {|{"pong":true}|})

let password = Option.value (Sys.getenv_opt "ADMIN_PASSWORD") ~default:"only for trying out"

let admin =
  Paw.endpoint ~name:"admin" ~hosts:[ "admin.example.com" ] ()
  |> Paw.use (Paw.Basic_auth.make ~username:"admin" ~password ())
  |> Paw.get "/" (Paw.html "<h1>Admin</h1>")

(* and whoever comes with another name *)
let site = Paw.endpoint ~name:"site" () |> Paw.use (Paw.Static.make (Dir "public")) |> Paw.get "/" (Paw.html "<h1>Welcome</h1>")

let () = Paw.serve [ api; admin; site ]
