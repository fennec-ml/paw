(* The least there is. Then http://localhost:4000/users/7 *)

let app =
  Paw.endpoint ()
  |> Paw.use (Paw.Logger.make ())
  |> Paw.get "/" (Paw.html "<h1>Hello</h1>")
  |> Paw.get "/users/:id" (fun c -> Paw.text ("This is user " ^ Paw.segment c "id") c)

let () = Paw.serve [ app ]
