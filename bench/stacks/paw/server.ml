(* As somebody would write it. Without PAW_ENV=production it runs on one core. *)

let page = String.concat "" (List.init 400 (Printf.sprintf "<li>This is line %d of a page</li>\n"))

let () =
  let tls = Option.map (fun cert -> Paw.Tls_termination.of_files ~cert ~key:(Sys.getenv "KEY")) (Sys.getenv_opt "CERT") in
  Paw.serve ?tls
    [
      Paw.endpoint ()
      |> Paw.get "/plaintext" (Paw.text "Hello, World!")
      |> Paw.get "/json" (Paw.json {|{"message":"Hello, World!"}|})
      |> Paw.get "/user/:id" (fun c -> Paw.text (Paw.segment c "id") c)
      |> Paw.get "/page" (Paw.html page)
      |> Paw.post "/echo" (fun c -> Paw.text (Paw.Conn.req c).body c);
    ]
