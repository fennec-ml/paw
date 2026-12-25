(* As somebody would write it. Without PAW_ENV=production it runs on one core. *)

let () =
  Paw.serve
    [
      Paw.endpoint ()
      |> Paw.get "/plaintext" (Paw.text "Hello, World!")
      |> Paw.get "/json" (Paw.json {|{"message":"Hello, World!"}|})
      |> Paw.get "/user/:id" (fun c -> Paw.text (Paw.segment c "id") c);
    ]
