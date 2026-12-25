let given c = Paw.text (Option.value (Sys.getenv_opt "LISTEN_PID") ~default:"none") c
let () = Paw.(serve [ Endpoint.make ~name:"web" () |> Endpoint.get "/" given ])
