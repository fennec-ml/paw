let given c = Paw.text (Option.value (Sys.getenv_opt "LISTEN_PID") ~default:"none") c

(* a handler has what Eio has, in whatever domain it runs *)
let slept c = Eio.Time.sleep (Paw.env ())#clock 0.001; Paw.text "slept" c
let () = Paw.(serve [ Endpoint.make ~name:"web" () |> Endpoint.get "/" given |> Endpoint.get "/slept" slept ])
