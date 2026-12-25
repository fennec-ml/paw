(* The smallest complete server on paw — it links nothing else (see its dune:
   [paw eio_main]). Start at [Paw.endpoint], pipe middleware and routes onto it, and [Paw.serve]
   the result on its own line. The only nesting is the handler — it genuinely is nested.

   Run it:  [dune exec examples/paw_hello/hello.exe]
   then visit http://localhost:4000/  (dev default port; override with PAW_PORT). *)

let app =
  Paw.endpoint ()
  |> Paw.use (Paw.Logger.make ())
  |> Paw.get "/" (fun c -> c |> Paw.html "<h1>hello from paw</h1>")
  |> Paw.get "/users/:id" (fun c ->
         c |> Paw.text ("user " ^ Paw.segment c "id"))

let () = Paw.serve [ app ]
