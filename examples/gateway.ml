(* In front of another server: who may use it, how often, and what is told of it. An answer is passed on when all of it is there, up to 8 MB.

     BEHIND=http://127.0.0.1:9000 KEY=secret dune exec examples/gateway.exe
     curl -H 'Authorization: Bearer secret' localhost:4000/anything *)

let behind = Option.value (Sys.getenv_opt "BEHIND") ~default:"http://127.0.0.1:9000"
let key = Option.value (Sys.getenv_opt "KEY") ~default:"secret"
let numbers = Paw.Metrics.prometheus ()

let pass_on c =
  let asked = Paw.Conn.req c in
  let url = behind ^ asked.raw_path ^ if asked.query_string = "" then "" else "?" ^ asked.query_string in
  match Paw.Client.request ~net:(Paw.env ())#net ~headers:[ ("Accept", Option.value (Paw.header c "accept") ~default:"*/*") ] url with
  | { status; headers; body } ->
    Paw.send ~status ~content_type:(Option.value (Paw.Client.header_get headers "content-type") ~default:"application/octet-stream") body c
  | exception Failure why -> prerr_endline why; Paw.text ~status:502 "The server behind this one does not answer." c

let is_known token = Paw.Token.same token key

let app =
  Paw.endpoint ()
  |> Paw.prepend (Paw.Health.make ())
  |> Paw.use (Paw.Logger.make ())
  |> Paw.use (Paw.Security_headers.make ())
  |> Paw.use numbers.count
  |> Paw.use_matched (Paw.Rate_limit.make ~capacity:100 ~per_second:10. ())
  |> Paw.use_matched (Paw.except [ "/healthz" ] (Paw.Bearer_auth.make ~verify:is_known ()))
  |> Paw.get "/metrics" numbers.page
  |> Paw.get "/*rest" pass_on

let () = Paw.serve [ app ]
