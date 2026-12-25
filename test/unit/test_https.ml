(* Https. *)
open Https

let endpoint_ hosts = Endpoint.make ~name:"t" ~hosts ()

let%test "certificates are for the hosts that the endpoints name" =
  let endpoints = [ endpoint_ [ "example.com"; "www.example.com"; "*" ]; endpoint_ [ "app.localhost"; "localhost"; "Example.com"; "*.example.com" ] ] in
  names ~wildcards:false endpoints = ([ "example.com"; "www.example.com" ], [ "*.example.com" ])
  && names ~wildcards:true endpoints = ([ "example.com"; "www.example.com"; "*.example.com" ], [])

let%test_unit "in development nothing is ordered, and in production not without a name" =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let acme = Acme.auto ~store:(Cert_store.memory ()) () in
  let chosen ?tls ?(order = "") ?(own = "") ~dev hosts =
    Support.with_env [ ("PAW_ACME", order); ("PAW_DEV_TLS", own) ] @@ fun () ->
    match choose ~dev ~net ~clock ?tls ~acme [ endpoint_ hosts ] with
    | Ok None -> "plain"
    | Ok (Some { ordered = true; _ }) -> "ordered"
    | Ok (Some _) -> "its own"
    | Error why -> why
  in
  let own = Tls_termination.self_signed () and named = [ "example.com" ] in
  let is what expected got = Hunt_unit.check_eq what ~expected ~got in
  is "in development" "plain" (chosen ~dev:true named);
  is "in development, forced" "ordered" (chosen ~dev:true ~order:"1" named);
  is "in development, one that it makes for itself" "its own" (chosen ~dev:true ~own:"1" named);
  is "in production" "ordered" (chosen ~dev:false ~tls:own named);
  is "in production, behind a proxy" "plain" (chosen ~dev:false ~order:"0" named);
  is "in production, without a name" "~acme orders certificates" (String.sub (chosen ~dev:false [ "*" ]) 0 25);
  is "what cannot be understood" {|PAW_ACME is "of course", and it can be 1 or 0|} (chosen ~dev:false ~order:"of course" named)

let%test "plain HTTP has a port beside https in production, and in development only when an authority looks there" =
  let own = from (fun _ -> None) in
  let at port t ~dev ~https = Support.with_env [ ("PAW_HTTP_PORT", port) ] (fun () -> plain_port t ~dev ~https) in
  at "" own ~dev:false ~https:443 = Ok (Some 80)
  && at "8080" own ~dev:false ~https:443 = Ok (Some 8080)
  && at "" own ~dev:false ~https:80 = Ok None
  && at "" own ~dev:true ~https:4000 = Ok None
  && at "" { own with ordered = true } ~dev:true ~https:4000 = Ok (Some 80)
  && at "eighty" own ~dev:false ~https:443 = Error {|PAW_HTTP_PORT is "eighty", and a port is a number from 1 to 65535|}

let%test_unit "plain HTTP: who proves a name is answered, and everybody else sent to https as they came" =
  let t = { (from (fun _ -> None)) with proof = (fun ~host ~token -> if host = "example.com" && token = "abc" then Some "abc.thumb" else None) } in
  let answer ?(meth = Http.GET) ?(headers = []) ?(host = "example.com") target =
    let _, path, query_string = Http.split_target target in
    match Conn.resp (answer_plain t ~plain:8080 ~https:8443 (Conn.make (Http.make_request ~meth ~headers ~host ~path ~query_string ()))) with
    | Some { status; headers; body } -> (status, Option.value (Headers.get headers "location") ~default:body)
    | None -> (0, "")
  in
  Hunt_unit.check "the proof" (answer "/.well-known/acme-challenge/abc" = (200, "abc.thumb"));
  Hunt_unit.check "of no other token or host" (fst (answer "/.well-known/acme-challenge/ab") = 404 && fst (answer ~host:"other.com" "/.well-known/acme-challenge/abc") = 404);
  Hunt_unit.check "a page, with all that was asked, and a form with its method" (answer ~meth:Http.POST "/a/b?c=1&d=2" = (308, "https://example.com/a/b?c=1&d=2"));
  Hunt_unit.check "at a port of its own" (answer ~headers:[ ("Host", "example.com:8080") ] "/" = (308, "https://example.com:8443/"));
  Hunt_unit.check "somebody who names no host" (fst (answer ~host:"" "/") = 400)
