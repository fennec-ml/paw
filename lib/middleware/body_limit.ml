(* The limit of a body for a part of the app. *)

let make ~max_bytes () : Pipeline.t = fun c -> Conn.limit_body c max_bytes
let%test_unit "no more than so many bytes" =
  let ask ?headers ?source body =
    let c = Conn.make ?body:source (Http.make_request ~meth:POST ~path:"/" ?headers ~body ()) in
    match Body.to_string (Conn.body (make ~max_bytes:5 () c)) with text -> text | exception Body.Refused (status, _) -> string_of_int status
  in
  Hunt_unit.check "as many" (ask "hello" = "hello" && ask "" = "");
  Hunt_unit.check "more" (ask "hello!" = "413");
  Hunt_unit.check "as many, while they come" (ask ~source:(Body.of_string "hello") "" = "hello");
  Hunt_unit.check "more" (ask ~source:(Body.of_string "hello!") "" = "413");
  Hunt_unit.check "nothing is read when it says so before"
    (ask ~headers:[ ("Content-Length", "6") ] ~source:(Body.from (fun _ -> assert false)) "" = "413")
