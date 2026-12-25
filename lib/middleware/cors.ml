(* Pages of other sites that may read what is here. The browser asks before anything but a plain GET or a form: that is the preflight. *)

let make ?(origins = [ "*" ]) ?(methods = [ "GET"; "HEAD"; "POST"; "PUT"; "PATCH"; "DELETE" ]) ?(headers = [ "Content-Type"; "Authorization" ])
    ?(expose = []) ?(credentials = false) ?(max_age = 600) () : Pipeline.t =
  let rules = List.map Origin.rule origins in
  let for_all = List.mem (Origin.Host Any) rules in
  if for_all && credentials then
    invalid_arg "Cors.make: with ~credentials every site on the web could read what a visitor of yours can. Say in ~origins whose pages may do that";
  (* a cache must not give the answer for one site to another, also not the answer to who has said nothing *)
  let varies = if for_all then [] else [ ("Vary", "Origin") ] in
  let allowed origin =
    ("Access-Control-Allow-Origin", if for_all then "*" else origin) :: (if credentials then ("Access-Control-Allow-Credentials", "true") :: varies else varies)
  in
  let joined name = function [] -> [] | several -> [ (name, String.concat ", " several) ] in
  let of_preflight =
    joined "Access-Control-Allow-Methods" methods @ joined "Access-Control-Allow-Headers" headers @ [ ("Access-Control-Max-Age", string_of_int max_age) ]
  in
  let exposed = joined "Access-Control-Expose-Headers" expose in
  let add more c = if more = [] then c else Conn.before_send c (fun r -> { r with Http.headers = more @ r.Http.headers }) in
  fun c ->
    match Conn.req_header c "origin" with
    | Some origin when Origin.is_among rules origin ->
      if Conn.meth c = OPTIONS && Conn.req_header c "access-control-request-method" <> None then
        Conn.send ~status:204 ~headers:(allowed origin @ of_preflight) ~content_type:"text/plain" c ""
      else add (allowed origin @ exposed) c
    (* no page, one of our own, or one that may not: its browser keeps the answer from it *)
    | _ -> add varies c
