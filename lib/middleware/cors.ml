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

let%fixture req ?(meth = Http.GET) ?(headers = []) path = Http.make_request ~meth ~path ~headers ~host:"app.test" ()
let%fixture resp_of c = Option.value (Conn.resp c) ~default:(Http.text ~status:404 "")
let%fixture finalize c = Conn.apply_before_send c (resp_of c)
let%fixture hdr r k = List.assoc_opt k (List.map (fun (a, b) -> (String.lowercase_ascii a, b)) r.Http.headers)

let%test "no Origin → pass through, no CORS headers" =
  let c = (make ()) (Conn.make (req "/x")) in
  Conn.resp c = None && hdr (finalize c) "access-control-allow-origin" = None

let%test "actual request → reflects allow-origin (* for Any)" =
  let c = (make ()) (Conn.make (req ~headers:[ ("origin", "https://a.com") ] "/x")) in
  hdr (finalize c) "access-control-allow-origin" = Some "*"

let%test "preflight → 204 with methods" =
  let c = (make ()) (Conn.make (req ~meth:Http.OPTIONS ~headers:[ ("origin", "https://a.com"); ("access-control-request-method", "POST") ] "/x")) in
  let r = resp_of c in
  r.Http.status = 204 && hdr r "access-control-allow-methods" <> None

let%test "allowlist: disallowed origin gets no CORS headers" =
  let c = (make ~origins:[ "https://ok.com" ] ()) (Conn.make (req ~headers:[ ("origin", "https://evil.com") ] "/x")) in
  hdr (finalize c) "access-control-allow-origin" = None

let%test "a cache is told of each answer that it is for one origin, or for none" =
  let varies headers = hdr (finalize ((make ~origins:[ "https://ok.com" ] ()) (Conn.make (req ~headers "/x")))) "vary" = Some "Origin" in
  varies [] && varies [ ("origin", "https://ok.com") ] && varies [ ("origin", "https://evil.com") ]

let%test "credentials → reflects concrete origin (never *)" =
  let c = (make ~origins:[ "a.com" ] ~credentials:true ()) (Conn.make (req ~headers:[ ("origin", "https://a.com") ] "/x")) in
  let r = finalize c in
  hdr r "access-control-allow-origin" = Some "https://a.com" && hdr r "access-control-allow-credentials" = Some "true"

let%test "nobody can let every site read with the cookies of a visitor" =
  match (make ~credentials:true () : Pipeline.t) with _ -> false | exception Invalid_argument _ -> true

let%test "an answer that is the same for all sites is one answer to a cache" = hdr (finalize (make () (Conn.make (req "/x")))) "vary" = None
