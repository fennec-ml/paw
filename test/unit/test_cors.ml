(* Cors. *)
open Cors
module H = Http

let req_ ?(meth = H.GET) ?(headers = []) path = H.make_request ~meth ~path ~headers ~host:"app.test" ()
let resp_of_ c = Option.value (Conn.resp c) ~default:(H.text ~status:404 "")
let finalize_ c = Conn.apply_before_send c (resp_of_ c)
let hdr_ r k = List.assoc_opt k (List.map (fun (a, b) -> (String.lowercase_ascii a, b)) r.H.headers)

let%test "no Origin → pass through, no CORS headers" =
  let c = (make ()) (Conn.make (req_ "/x")) in
  Conn.resp c = None && hdr_ (finalize_ c) "access-control-allow-origin" = None

let%test "actual request → reflects allow-origin (* for Any)" =
  let c = (make ()) (Conn.make (req_ ~headers:[ ("origin", "https://a.com") ] "/x")) in
  hdr_ (finalize_ c) "access-control-allow-origin" = Some "*"

let%test "preflight → 204 with methods" =
  let c = (make ()) (Conn.make (req_ ~meth:H.OPTIONS ~headers:[ ("origin", "https://a.com"); ("access-control-request-method", "POST") ] "/x")) in
  let r = resp_of_ c in
  r.H.status = 204 && hdr_ r "access-control-allow-methods" <> None

let%test "allowlist: disallowed origin gets no CORS headers" =
  let c = (make ~origins:[ "https://ok.com" ] ()) (Conn.make (req_ ~headers:[ ("origin", "https://evil.com") ] "/x")) in
  hdr_ (finalize_ c) "access-control-allow-origin" = None

let%test "a cache is told of each answer that it is for one origin, or for none" =
  let varies headers = hdr_ (finalize_ ((make ~origins:[ "https://ok.com" ] ()) (Conn.make (req_ ~headers "/x")))) "vary" = Some "Origin" in
  varies [] && varies [ ("origin", "https://ok.com") ] && varies [ ("origin", "https://evil.com") ]

let%test "credentials → reflects concrete origin (never *)" =
  let c = (make ~origins:[ "a.com" ] ~credentials:true ()) (Conn.make (req_ ~headers:[ ("origin", "https://a.com") ] "/x")) in
  let r = finalize_ c in
  hdr_ r "access-control-allow-origin" = Some "https://a.com" && hdr_ r "access-control-allow-credentials" = Some "true"

let%test "nobody can let every site read with the cookies of a visitor" =
  match (make ~credentials:true () : Pipeline.t) with _ -> false | exception Invalid_argument _ -> true

let%test "an answer that is the same for all sites is one answer to a cache" = hdr_ (finalize_ (make () (Conn.make (req_ "/x")))) "vary" = None
