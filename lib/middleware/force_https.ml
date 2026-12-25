(* Force HTTPS — redirect plain-http requests to https. Already-https requests pass through
   ({!Conn.over_https}: over TLS of our own, or to a proxy in front). *)

module H = Http

(* [status] defaults to 308 (permanent + method/body preserving) so a redirected POST keeps
   its method and body; a 301/302 would have the browser retry as GET and drop the body.
   [hsts], if set, is a Strict-Transport-Security max-age (seconds) emitted on already-secure
   responses so the browser upgrades future requests itself (added only if absent). *)
let make ?(status = 308) ?hsts () : Pipeline.t =
 fun c ->
  let https = Conn.over_https c in
  if https || Conn.host c = "" then
    match hsts with
    | Some max_age when https ->
      Conn.before_send c (fun r ->
          if List.exists (fun (k, _) -> String.lowercase_ascii k = "strict-transport-security") r.H.headers then r
          else
            { r with H.headers = ("Strict-Transport-Security", Printf.sprintf "max-age=%d; includeSubDomains" max_age) :: r.H.headers })
    | _ -> c
  else
    let qs = (Conn.req c).H.query_string in
    let target = "https://" ^ Conn.host c ^ Conn.path c ^ (if qs = "" then "" else "?" ^ qs) in
    Conn.redirect ~status c target
