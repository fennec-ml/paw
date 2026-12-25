(* CORS — Cross-Origin Resource Sharing. Reflects/allows an origin, answers preflight (OPTIONS +
   Access-Control-Request-Method) with 204 + the negotiated headers, and stamps actual responses with
   Access-Control-Allow-Origin (+ credentials / exposed headers). Each answer says that it depends on the origin, also
   the one to a request without an Origin header: a cache would give it to another site, whose browser blocks it. *)

module H = Http

(* which origins to allow: any, or an explicit allowlist (reflected back when matched) *)
type origin = Any | These of string list

let allowed origins req_origin = match origins with Any -> true | These list -> List.mem req_origin list

(* the value for Access-Control-Allow-Origin. "*" is illegal with credentials, so when credentials
   are on we always reflect the concrete origin (and Vary: Origin keeps caches correct). *)
let allow_origin_value ~credentials origins req_origin =
  match origins with Any when not credentials -> "*" | _ -> req_origin

let make ?(origins = Any) ?(methods = [ "GET"; "HEAD"; "POST"; "PUT"; "PATCH"; "DELETE"; "OPTIONS" ])
    ?(headers = [ "Content-Type"; "Authorization" ]) ?(expose = []) ?(credentials = false) ?(max_age = 600) () : Pipeline.t =
 fun c ->
  let varies = ("Vary", "Origin") in
  match Conn.req_header c "origin" with
  | Some origin when allowed origins origin ->
    let allow = allow_origin_value ~credentials origins origin in
    let base =
      ("Access-Control-Allow-Origin", allow)
      :: varies
      :: (if credentials then [ ("Access-Control-Allow-Credentials", "true") ] else [])
    in
    let is_preflight = (Conn.req c).H.meth = H.OPTIONS && Conn.req_header c "access-control-request-method" <> None in
    if is_preflight then
      let pre =
        base
        @ [ ("Access-Control-Allow-Methods", String.concat ", " methods);
            ("Access-Control-Allow-Headers", String.concat ", " headers);
            ("Access-Control-Max-Age", string_of_int max_age) ]
      in
      Conn.text ~status:204 ~headers:pre c ""
    else
      let extra = if expose = [] then [] else [ ("Access-Control-Expose-Headers", String.concat ", " expose) ] in
      Conn.before_send c (fun r -> { r with H.headers = base @ extra @ r.H.headers })
  | _ -> (* not a cross-origin request, or one that is not allowed: without CORS headers the browser blocks it *)
    Conn.before_send c (fun r -> { r with H.headers = varies :: r.H.headers })
