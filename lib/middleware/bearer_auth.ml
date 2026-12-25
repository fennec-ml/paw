(* HTTP Bearer-token auth (RFC 6750) — answer 401 with a challenge unless the request carries an
   [Authorization: Bearer <token>] that [verify] accepts. [verify] does the lookup (and should compare
   secrets in constant time); it may do IO (DB / cache) since it runs in the request fiber. *)

(* escape a realm for a quoted-string so a stray quote/backslash can't break the header *)
let quote_realm (realm : string) : string =
  let b = Buffer.create (String.length realm + 2) in
  String.iter (fun ch -> if ch = '"' || ch = '\\' then Buffer.add_char b '\\'; Buffer.add_char b ch) realm;
  Buffer.contents b

let make ~(verify : string -> bool) ?(realm = "Restricted") () : Pipeline.t =
 fun c ->
  match Conn.bearer c with
  | Some token when verify token -> c
  | _ -> Conn.text ~status:401 (Conn.set_header c "www-authenticate" (Printf.sprintf "Bearer realm=\"%s\"" (quote_realm realm))) "Unauthorized"
