(* The password that a browser asks for by itself (RFC 7617). *)

let name : string Assigns.key = Assigns.key "paw.basic_auth"

let credentials c =
  match Conn.req_header c "authorization" with
  | Some value when String.length value > 6 && Headers.ci_equal (String.sub value 0 6) "basic " -> (
    match Base64.decode (String.trim (String.sub value 6 (String.length value - 6))) with
    | Ok both -> Option.map (fun at -> (String.sub both 0 at, String.sub both (at + 1) (String.length both - at - 1))) (String.index_opt both ':')
    | Error _ -> None)
  | _ -> None

let verified ~verify ?(realm = "Restricted") () : Pipeline.t =
 fun c ->
  match credentials c with
  | Some (username, password) when verify ~username ~password -> Conn.assign c name username
  | _ -> Challenge.answer "Basic" ~realm c

let make ~username ~password =
  (* both are looked at, whatever the first one says *)
  verified ~verify:(fun ~username:one ~password:other ->
      let its_name = Token.same one username and its_password = Token.same other password in
      its_name && its_password)

let username c = Conn.get c name
